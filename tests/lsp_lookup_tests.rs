//  © 2024 Intel Corporation
//  SPDX-License-Identifier: Apache-2.0 and MIT

use std::convert::TryFrom;
use std::ops::Deref;
use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::sync::{Arc, Mutex};
use std::time::SystemTime;
use std::collections::{HashMap, HashSet};
use std::sync::LazyLock;

use regex::Regex;
use lsp_types::DiagnosticSeverity;

use dls::actions::analysis_storage::{AnalysisStorage, TimestampedStorage, AnalysisLookupError};
use dls::actions::{InitActionContext, DeviceAnalysisJobOptions};
use dls::concurrency::JobStatusKeeper;
use dls::analysis::{DeviceAnalysis, IsolatedAnalysis, ZeroFilePosition};
use dls::analysis::parsing::tree::{LeafToken, TreeElement, ZeroPosition, ZeroSpan};
use dls::analysis::structure::objects::Import;
use dls::vfs::{TextFile, Vfs};
use dls::span::{Position, ZeroIndexed};
use dls::file_management::{CanonPath, PathResolver};
use dls::server::io::Output;
use dls::actions::semantic_lookup::{definitions_at_fp, declarations_at_fp,
                                       implementations_at_fp, references_at_fp,
                                       type_definitions_at_fp, DLSLimitation};

// Mock output for testing
#[derive(Clone, Debug)]
struct MockOutput;

impl Output for MockOutput {
    fn response(&self, _output: String) {
        // noop
    }

    fn provide_id(&self) -> dls::server::RequestId {
        use dls::server::message::RequestId as MessageRequestId;
        MessageRequestId::Num(1)
    }
}

// Location declaration - @loc[col]=name
#[derive(Debug, Clone, PartialEq, Eq)]
struct LocationDeclaration {
    position: Position<ZeroIndexed>,
    name: String,
}

impl LocationDeclaration {
    fn line(&self) -> u32 {
        self.position.row.0
    }

    fn col(&self) -> u32 {
        self.position.col.0
    }
}

// Operation types for annotations that reference locations
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OperationType {
    GotoDefinition,  // @goto-def -> name
    GotoDeclaration, // @goto-decl -> name
    GotoImplementation, // @goto-impl -> name,name,...
    FindReferences,  // @goto-ref -> name,name,...
    GotoTypeDefinition, // @goto-type-def -> name
}

impl std::fmt::Display for OperationType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            OperationType::GotoDefinition => write!(f, "goto-def"),
            OperationType::GotoDeclaration => write!(f, "goto-decl"),
            OperationType::GotoImplementation => write!(f, "goto-impl"),
            OperationType::FindReferences => write!(f, "goto-ref"),
            OperationType::GotoTypeDefinition => write!(f, "goto-type-def"),
        }
    }
}

/// Source location for an annotation - where the annotation appears in the test file
#[derive(Debug, Clone)]
struct SourceLocation {
    position: Position<ZeroIndexed>,
    file_path: Option<PathBuf>,
}

impl SourceLocation {
    fn new(line: u32, col: u32, file_path: Option<PathBuf>) -> Self {
        SourceLocation {
            position: Position::<ZeroIndexed>::from_u32(line, col),
            file_path,
        }
    }

    fn line(&self) -> u32 {
        self.position.row.0
    }

    fn col(&self) -> u32 {
        self.position.col.0
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TargetKind {
    /// Must appear in the lookup results.
    Positive,
    /// Must NOT appear in the lookup results.
    Negated,
    /// Known to be incorrectly present today.
    Questionable,
}

/// Target specifier - a symbolic reference to where an annotation should resolve.
/// These are specified in test files as names like "my_func" or "file:my_func"
/// and get resolved to concrete positions via the name mapping.
#[derive(Debug, Clone)]
struct TargetSpec {
    name: String,
    filename: Option<String>,  // Relative path under `tests/test_files/`, exactly as passed to `setup_test`
    kind: TargetKind,
}

impl TargetSpec {
    /// The lookup key for this target in the name map.
    fn key(&self) -> String {
        match self.filename {
            Some(ref filename) => format!("{}:{}", filename, self.name),
            None => self.name.clone(),
        }
    }
}

#[derive(Debug, Clone)]
struct ResolvedTarget {
    spec: TargetSpec,
    /// Position of the target `@loc` declaration.
    position: Position<ZeroIndexed>,
}

impl Deref for ResolvedTarget {
    type Target = TargetSpec;
    fn deref(&self) -> &TargetSpec { &self.spec }
}

impl ResolvedTarget {
    /// Path of the file containing the target `@loc`, relative to
    /// `tests/test_files/`. Always populated post-resolution.
    fn filename(&self) -> &str {
        self.spec.filename.as_deref()
            .expect("BUG: collect_file_annotations should have prefixed all bare targets with a filename")
    }

    fn line(&self) -> u32 {
        self.position.row.0
    }

    fn col(&self) -> u32 {
        self.position.col.0
    }
}

#[derive(Debug, Clone)]
struct Annotation<T> {
    operation_type: OperationType,
    location: SourceLocation,           // of the annotation
    targets: Vec<T>,                    // targeted names
    token: String,                      // token in source the annotation marked
}

type UnresolvedAnnotation = Annotation<TargetSpec>;
type ResolvedAnnotation = Annotation<ResolvedTarget>;

#[derive(Debug, Clone)]
struct DiagnosticRelated<T> {
    target: T,
    description: String,
}

#[derive(Debug, Clone)]
struct DiagnosticAnnotation<T> {
    location: SourceLocation,
    severity: DiagnosticSeverity,
    description: String,
    related: Vec<DiagnosticRelated<T>>,
}

type UnresolvedDiagnosticAnnotation = DiagnosticAnnotation<TargetSpec>;
type ResolvedDiagnosticAnnotation = DiagnosticAnnotation<ResolvedTarget>;

/// Look up the source token at a position by walking the parse tree.
fn token_at_position(
    analysis: &Arc<Mutex<AnalysisStorage>>,
    canon_path: &CanonPath,
    file: &TextFile,
    pos: Position<ZeroIndexed>,
) -> String {
    let analysis_lock = analysis.lock().unwrap();
    let isolated = match analysis_lock.get_isolated_analysis(canon_path) {
        Ok(iso) => iso,
        Err(_) => return "<no-analysis>".to_string(),
    };
    let leaf = match isolated.ast.get_leaf(pos) {
        Some(LeafToken::Actual(tok)) => tok,
        _ => return "<no-token>".to_string(),
    };
    leaf.read_token(file)
}

/// Regex for `@loc[col]=name`
static RE_LOC: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"@loc\[(\d+)\]=([A-Za-z_][A-Za-z0-9_]*)").unwrap()
});

/// Regex for operation annotations
static RE_OP: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"@(goto-def-decl|goto-def|goto-decl|goto-impl|goto-ref|goto-type-def)\[(\d+)\]->([^@]*)").unwrap()
});

/// Regex for an operation annotation that is missing the required column bracket.
/// Used for detecting test-writer errors
static RE_OP_NO_COL: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"@(goto-def-decl|goto-def|goto-decl|goto-impl|goto-ref|goto-type-def)->").unwrap()
});

/// Catch-all regex for any `@word[...]->` or `@word->` pattern.
/// Used to detect unrecognized annotation types that are likely typos.
static RE_UNKNOWN_OP: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"@([a-zA-Z][-a-zA-Z0-9]*)(\[[^\]]*\])?->").unwrap()
});

/// Regex for `@diag-error: description | related->location: description, ...`.
static RE_DIAGNOSTIC: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"@diag-(error|warning|information|hint):\s*(.+)$").unwrap()
});

/// Regex for a related-information clause within an `@diag` annotation.
static RE_DIAGNOSTIC_RELATED: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
        r"^related->([A-Za-z0-9_.-]+(?::[A-Za-z_][A-Za-z0-9_]*)?):\s*(.+)$"
    ).unwrap()
});

/// Parse annotations from a DML test file
///
/// Annotation format:
/// Columns are 1-indexed UTF-16 code units, matching LSP positions.
/// - @loc[col]=name - Declares a named location at the specified column
/// - @goto-def[col]->name - Tests goto-definition at column, expecting it to resolve to 'name'
/// - @goto-decl[col]->name - Tests goto-declaration at column, expecting it to resolve to 'name'
/// - @goto-def-decl[col]->name - Shorthand: expands to both goto-def and goto-decl with same target
/// - @goto-impl[col]->name - Tests goto-implementation at column, expecting it to resolve to 'name'
/// - @goto-ref[col]->name1,name2 - Tests find-references at column, expecting multiple results
/// - @goto-def[col]-> - Tests that lookup returns no results (empty target list)
/// - @diag-error: text - Expects an error on the next code line containing `text`
/// - @diag-warning: text - Expects a warning on the next code line containing `text`
/// - @diag-information: text - Expects an information diagnostic on the next code line
/// - @diag-hint: text - Expects a hint diagnostic on the next code line
/// - @diag-error: text | related->name: related text, ... - Also expects exact related
///   information whose spans contain the named locations and messages contain the texts
///
/// Negated targets:
/// - ..., !name, ... - Asserts that the location specified by name is NOT in the lookup results,
///   useful for verifying that incorrect but similar results are properly excluded.
///   Negated targets are still validated against @loc declarations.
///
/// Questionable targets:
/// - ..., ?name, ... - Asserts the target IS present, but marks it as a known
///   incorrect result. Matches like a positive target (suppresses "extra"
///   warnings), but tallied separately so the bug stays visible. Fails if the
///   target stops being returned, so we notice regressions or fixes.
///
/// Cross-file references:
/// - @goto-def[col]->file.dml:name - References a location in another file
#[track_caller]
fn parse_annotations(content: &str, file_path: Option<PathBuf>)
    -> (Vec<LocationDeclaration>, Vec<UnresolvedAnnotation>,
        Vec<UnresolvedDiagnosticAnnotation>) {
    let mut locations = Vec::new();
    let mut operations = Vec::new();
    let mut diagnostics: Vec<UnresolvedDiagnosticAnnotation> = Vec::new();
    let lines: Vec<&str> = content.lines().collect();

    // Build a map to find the next non-annotated code line for any given line, used
    // to track rows of annotations
    let next_code_line = build_next_code_line_map(&lines);

    for (line_idx, line) in lines.iter().enumerate() {
        let line_num = u32::try_from(line_idx)
            .unwrap_or_else(|_| panic!("file too large: line index {} overflows u32", line_idx));

        let trimmed = line.trim();
        let is_comment_only = trimmed.starts_with("//");
        let effective_line = if is_comment_only {
            next_code_line[line_idx].unwrap_or(line_num)
        } else {
            line_num
        };

        // Report missing column specifiers (test writer error)
        if let Some(m) = RE_OP_NO_COL.find(line) {
            let arrow_offset = m.as_str().find("->")
                .expect("BUG: RE_OP_NO_COL matched without '->' present");
            let prefix_end = m.start() + arrow_offset;
            let prefix_text = &line[m.start()..prefix_end];
            panic!("annotation '{}' is missing a column: use {}[col]->target\n  \
                    on line {}: {}",
                   m.as_str(), prefix_text, line_num + 1, line.trim());
        }

        // Parse @loc annotations, converting their 1-indexing to the internal 0-indexing
        for cap in RE_LOC.captures_iter(line) {
            let col: u32 = cap[1].parse()
                .unwrap_or_else(|_| panic!("column '{}' overflows u32", &cap[1]));
            assert!(col > 0, "@loc column must be 1-indexed (got 0) on line {}", line_num + 1);
            let name = cap[2].to_string();
            locations.push(LocationDeclaration {
                position: Position::<ZeroIndexed>::from_u32(effective_line, col - 1),
                name,
            });
        }

        // Parse operation annotations
        for cap in RE_OP.captures_iter(line) {
            let op_types: Vec<OperationType> = match &cap[1] {
                "goto-def"  => vec![OperationType::GotoDefinition],
                "goto-decl" => vec![OperationType::GotoDeclaration],
                "goto-def-decl" => vec![OperationType::GotoDefinition, OperationType::GotoDeclaration],
                "goto-impl" => vec![OperationType::GotoImplementation],
                "goto-ref" => vec![OperationType::FindReferences],
                "goto-type-def" => vec![OperationType::GotoTypeDefinition],
                other => unreachable!("regex does not match '{}'", other),
            };
            let col: u32 = cap[2].parse()
                .unwrap_or_else(|_| panic!("column '{}' overflows u32", &cap[2]));
            assert!(col > 0, "@{} column must be 1-indexed (got 0) on line {}", &cap[1], line_num + 1);
            let raw_target = cap.get(3)
                .map(|m| m.as_str())
                .unwrap_or("");
            // Strip any trailing //… comment, then trim whitespace
            let target_str = raw_target.split("//").next().unwrap_or("").trim();
            let targets = parse_target_list(target_str, line_num + 1, line);
            for op_type in op_types {
                operations.push(Annotation {
                    operation_type: op_type,
                    location: SourceLocation::new(effective_line, col - 1, file_path.clone()),
                    targets: targets.clone(),
                    token: String::new(),
                });
            }
        }

        for cap in RE_DIAGNOSTIC.captures_iter(line) {
            let severity = match &cap[1] {
                "error" => DiagnosticSeverity::ERROR,
                "warning" => DiagnosticSeverity::WARNING,
                "information" => DiagnosticSeverity::INFORMATION,
                "hint" => DiagnosticSeverity::HINT,
                other => unreachable!("regex does not match '{}'", other),
            };
            let mut parts = cap[2].splitn(2, '|');
            let description = parts.next().unwrap().trim();
            assert!(!description.is_empty(),
                    "@diag description must not be empty on line {}", line_num + 1);
            let related = parts.next().map(|clauses|clauses.split(',').map(|clause| {
                let clause = clause.trim();
                let related = RE_DIAGNOSTIC_RELATED.captures(clause)
                    .unwrap_or_else(||panic!(
                        "invalid @diag related clause '{}' on line {}; expected related->loc_tag: message",
                        clause, line_num + 1));
                let targets = parse_target_list(&related[1], line_num + 1, line);
                let [target] = targets.as_slice() else {
                    panic!("@diag related clause requires exactly one @loc target on line {}: {}",
                           line_num + 1, line.trim());
                };
                assert_eq!(target.kind, TargetKind::Positive,
                           "@diag related target must not be negated or questionable on line {}",
                           line_num + 1);
                DiagnosticRelated {
                    target: target.clone(),
                    description: related[2].trim().to_string(),
                }
            }).collect()).unwrap_or_default();
            diagnostics.push(DiagnosticAnnotation {
                location: SourceLocation::new(
                    effective_line, 0, file_path.clone()),
                severity,
                description: description.to_string(),
                related,
            });
        }

        // Check for any unrecognized @...-> patterns (likely typos)
        for cap in RE_UNKNOWN_OP.captures_iter(line) {
            let tag = &cap[1];
            let known = matches!(tag,
                "goto-def" | "goto-decl" | "goto-def-decl" | "goto-impl" |
                "goto-ref" | "goto-type-def");
            if !known {
                panic!(
                    "unrecognized annotation '@{}' on line {}, \
                     expected one of: @goto-def, @goto-decl, @goto-def-decl, @goto-impl, @goto-ref, @goto-type-def\n  \
                     line {}: {}",
                    tag, line_num + 1, line_num + 1, line.trim()
                );
            }
        }
    }

    (locations, operations, diagnostics)
}

/// Build a mapping from symbolic names to actual locations.
#[track_caller]
fn build_name_mapping(locations: &[LocationDeclaration]) -> HashMap<String, Position<ZeroIndexed>> {
    let mut name_map: HashMap<String, Position<ZeroIndexed>> = HashMap::new();

    for loc in locations {
        if let Some(existing) = name_map.insert(loc.name.clone(), loc.position) {
            panic!("Duplicate @loc name '{}': first at line {}, second at line {}",
                   loc.name, existing.row.0 + 1, loc.position.row.0 + 1);
        }
    }
    name_map
}

/// Resolve symbolic names in targets to actual locations
#[track_caller]
fn resolve_annotations(
    unresolved: Vec<UnresolvedAnnotation>,
    name_map: &HashMap<String, Position<ZeroIndexed>>
) -> Vec<ResolvedAnnotation> {
    // First pass: validate that every target name exists in the map.
    let mut errors = Vec::new();
    for ann in &unresolved {
        for target in &ann.targets {
            let key = target.key();
            if !name_map.contains_key(&key) {
                errors.push(format!(
                    "Annotation at line {} references unknown target '{}' (operation: {:?})",
                    ann.location.line() + 1, key, ann.operation_type
                ));
            }
        }
    }
    if !errors.is_empty() {
        panic!(
            "Found {} unresolved annotation target(s):\n  {}",
            errors.len(),
            errors.join("\n  ")
        );
    }

    // Second pass: build resolved annotations (all lookups are guaranteed to succeed).
    unresolved.into_iter().map(|ann| Annotation {
        operation_type: ann.operation_type,
        location: ann.location,
        token: ann.token,
        targets: ann.targets.into_iter().map(|spec| {
            let &position = name_map.get(&spec.key())
                .expect("BUG: validated in first pass");
            ResolvedTarget { spec, position }
        }).collect(),
    }).collect()
}

#[track_caller]
fn resolve_diagnostic_annotations(
    unresolved: Vec<UnresolvedDiagnosticAnnotation>,
    name_map: &HashMap<String, Position<ZeroIndexed>>,
) -> Vec<ResolvedDiagnosticAnnotation> {
    unresolved.into_iter().map(|annotation|DiagnosticAnnotation {
        location: annotation.location,
        severity: annotation.severity,
        description: annotation.description,
        related: annotation.related.into_iter().map(|related| {
            let key = related.target.key();
            let &position = name_map.get(&key).unwrap_or_else(||panic!(
                "Diagnostic annotation references unknown @loc target '{}'",
                key));
            DiagnosticRelated {
                target: ResolvedTarget {
                    spec: related.target,
                    position,
                },
                description: related.description,
            }
        }).collect(),
    }).collect()
}

/// Build a map from each line to the next non-comment, non-empty code line.
fn build_next_code_line_map(lines: &[&str]) -> Vec<Option<u32>> {
    let mut result = vec![None; lines.len()];
    let mut next_code: Option<u32> = None;

    for i in (0..lines.len()).rev() {
        result[i] = next_code;
        let trimmed = lines[i].trim();
        if !trimmed.is_empty() && !trimmed.starts_with("//") {
            next_code = Some(i as u32);
        }
    }

    result
}

/// Regex for a single target entry
static RE_TARGET: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"^([!?])?(?:([A-Za-z0-9_./-]+):)?([A-Za-z_][A-Za-z0-9_]*)$").unwrap()
});

#[track_caller]
fn parse_target_list(s: &str, source_line_num: u32, source_line: &str) -> Vec<TargetSpec> {
    let s = s.trim();
    if s.is_empty() {
        return Vec::new();
    }

    s.split(',')
        .map(|part| {
            let trimmed = part.trim();
            let cap = RE_TARGET.captures(trimmed)
                .unwrap_or_else(|| panic!(
                    "invalid target '{}', expected [!?]name or [!?]file:name\n  \
                     on line {}: {}",
                    trimmed, source_line_num, source_line.trim()));
            let kind = match cap.get(1).map(|m| m.as_str()) {
                Some("!") => TargetKind::Negated,
                Some("?") => TargetKind::Questionable,
                _ => TargetKind::Positive,
            };
            TargetSpec {
                name: cap[3].to_string(),
                filename: cap.get(2).map(|m| m.as_str().to_string()),
                kind,
            }
        })
        .collect()
}

/// Load a DML file, run isolated analysis, and store the result
#[track_caller]
fn load_isolated_analysis(
    analysis_storage: &Arc<Mutex<AnalysisStorage>>,
    vfs: &Arc<Vfs>,
    file_path: &Path,
) -> CanonPath {
    let content = std::fs::read_to_string(file_path)
        .unwrap_or_else(|e| panic!("failed to read {}: {}", file_path.display(), e));

    let canon_path = CanonPath::from_path_buf(file_path.to_path_buf())
        .unwrap_or_else(|| panic!("failed to canonicalize path: {}", file_path.display()));

    let text_file = TextFile::from_str(&content)
        .unwrap_or_else(|_| panic!("failed to parse text file: {}", file_path.display()));

    vfs.set_file(&canon_path, &content);

    let (_keeper, status) = JobStatusKeeper::new();
    let isolated = IsolatedAnalysis::new(
        &canon_path,
        &file_path.to_path_buf(),
        text_file,
        status.clone(),
    ).unwrap_or_else(|e| panic!("isolated analysis failed for {}: {:?}", file_path.display(), e));

    let timestamp = SystemTime::UNIX_EPOCH;
    let mut analysis = analysis_storage.lock().unwrap();
    analysis.isolated_analysis.insert(
        canon_path.clone(),
        TimestampedStorage { timestamp, stored: isolated },
    );

    canon_path
}

/// Test helper to create a ZeroFilePosition
fn make_file_position(path: &Path, line: u32, col: u32) -> ZeroFilePosition {
    ZeroFilePosition::new(ZeroPosition::from_u32(line, col), path.to_path_buf())
}

/// Create an InitActionContext for testing purposes with a given DML file
fn create_test_init_context<O: Output>(
    analysis: Arc<Mutex<AnalysisStorage>>,
    vfs: Arc<Vfs>,
) -> InitActionContext<O> {
    let ctx = InitActionContext::new_for_testing(Arc::clone(&analysis), vfs);
    // Populate device_active_contexts with all devices in the analysis storage
    {
        let analysis_lock = analysis.lock().unwrap();
        let mut active_contexts = ctx.device_active_contexts.lock().unwrap();
        for device_path in analysis_lock.device_analysis.keys() {
            active_contexts.insert(dls::actions::ContextDefinition::Device(device_path.clone()));
        }
    }

    ctx
}

#[track_caller]
fn verify_no_parse_errors(
    analysis_storage: &Arc<Mutex<AnalysisStorage>>,
    canon_path: &CanonPath,
    filename: &str,
) {
    let analysis = analysis_storage.lock().unwrap();
    let isolated = analysis.get_isolated_analysis(canon_path)
        .unwrap_or_else(|e| panic!("Failed to get isolated analysis for {}: {:?}", filename, e));

    if !isolated.errors.is_empty() {
        panic!(
            "Parse errors found in {}:\n{}",
            filename,
            isolated.errors.iter()
                .map(|e| format!("  - Line {}: {}", e.span.range.row_start.0 + 1, e.description))
                .collect::<Vec<_>>()
                .join("\n")
        );
    }
}

struct TestSetup {
    ctx: InitActionContext<MockOutput>,
    analysis: Arc<Mutex<AnalysisStorage>>,
    main_file: PathBuf,
    main_canon_path: CanonPath,
    annotations: Vec<ResolvedAnnotation>,
    diagnostics: Vec<ResolvedDiagnosticAnnotation>,
    fixture_paths: Vec<PathBuf>,
}

impl std::fmt::Debug for TestSetup {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TestSetup")
            .field("main_file", &self.main_file)
            .field("main_canon_path", &self.main_canon_path.as_path())
            .field("annotations", &self.annotations.len())
            .field("diagnostics", &self.diagnostics.len())
            .field("fixture_paths", &self.fixture_paths)
            .finish_non_exhaustive()
    }
}

/// A file that has been loaded and analyzed during test setup.
struct LoadedFile {
    canon_path: CanonPath,
    filename: String,
    locations: Vec<LocationDeclaration>,
    operations: Vec<UnresolvedAnnotation>,
    diagnostics: Vec<UnresolvedDiagnosticAnnotation>,
    is_device: bool,
}

/// Parse annotations from a single file and tag them with origin info.
///
/// Location names and bare target references are prefixed with the filename
/// so that all symbolic names are fully qualified as `file.dml:name`.
///
/// Targets that already carry a filename (e.g. `other.dml:tag`) are left as-is.
#[track_caller]
fn collect_file_annotations(
    file_path: &Path,
    filename: &str,
    canon_path: &CanonPath,
    analysis: &Arc<Mutex<AnalysisStorage>>,
) -> (Vec<LocationDeclaration>, Vec<UnresolvedAnnotation>,
            Vec<UnresolvedDiagnosticAnnotation>) {
    let content = std::fs::read_to_string(file_path)
        .unwrap_or_else(|e| panic!("Failed to read {}: {}", filename, e));

    let (mut locations, mut operations, mut diagnostics) =
        parse_annotations(&content, Some(canon_path.to_path_buf()));

    // Prefix @loc names with the declaring filename.
    for loc in &mut locations {
        loc.name = format!("{}:{}", filename, loc.name);
    }

    // Auto-prefix bare (no-file) target references with the declaring filename,
    // so that same-file `@goto-def[col]->tag` resolves to `file.dml:tag`.
    for op in &mut operations {
        for target in &mut op.targets {
            if target.filename.is_none() {
                target.filename = Some(filename.to_string());
            }
        }
    }

    for diagnostic in &mut diagnostics {
        for related in &mut diagnostic.related {
            if related.target.filename.is_none() {
                related.target.filename = Some(filename.to_string());
            }
        }
    }

    // Resolve display tokens against the AST now that the file has been
    // analyzed in isolation. This lets cursors land in the middle of an
    // identifier and still get the full identifier text in test output.
    let file: TextFile = content.parse().expect("failed to parse fixture text");
    for op in &mut operations {
        op.token = token_at_position(analysis, canon_path, &file, op.location.position);
    }

    (locations, operations, diagnostics)
}

// Helper function to build a device analysis based on isolated analysis available within a storage
#[track_caller]
fn build_device_analysis_from_storage(
    analysis: &Arc<Mutex<AnalysisStorage>>,
    device_canon: &CanonPath,
) {
    let mut analysis_lock = analysis.lock().unwrap();

    let device_isolated = analysis_lock.get_isolated_analysis(device_canon)
        .expect("Failed to get device isolated analysis")
        .clone();

    let imp_map: HashMap<Import, CanonPath> = analysis_lock.import_map
        .get(device_canon)
        .and_then(|by_ctx| by_ctx.get(&Some(device_canon.clone())))
        .cloned()
        .unwrap_or_default();

    let dep_paths: HashSet<CanonPath> = analysis_lock
        .all_dependencies(device_canon, Some(device_canon));

    let timestamp = SystemTime::UNIX_EPOCH;
    let mut timed_bases = Vec::new();
    for dep in &dep_paths {
        if let Ok(isolated) = analysis_lock.get_isolated_analysis(dep) {
            timed_bases.push(TimestampedStorage {
                timestamp,
                stored: isolated.clone(),
            });
        }
    }

    let (_keeper, status) = JobStatusKeeper::new();

    let device_analysis = DeviceAnalysis::new(
        device_isolated,
        timed_bases,
        imp_map,
        DeviceAnalysisJobOptions { max_reference_cache_size: 0 },
        status,
    ).unwrap_or_else(|e| panic!("Failed to build device analysis with imports: {:?}", e));

    analysis_lock.device_analysis.insert(
        device_canon.clone(),
        TimestampedStorage { timestamp, stored: device_analysis },
    );
}

#[track_caller]
fn setup_test_with_imports(
    filenames: &[&str],
    include_paths: &[(&str, &[&str])],
) -> TestSetup {
    assert!(!filenames.is_empty(), "At least one filename must be provided");

    let vfs = Arc::new(Vfs::new());
    let (sender, _receiver) = crossbeam::channel::unbounded::<dls::server::ServerToHandle>();
    let analysis = Arc::new(Mutex::new(AnalysisStorage::init(sender)));
    let base_dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/test_files");

    let loaded_files: Vec<LoadedFile> = filenames.iter().map(|filename| {
        let file_path = base_dir.join(filename);
        let canon = load_isolated_analysis(&analysis, &vfs, &file_path);
        let (locations, operations, diagnostics) =
            collect_file_annotations(&file_path, filename, &canon, &analysis);
        // Files with diagnostic annotations assert their parse errors instead
        if diagnostics.is_empty() {
            verify_no_parse_errors(&analysis, &canon, filename);
        }
        let is_device = analysis.lock().unwrap()
            .get_isolated_analysis(&canon)
            .expect("isolated analysis must exist for just-loaded file")
            .is_device_file();
        LoadedFile {
            canon_path: canon,
            filename: filename.to_string(),
            locations,
            operations,
            diagnostics,
            is_device,
        }
    }).collect();

    // Build a PathResolver with the base test_files directory as root and
    // any per-device include paths
    let mut resolver = PathResolver::from(Some(base_dir.clone()));
    let mut include_map: HashMap<CanonPath, Vec<PathBuf>> = HashMap::new();
    for (device_fname, paths) in include_paths {
        let device_loaded = loaded_files.iter()
            .find(|l| l.filename == *device_fname)
            .unwrap_or_else(|| panic!(
                "include_paths references unknown file '{}'", device_fname));
        let resolved_paths: Vec<PathBuf> = paths.iter()
            .map(|p| base_dir.join(p))
            .collect();
        include_map.insert(device_loaded.canon_path.clone(), resolved_paths);
    }
    resolver.set_include_paths(&include_map);

    analysis.lock().unwrap().update_all_context_dependencies(resolver);

    for loaded in &loaded_files {
        if loaded.is_device {
            build_device_analysis_from_storage(&analysis, &loaded.canon_path);
        }
    }

    let main_file = base_dir.join(filenames[0]);
    let main_canon = loaded_files[0].canon_path.clone();
    let fixture_paths = loaded_files.iter()
        .map(|file|file.canon_path.to_path_buf())
        .collect();

    let all_locations: Vec<_> = loaded_files.iter()
        .flat_map(|f| &f.locations)
        .cloned()
        .collect();
    let all_operations: Vec<_> = loaded_files.iter()
        .flat_map(|f| f.operations.iter().cloned())
        .collect();
    let all_diagnostics: Vec<_> = loaded_files.iter()
        .flat_map(|f| f.diagnostics.iter().cloned())
        .collect();

    let name_map = build_name_mapping(&all_locations);
    let annotations = resolve_annotations(all_operations, &name_map);
    let diagnostics = resolve_diagnostic_annotations(all_diagnostics, &name_map);
    assert_all_locs_used(&all_locations, &annotations, &diagnostics);

    let ctx: InitActionContext<MockOutput> = create_test_init_context(
        Arc::clone(&analysis),
        Arc::clone(&vfs),
    );

    TestSetup {
        ctx,
        analysis,
        main_file,
        main_canon_path: main_canon,
        annotations,
        diagnostics,
        fixture_paths,
    }
}

/// Verify every `@loc` declaration is referenced by at least one annotation
/// target. An unused `@loc` is dead weight: either a typo in the using site
/// or coverage that was intended but never written.
#[track_caller]
fn assert_all_locs_used(
    locations: &[LocationDeclaration],
    annotations: &[ResolvedAnnotation],
    diagnostics: &[ResolvedDiagnosticAnnotation],
) {
    let mut used: HashSet<String> = annotations.iter()
        .flat_map(|ann| ann.targets.iter().map(|t| t.spec.key()))
        .collect();
    used.extend(diagnostics.iter().flat_map(|diagnostic|diagnostic.related.iter())
        .map(|related|related.target.spec.key()));
    let mut unused: Vec<&LocationDeclaration> = locations.iter()
        .filter(|loc| !used.contains(&loc.name))
        .collect();
    if unused.is_empty() {
        return;
    }
    unused.sort_by_key(|loc| (loc.name.clone(), loc.position.row.0, loc.position.col.0));
    let details: Vec<String> = unused.iter()
        .map(|loc| format!("'{}' at line {} col {}",
                           loc.name, loc.position.row.0 + 1, loc.position.col.0 + 1))
        .collect();
    panic!(
        "{} unused @loc declaration(s) (not referenced by any annotation target):\n  {}",
        unused.len(),
        details.join("\n  ")
    );
}

#[track_caller]
fn setup_test(filenames: &[&str]) -> TestSetup {
    setup_test_with_imports(filenames, &[])
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Signature shared by all semantic-lookup entry points
    /// (`definitions_at_fp`, `declarations_at_fp`, ...).
    type LookupFn = fn(&InitActionContext<MockOutput>,
                      &ZeroFilePosition,
                      &mut HashSet<DLSLimitation>)
                      -> Result<Vec<ZeroSpan>, AnalysisLookupError>;

    fn init_logging() {
        let _ = env_logger::try_init();
    }

    #[test]
    fn duplicate_templates_keep_earliest_span() {
        init_logging();
        for _ in 0..8 {
            let setup = setup_test(&["duplicate_template_device.dml",
                                     "duplicate_template_import.dml"]);
            let analysis = setup.analysis.lock().unwrap();
            let device = analysis.get_device_analysis(&setup.main_canon_path)
                .expect("device analysis should exist");
            let duplicates: Vec<_> = device.errors.values().flatten()
                .filter(|error|error.description.starts_with(
                    "Duplicate template name")).collect();
            assert_eq!(duplicates.len(), 1, "{:#?}", duplicates);
            assert!(duplicates[0].span.path()
                    .ends_with("duplicate_template_import.dml"));
            use dls::analysis::templating::objects::DMLNamedMember;
            let bank = device.objects.values().find(|object|
                object.identity() == "b").expect("bank b should exist");
            assert!(bank.get_object("g1").is_some());
            assert!(bank.get_object("g2").is_none());
        }
    }

    #[test]
    fn test_can_load_and_parse_dml_file() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);

        // Verify we can get the isolated analysis
        let analysis_lock = setup.analysis.lock().unwrap();
        let isolated = analysis_lock.get_isolated_analysis(&setup.main_canon_path);
        assert!(isolated.is_ok(), "Failed to get isolated analysis");
    }

    #[test]
    fn test_device_analysis_created() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);

        // Check that device analysis was created
        let analysis_lock = setup.analysis.lock().unwrap();
        let device_count = analysis_lock.device_analysis.len();

        assert!(device_count > 0, "No device analysis was created");
    }

    #[test]
    fn distinct_auto_parameter_assignments_still_conflict() {
        init_logging();
        let setup = setup_test(&["conflicting_auto_parameter.dml"]);
        let analysis = setup.analysis.lock().unwrap();
        let device = analysis.get_device_analysis(&setup.main_canon_path)
            .expect("device analysis should exist");
        let errors: Vec<_> = device.errors.values().flatten().filter(|error|
            error.description.contains("auto-parameter")).collect();
        assert_eq!(errors.len(), 1,
                   "expected one auto-parameter error, got: {:#?}", errors);
    }

    #[test]
    fn repeated_externs_share_a_symbol_and_keep_all_declarations() {
        init_logging();
        let setup = setup_test(&[
            "repeated_externs.dml", "repeated_extern_import.dml"]);
        {
            let analysis = setup.analysis.lock().unwrap();
            let device = analysis.get_device_analysis(&setup.main_canon_path)
                .expect("device analysis should exist");
            let errors: Vec<_> = device.errors.values().flatten().filter(
                |error|!error.description.starts_with("Could not find file;"))
                .collect();
            let descriptions: Vec<_> = errors.iter().map(
                |error|error.description.as_str()).collect();
            assert_eq!(descriptions, vec![
                "Name collision in declaration on 'colliding_name'",
            ], "unexpected extern diagnostics: {:#?}", errors);
            let symbols: Vec<_> = device.symbol_info.all_symbols().collect();
            let unique_ids: HashSet<_> = symbols.iter().map(|symbol|symbol.id)
                .collect();
            assert_eq!(symbols.len(), unique_ids.len(),
                       "all_symbols returned duplicate symbols");
            let merged_externs: Vec<_> = device.symbol_info.variable_symbols
                .values().filter(|symbol|
                    symbol.lock().unwrap().declarations.len() == 3).collect();
            assert_eq!(merged_externs.len(), 2,
                       "each merged extern should be stored exactly once");
            for symbol in merged_externs {
                let symbol = symbol.lock().unwrap();
                assert_eq!(symbol.definitions.len(), 3);
                assert_eq!(symbol.references.len(), 1);
            }
        }
        for annotation in &setup.annotations {
            let position = ZeroFilePosition::new(
                annotation.location.position,
                annotation.location.file_path.as_ref().unwrap().clone());
            for lookup in [definitions_at_fp as LookupFn,
                           declarations_at_fp, references_at_fp] {
                let spans = lookup(&setup.ctx, &position, &mut HashSet::new())
                    .expect("extern lookup should succeed");
                let unique_spans: HashSet<_> = spans.iter().collect();
                assert_eq!(spans.len(), unique_spans.len(),
                           "extern lookup returned duplicate locations: {:?}",
                           spans);
            }
        }
        let declaration_locations: Vec<_> = {
            let analysis = setup.analysis.lock().unwrap();
            let device = analysis.get_device_analysis(&setup.main_canon_path)
                .unwrap();
            device.symbol_info.variable_symbols.values().flat_map(|symbol| {
                let symbol = symbol.lock().unwrap();
                if symbol.declarations.len() == 3 {
                    symbol.declarations.clone()
                } else {
                    vec![]
                }
            }).collect()
        };
        for location in declaration_locations {
            let position = ZeroFilePosition::new(
                location.range.start(), location.path());
            for lookup in [definitions_at_fp as LookupFn, declarations_at_fp] {
                let locations = lookup(&setup.ctx, &position, &mut HashSet::new())
                    .expect("lookup from every extern declaration should succeed");
                assert_eq!(locations.len(), 3);
            }
            let references = references_at_fp(
                &setup.ctx, &position, &mut HashSet::new()).unwrap();
            assert_eq!(references.len(), 1);
        }
        run_annotation_tests(&setup.ctx, &setup.main_file, &setup.annotations);
    }

    #[test]
    fn conditional_paths_do_not_conflict_with_the_same_parameter_assignment() {
        init_logging();
        let setup = setup_test(&["conditional_parameter_paths.dml"]);
        let analysis = setup.analysis.lock().unwrap();
        let device = analysis.get_device_analysis(&setup.main_canon_path)
            .expect("device analysis should exist");
        let errors: Vec<_> = device.errors.values().flatten().filter(|error|
            error.description.starts_with("Conflicting assignments") ||
            error.description.contains("auto-parameter")).collect();
        let mut descriptions: Vec<_> = errors.iter().map(
            |error|error.description.as_str()).collect();
        descriptions.sort();
        assert_eq!(descriptions, vec![
            "Conflicting assignments to parameter 'shared_default'",
            "Conflicting assignments to parameter 'shared_fixed'",
            "Invalid assignment to auto-parameter 'shared_auto'",
        ], "unexpected parameter conflicts: {:#?}", errors);
        for error in errors {
            assert!(!error.related.is_empty());
            assert_eq!(error.related.len(), 1,
                       "duplicate conflicting paths: {:#?}", error);
            assert!(error.related.iter().all(|(span, _)|*span != error.span),
                    "assignment conflicts with itself: {:#?}", error);
        }
    }

    #[test]
    fn hashif_conflicts_respect_branch_reachability() {
        init_logging();
        let setup = setup_test(&["conditional_conflicts.dml"]);
        let analysis = setup.analysis.lock().unwrap();
        let device = analysis.get_device_analysis(&setup.main_canon_path)
            .expect("device analysis should exist");
        let errors: Vec<_> = device.errors.values().flatten().collect();
        let mut conflicts: Vec<_> = errors.iter().filter_map(|error|
            if error.description.starts_with("Name collision in declaration") ||
               error.description.starts_with("Inconsistent object type") {
                Some(error.description.as_str())
            } else {
                None
            }).collect();
        conflicts.sort();

        assert_eq!(conflicts, vec![
            "Inconsistent object type for indeterminate_object",
            "Name collision in declaration on 'indeterminate_name'",
        ], "unexpected conditional conflicts; all errors: {:#?}", errors);
        let dimensionality_conflicts: Vec<_> = errors.iter().filter(|error|
            error.description == "Mismatching number of dimensions in object \
                                  declaration").collect();
        assert_eq!(dimensionality_conflicts.len(), 1,
                   "expected only the indeterminate dimensionality conflict; \
                    all errors: {:#?}", errors);
        assert!(!errors.iter().any(|error|
            error.description.contains("auto-parameter")),
            "unexpected conditional auto-parameter conflict; all errors: {:#?}",
            errors);
    }

    #[test]
    fn test_type_structs() {
        init_logging();
        let setup = setup_test(&["type_structs.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_method_calls() {
        init_logging();
        let setup = setup_test(&["type_method_calls.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_variables() {
        init_logging();
        let setup = setup_test(&["type_variables.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_member_access() {
        init_logging();
        let setup = setup_test(&["type_member_access.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_definitions() {
        init_logging();
        let setup = setup_test(&["type_definitions.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_lookup_misc() {
        init_logging();
        let setup = setup_test(&["lookup_misc.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_lookup_scopes() {
        init_logging();
        let setup = setup_test(&["lookup_scopes.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_diag_structure() {
        init_logging();
        let setup = setup_test(&["diag_structure.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_diag_parameters() {
        init_logging();
        let setup = setup_test(&["diag_parameters.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_diag_methods() {
        init_logging();
        let setup = setup_test(&["diag_methods.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_diag_types() {
        init_logging();
        let setup = setup_test(&["diag_types.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_diag_objects() {
        init_logging();
        let setup = setup_test(&["diag_objects.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_overrides() {
        init_logging();
        let setup = setup_test(&["type_overrides.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_default_calls() {
        init_logging();
        let setup = setup_test(&["type_default_calls.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_returns() {
        init_logging();
        let setup = setup_test(&["type_returns.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_switch_scope() {
        init_logging();
        let setup = setup_test(&["type_switch_scope.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_narrowing() {
        init_logging();
        let setup = setup_test(&["type_narrowing.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_assignments() {
        init_logging();
        let setup = setup_test(&["type_assignments.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_arrays() {
        init_logging();
        let setup = setup_test(&["type_arrays.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_toplevel_structure_parsed() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);

        let analysis_lock = setup.analysis.lock().unwrap();
        let isolated = analysis_lock.get_isolated_analysis(&setup.main_canon_path)
            .expect("Failed to get isolated analysis");

        // Verify device was parsed
        assert!(isolated.toplevel.device.is_some(), "Device not found in toplevel");

        // Count templates
        let template_count = isolated.toplevel.spec.templates.len();
        assert!(template_count >= 2, "Expected at least 2 templates");
    }

    #[test]
    fn test_symbols_created_in_device_analysis() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);

        let analysis_lock = setup.analysis.lock().unwrap();

        // Get the device analysis for this file
        let device_analysis = analysis_lock.get_device_analysis(&setup.main_canon_path)
            .expect("Failed to get device analysis");

        // Check that symbols were created
        let all_symbols: Vec<_> = device_analysis.symbol_info.all_symbols().collect();
        assert!(!all_symbols.is_empty(), "No symbols were created");
    }

    #[test]
    fn test_parse_annotations_from_test_file() {
        init_logging();
        let content = concat!(
            "dml 1.4;\n",
            "device d;\n",
            "template t { // @loc[10]=t_def\n",
            "    param p default 0; // @loc[11]=p_def\n",
            "}\n",
            "bank b is t { // @goto-def[11]->t_def\n",
            "    param p default 1; // @goto-decl[11]->p_def\n",
            "}\n",
        );

        let (locations, operations, diagnostics) = parse_annotations(content, None);

        assert_eq!(locations.len(), 2, "expected 2 @loc declarations");
        assert_eq!(operations.len(), 2, "expected 2 operation annotations");
        assert!(diagnostics.is_empty());

        assert!(locations.iter().any(|l| l.name == "t_def"), "missing t_def");
        assert!(locations.iter().any(|l| l.name == "p_def"), "missing p_def");

        assert!(operations.iter().any(|o| o.operation_type == OperationType::GotoDefinition),
                "expected a goto-def operation");
        assert!(operations.iter().any(|o| o.operation_type == OperationType::GotoDeclaration),
                "expected a goto-decl operation");
    }

    #[test]
    fn test_stacked_annotations_get_correct_line() {
        init_logging();
        // Two comment-only lines followed by a code line.
        // All three @loc annotations should land on the code line (line 2, 0-indexed).
        let content = concat!(
            "// @loc[11]=upper\n",
            "// @loc[21]=middle\n",
            "code_here(); // @loc[1]=on_code\n",
        );

        let (locations, _, _) = parse_annotations(content, None);

        let upper  = locations.iter().find(|l| l.name == "upper")
            .expect("missing upper");
        let middle = locations.iter().find(|l| l.name == "middle")
            .expect("missing middle");
        let on_code = locations.iter().find(|l| l.name == "on_code")
            .expect("missing on_code");

        assert_eq!(upper.line(), on_code.line(),
                   "upper should be on the code line");
        assert_eq!(middle.line(), on_code.line(),
                   "middle should be on the code line");

        // Columns should be preserved as written (minus 1, since file is 1-indexed)
        assert_eq!(upper.col(), 10);
        assert_eq!(middle.col(), 20);
        assert_eq!(on_code.col(), 0);
    }

    #[test]
    fn test_parse_diagnostic_annotations() {
        init_logging();
        let content = concat!(
            "method m(int argument) { // @loc[14]=argument_decl @loc[8]=method_decl\n",
            "// @diag-error: first failure | related->argument_decl: declared here, related->method_decl: method here\n",
            "// @diag-warning: second failure\n",
            "call(); // @goto-def[1]->argument_decl\n",
            "}\n",
        );

        let (locations, operations, diagnostics) = parse_annotations(content, None);
        assert_eq!(locations.len(), 2);
        assert_eq!(operations.len(), 1);
        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].location.line(), 3);
        assert_eq!(diagnostics[0].severity, DiagnosticSeverity::ERROR);
        assert_eq!(diagnostics[0].description, "first failure");
        assert_eq!(diagnostics[0].related.len(), 2);
        assert_eq!(diagnostics[0].related[0].target.name, "argument_decl");
        assert_eq!(diagnostics[0].related[0].description, "declared here");
        assert_eq!(diagnostics[0].related[1].target.name, "method_decl");
        assert_eq!(diagnostics[0].related[1].description, "method here");
        assert_eq!(diagnostics[1].location.line(), 3);
        assert_eq!(diagnostics[1].severity, DiagnosticSeverity::WARNING);
        assert_eq!(diagnostics[1].description, "second failure");
        assert!(diagnostics[1].related.is_empty());
    }

    #[test]
    fn test_parse_cross_file_diagnostic_related_target() {
        init_logging();
        let content = concat!(
            "// @diag-error: bad argument | related->imported_file.dml:argument_decl: declared here\n",
            "call();\n",
        );

        let (_, _, diagnostics) = parse_annotations(content, None);
        let related = &diagnostics[0].related[0];
        assert_eq!(related.target.filename.as_deref(), Some("imported_file.dml"));
        assert_eq!(related.target.name, "argument_decl");
        assert_eq!(related.description, "declared here");
    }

    #[test]
    fn test_negated_target_parsing() {
        init_logging();
        let content = concat!(
            "dml 1.4;\n",
            "device d;\n",
            "// @loc[10]=t_def\n",
            "// @loc[24]=other_def\n",
            "// @loc[34]=quirky_def\n",
            "template t is other { // @goto-def[10]->!t_def,other_def,?quirky_def\n",
            "}\n",
        );

        let (locations, operations, _) = parse_annotations(content, None);
        assert_eq!(locations.len(), 3);
        assert_eq!(operations.len(), 1);

        let op = &operations[0];
        assert_eq!(op.targets.len(), 3, "expected 3 targets");
        assert_eq!(op.targets[0].kind, TargetKind::Negated, "first target should be negated");
        assert_eq!(op.targets[0].name, "t_def");
        assert_eq!(op.targets[1].kind, TargetKind::Positive, "second target should be positive");
        assert_eq!(op.targets[1].name, "other_def");
        assert_eq!(op.targets[2].kind, TargetKind::Questionable, "third target should be questionable");
        assert_eq!(op.targets[2].name, "quirky_def");
    }

    #[test]
    fn test_type_lookup_limitations() {
        init_logging();
        fn limitations_at(setup: &TestSetup, needle: &str, offset: usize,
                          lookup: LookupFn) -> Vec<u64> {
            let content = std::fs::read_to_string(&setup.main_file)
                .expect("failed to read fixture");
            let (row, line) = content.lines().enumerate()
                .find(|(_, line)|line.contains(needle))
                .expect("fixture should contain needle");
            let col = line.find(needle).unwrap() + offset;
            // Spans use canonical paths, which differ from main_file on Windows
            let position = make_file_position(
                setup.main_canon_path.as_path(), row as u32, col as u32);
            let mut limitations = HashSet::new();
            lookup(&setup.ctx, &position, &mut limitations)
                .expect("lookup failed");
            limitations.into_iter().map(|limitation|limitation.issue_num)
                .collect()
        }

        let variables = setup_test(&["type_variables.dml"]);
        assert_eq!(limitations_at(&variables, "typeof(valid) bad_typeof_local", 14,
                                  type_definitions_at_fp), vec![65],
                   "typeof-declared local should report a limitation");
        assert!(limitations_at(&variables, "copied = valid", 0,
                               type_definitions_at_fp).is_empty(),
                "typed local should not report a limitation");
        assert!(limitations_at(&variables, "local int_alias copied", 6,
                               definitions_at_fp).is_empty(),
                "typedef reference should not report a limitation");

        let members = setup_test(&["type_member_access.dml"]);
        assert_eq!(limitations_at(&members, "point_ptr()->x", 13,
                                  definitions_at_fp), vec![65],
                   "member of a call result should report a limitation");
        assert!(limitations_at(&members, "uint32 x;", 0,
                               definitions_at_fp).is_empty(),
                "builtin type reference should not report a limitation");
    }

    #[test]
    fn test_token_at_position_recovers_full_identifier() {
        init_logging();
        // basic_lookup.dml has a line `template base_template { ...`, so
        // `base_template` occupies 0-indexed columns 9..=21.
        let setup = setup_test(&["basic_lookup.dml"]);
        let content = std::fs::read_to_string(&setup.main_file)
            .expect("failed to read fixture");
        let file: TextFile = content.parse().expect("failed to parse fixture text");
        let row = content.lines()
            .position(|line|line.starts_with("template base_template "))
            .expect("fixture should declare base_template") as u32;

        let at = |col: u32| token_at_position(
            &setup.analysis,
            &setup.main_canon_path,
            &file,
            ZeroPosition::from_u32(row, col),
        );

        // Start, middle, and last character of the identifier all resolve to
        // the full token via the AST.
        assert_eq!(at(9),  "base_template", "start of identifier");
        assert_eq!(at(13), "base_template", "middle of identifier");
        assert_eq!(at(21), "base_template", "last character of identifier");
    }

    #[test]
    fn test_can_create_init_action_context() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);

        // Verify the context was created successfully and has device analysis
        let analysis_lock = setup.ctx.analysis.lock().unwrap();
        assert!(!analysis_lock.device_analysis.is_empty(),
                "Context should have device analysis");
    }

    #[test]
    fn idle_eviction_preserves_open_files_and_retained_device_inputs() {
        use std::time::Duration;
        let workspace = tempfile::tempdir().unwrap();
        let vfs = Arc::new(Vfs::new());
        let (sender, _receiver) = crossbeam::channel::unbounded();
        let storage = Arc::new(Mutex::new(AnalysisStorage::init(sender)));
        let load = |name: &str, text: &str| {
            let file = workspace.path().join(name);
            std::fs::write(&file, text).unwrap();
            load_isolated_analysis(&storage, &vfs, &file)
        };
        let shared = load("shared.dml", "dml 1.4;\nparam value = 1;\n");
        let middle = load("middle.dml", "dml 1.4;\nimport \"shared.dml\";\n");
        let active = load("active.dml", "dml 1.4;\ndevice active;\nimport \"middle.dml\";\n");
        let idle = load("idle.dml", "dml 1.4;\ndevice idle;\nimport \"shared.dml\";\n");
        let standalone = load("standalone.dml", "dml 1.4;\n");
        storage.lock().unwrap().update_all_context_dependencies(
            PathResolver::from(Some(workspace.path().to_owned())));
        for root in [&active, &idle] { build_device_analysis_from_storage(&storage, root); }
        let ctx = create_test_init_context::<MockOutput>(Arc::clone(&storage), Arc::clone(&vfs));
        let open = |path: &CanonPath| {
            ctx.direct_opens.lock().unwrap().entry(path.clone()).or_default()
                .insert(dls::lsp_data::parse_uri(path.as_str()).unwrap());
        };
        let sweep = || ctx.discard_overly_old_analysis(Duration::from_secs(60));
        let assert_cached = |path: &CanonPath, expected| {
            assert_eq!(storage.lock().unwrap().has_isolated_analysis(path), expected, "analysis: {:?}", path);
            assert_eq!(vfs.file_is_synced(path).is_ok(), expected, "VFS: {:?}", path);
        };

        open(&standalone);
        storage.lock().unwrap().device_analysis.get_mut(&active).unwrap().timestamp = SystemTime::now();
        sweep();
        assert!(!storage.lock().unwrap().device_analysis.contains_key(&idle));
        assert_cached(&idle, false);
        assert!(storage.lock().unwrap().device_analysis.contains_key(&active));
        for path in [&active, &middle, &shared, &standalone] { assert_cached(path, true); }

        storage.lock().unwrap().device_analysis.get_mut(&active).unwrap().timestamp = SystemTime::UNIX_EPOCH;
        for path in [&active, &shared] {
            open(path);
            sweep();
            assert!(storage.lock().unwrap().device_analysis.contains_key(&active));
            for input in [&active, &middle, &shared] { assert_cached(input, true); }
            ctx.direct_opens.lock().unwrap().remove(path);
        }
        ctx.direct_opens.lock().unwrap().remove(&standalone);
        sweep();
        assert!(storage.lock().unwrap().device_analysis.is_empty());
        for path in [&active, &middle, &shared, &standalone] { assert_cached(path, false); }
    }

    #[test]
    fn client_open_and_close_of_indexed_import() {
        use dls::server::BlockingNotificationAction;
        use lsp_types::{notification::{DidCloseTextDocument, DidOpenTextDocument},
                        DidCloseTextDocumentParams, DidOpenTextDocumentParams,
                        TextDocumentIdentifier, TextDocumentItem};

        let mut setup = setup_test(&["duplicate_template_device.dml", "duplicate_template_import.dml"]);
        setup.ctx.config.lock().unwrap().analyse_on_save = true;
        let import = CanonPath::from_path_buf(setup.main_file.with_file_name("duplicate_template_import.dml")).unwrap();
        let uri = dls::lsp_data::parse_uri(import.as_str()).unwrap();
        let open = |text| DidOpenTextDocumentParams {
            text_document: TextDocumentItem::new(uri.clone(), "dml".into(), 1, text),
        };
        DidOpenTextDocument::handle(open(std::fs::read_to_string(import.as_path()).unwrap()),
                                    &mut setup.ctx, MockOutput).unwrap();
        DidCloseTextDocument::handle(DidCloseTextDocumentParams {
            text_document: TextDocumentIdentifier::new(uri.clone()),
        }, &mut setup.ctx, MockOutput).unwrap();
        {
            let analysis = setup.analysis.lock().unwrap();
            assert!(analysis.has_isolated_analysis(&import));
            assert!(analysis.device_analysis.contains_key(&setup.main_canon_path));
        }
        DidOpenTextDocument::handle(open("dml 1.4;\n".into()), &mut setup.ctx, MockOutput).unwrap();
        let analysis = setup.analysis.lock().unwrap();
        assert!(!analysis.has_isolated_analysis(&import));
        assert!(!analysis.device_analysis.contains_key(&setup.main_canon_path));
    }

    #[test]
    fn open_registry_preserves_exact_uris_until_each_closes() {
        use dls::server::BlockingNotificationAction;
        use lsp_types::{notification::{DidCloseTextDocument, DidOpenTextDocument},
                        DidCloseTextDocumentParams, DidOpenTextDocumentParams,
                        TextDocumentIdentifier, TextDocumentItem, Uri};

        let mut setup = setup_test(&["basic_lookup.dml"]);
        let path = &setup.main_canon_path;
        let original = dls::lsp_data::parse_uri(path.as_str()).unwrap();
        let encoded: Uri = original.as_str().replace("basic_lookup.dml", "%62asic_lookup.dml")
            .parse().unwrap();
        let text = std::fs::read_to_string(path.as_path()).unwrap();
        for uri in [&original, &encoded] {
            DidOpenTextDocument::handle(DidOpenTextDocumentParams {
                text_document: TextDocumentItem::new(uri.clone(), "dml".into(), 1, text.clone()),
            }, &mut setup.ctx, MockOutput).unwrap();
        }
        {
            let opens = setup.ctx.direct_opens.lock().unwrap();
            #[allow(clippy::mutable_key_type, reason = "allowed while we do not modify the userinfo cell")]
            let uris = &opens[path];
            assert_eq!(uris.len(), 2);
            assert!(uris.contains(&original) && uris.contains(&encoded));
        }
        for uri in [&original, &encoded] {
            DidCloseTextDocument::handle(DidCloseTextDocumentParams {
                text_document: TextDocumentIdentifier::new(uri.clone()),
            }, &mut setup.ctx, MockOutput).unwrap();
            let opens = setup.ctx.direct_opens.lock().unwrap();
            if uri == &original {
                assert_eq!(opens[path].iter().collect::<Vec<_>>(), vec![&encoded]);
            } else {
                assert!(!opens.contains_key(path));
            }
        }
    }

    #[test]
    fn test_basic_lookup_annotations() {
        init_logging();
        let setup = setup_test(&["basic_lookup.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_unicode_lookup_annotations() {
        init_logging();
        let setup = setup_test(&["unicode_lookup.dml"]);
        assert!(setup.annotations.iter().all(|annotation|
            matches!(annotation.token.as_str(), "container" | "value" | "read")),
            "unexpected token text: {:?}", setup.annotations);
        run_annotation_tests(&setup.ctx, &setup.main_file, &setup.annotations);
    }

    #[test]
    fn test_multi_level_inheritance() {
        init_logging();
        let setup = setup_test(&["multi_level.dml"]);

        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_cross_file_references() {
        init_logging();
        // Load both files - imported file first, then main file with annotations
        let setup = setup_test(&["cross_file_main.dml", "imported_file.dml"]);

        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_simple_symbolic_annotations() {
        init_logging();
        let setup = setup_test(&["simple_symbolic.dml"]);

        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_name_lookup() {
        init_logging();
        let setup = setup_test(&["type_name_lookup.dml"]);

        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_goto_implementation_comprehensive() {
        init_logging();
        // Test comprehensive goto-implementation scenarios:
        // - Methods: find all overriding declarations
        // - Templates: find all instantiation sites
        let setup = setup_test(&["goto_impl_test.dml"]);

        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_interfaces() {
        init_logging();
        let setup = setup_test(&["type_interfaces.dml"]);
        run_fixture_annotations(&setup);
    }

    #[test]
    fn test_type_template_types() {
        init_logging();
        let setup = setup_test(&["type_template_types.dml"]);
        run_fixture_annotations(&setup);
    }

    /// Helper function to run annotation tests.
    #[track_caller]
    fn run_annotation_tests(
        ctx: &InitActionContext<MockOutput>,
        test_file: &Path,
        annotations: &[ResolvedAnnotation],
    ) {
        let mut goto_def = Vec::new();
        let mut goto_decl = Vec::new();
        let mut goto_impl = Vec::new();
        let mut find_refs = Vec::new();
        let mut goto_type_def = Vec::new();

        for ann in annotations {
            match ann.operation_type {
                OperationType::GotoDefinition => goto_def.push(ann),
                OperationType::GotoDeclaration => goto_decl.push(ann),
                OperationType::GotoImplementation => goto_impl.push(ann),
                OperationType::FindReferences => find_refs.push(ann),
                OperationType::GotoTypeDefinition => goto_type_def.push(ann),
            }
        }

        let mut all_sections = Vec::new();
        let mut total_failures = 0usize;

        let mut run = |anns: &[&ResolvedAnnotation], op_type, lookup_fn: LookupFn| {
            if anns.is_empty() {
                return;
            }
            let (fail_count, total, failures) =
                test_goto_operation(ctx, test_file, anns, lookup_fn);
            if !failures.is_empty() {
                total_failures += fail_count;
                all_sections.push(format!(
                    "{} out of {} {} annotation(s) failed:\n  {}",
                    fail_count, total, op_type,
                    failures.join("\n  ")
                ));
            }
        };

        run(&goto_def,  OperationType::GotoDefinition,     definitions_at_fp);
        run(&goto_decl, OperationType::GotoDeclaration,    declarations_at_fp);
        run(&goto_impl, OperationType::GotoImplementation, implementations_at_fp);
        run(&find_refs, OperationType::FindReferences,     references_at_fp);
        run(&goto_type_def, OperationType::GotoTypeDefinition, type_definitions_at_fp);

        assert!(all_sections.is_empty(),
            "{} annotation failure(s):\n\n{}",
            total_failures,
            all_sections.join("\n\n"));
    }

    #[track_caller]
    fn run_fixture_annotations(setup: &TestSetup) {
        run_annotation_tests(&setup.ctx, &setup.main_file, &setup.annotations);
        if !setup.diagnostics.is_empty() {
            run_diagnostic_annotations(setup);
        }
    }

    fn related_matches(
        expected: &DiagnosticRelated<ResolvedTarget>,
        span: &ZeroSpan,
        description: &str,
    ) -> bool {
        rel_to_test_files(&span.path()) == expected.target.filename()
            && span.range.contains_pos(expected.target.position)
            && description.contains(&expected.description)
    }

    fn diagnostic_matches(
        expected: &ResolvedDiagnosticAnnotation,
        actual: &dls::analysis::DMLError,
    ) -> bool {
        let expected_file = expected.location.file_path.as_deref()
            .map(rel_to_test_files)
            .unwrap_or_default();
        if rel_to_test_files(&actual.span.path()) != expected_file
            || actual.span.range.row_start.0 != expected.location.line()
            || !actual.description.contains(&expected.description)
            || actual.severity.unwrap_or(DiagnosticSeverity::ERROR) != expected.severity
            || actual.related.len() != expected.related.len()
        {
            return false;
        }

        let mut matched = vec![false; actual.related.len()];
        expected.related.iter().all(|related| {
            actual.related.iter().enumerate().find(|(index, (span, description))|
                !matched[*index] && related_matches(related, span, description))
                .map(|(index, _)| matched[index] = true)
                .is_some()
        })
    }

    fn format_diagnostic(
        file: &Path,
        error: &dls::analysis::DMLError,
    ) -> String {
        let related = error.related.iter().map(|(span, description)|format!(
            "{}:{}:{}: {}",
            rel_to_test_files(&span.path()),
            span.range.row_start.0 + 1,
            span.range.col_start.0 + 1,
            description,
        )).collect::<Vec<_>>();
        format!(
            "{}:{}:{} [{:?}]: {}{}",
            rel_to_test_files(file),
            error.span.range.row_start.0 + 1,
            error.span.range.col_start.0 + 1,
            error.severity.unwrap_or(DiagnosticSeverity::ERROR),
            error.description,
            if related.is_empty() { String::new() }
            else { format!("\n    related: {}", related.join("\n             ")) },
        )
    }

    #[track_caller]
    fn run_diagnostic_annotations(setup: &TestSetup) {
        let analysis = setup.analysis.lock().unwrap();
        let fixture_paths: HashSet<_> = setup.fixture_paths.iter()
            .map(|path|rel_to_test_files(path))
            .collect();
        let device_errors = analysis.get_device_analysis(&setup.main_canon_path)
            .into_iter()
            .flat_map(|device|device.errors.iter())
            .flat_map(|(path, errors)|errors.iter()
                      .map(move |error|(path.clone(), error)));
        let isolated_errors = analysis.isolated_analysis.values()
            .map(|isolated|&isolated.stored)
            .flat_map(|isolated|isolated.errors.iter()
                      .map(move |error|(isolated.path.to_path_buf(), error)));
        let mut actual: Vec<_> = device_errors.chain(isolated_errors)
            .filter(|(path, _)| fixture_paths.contains(&rel_to_test_files(path)))
            .filter(|(_, error)|!error.description.starts_with("Could not find file;"))
            .collect();
        actual.sort_by_key(|(path, error)|(
            rel_to_test_files(path),
            error.span.range.row_start.0,
            error.span.range.col_start.0,
            error.description.clone(),
        ));

        let mut consumed = vec![false; actual.len()];
        let mut missing = Vec::new();
        for expected in &setup.diagnostics {
            let matched = actual.iter().enumerate().find(|(index, (_, error))|
                !consumed[*index] && diagnostic_matches(expected, error));
            if let Some((index, _)) = matched {
                consumed[index] = true;
            } else {
                let file = expected.location.file_path.as_deref()
                    .map(rel_to_test_files)
                    .unwrap_or_else(||"<unknown>".to_string());
                missing.push(format!(
                    "{}:{} [{:?}]: {} ({} related)",
                    file,
                    expected.location.line() + 1,
                    expected.severity,
                    expected.description,
                    expected.related.len(),
                ));
            }
        }

        let unexpected: Vec<_> = actual.iter().enumerate()
            .filter(|(index, _)|!consumed[*index])
            .map(|(_, (path, error))|format_diagnostic(path, error))
            .collect();
        assert!(missing.is_empty() && unexpected.is_empty(),
            "diagnostic annotation mismatch:\n  missing:\n    {}\n  unexpected:\n    {}",
            if missing.is_empty() { "<none>".to_string() }
            else { missing.join("\n    ") },
            if unexpected.is_empty() { "<none>".to_string() }
            else { unexpected.join("\n    ") });
    }

    /// Path of `p` relative to `tests/test_files/`, or the full path
    /// string if it falls outside that directory.
    fn rel_to_test_files(p: &Path) -> String {
        let base = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("tests/test_files");
        let canon_base = base.canonicalize().unwrap_or(base);
        let raw = p.strip_prefix(&canon_base)
            .map(|r| r.to_string_lossy().into_owned())
            .unwrap_or_else(|_| p.to_string_lossy().into_owned());
        if std::path::MAIN_SEPARATOR != '/' {
            raw.replace(std::path::MAIN_SEPARATOR, "/")
        } else {
            raw
        }
    }

    /// Check whether a span matches a target's expected position and file.
    fn target_matches_span(target: &ResolvedTarget, span: &ZeroSpan) -> bool {
        let position_matches = span.range.row_start.0 == target.line()
            && span.range.col_start.0 == target.col();
        position_matches && rel_to_test_files(&span.path()) == target.filename()
    }

    /// Format a human-readable display string for a missing target.
    fn format_missing_target(target: &ResolvedTarget) -> String {
        format!("'{}' @ {}:{}:{}",
                target.name, target.filename(), target.line() + 1, target.col() + 1)
    }

    /// Match targets against returned spans.
    /// Returns `(found_positive, found_questionable, failures)` where
    /// `failures` are formatted error strings.
    fn match_targets_against_spans(
        targets: &[ResolvedTarget],
        spans: &[&ZeroSpan],
    ) -> (usize, usize, Vec<String>) {
        let mut found_positive = 0;
        let mut found_questionable = 0;
        let mut failures = Vec::new();
        for target in targets {
            let present = spans.iter().any(|span| target_matches_span(target, span));
            match target.kind {
                TargetKind::Positive => {
                    if present {
                        found_positive += 1;
                    } else {
                        failures.push(format!("missing: {}",
                                              format_missing_target(target)));
                    }
                }
                TargetKind::Negated => {
                    if present {
                        failures.push(format!("unexpectedly present: {}",
                                              format_missing_target(target)));
                    }
                }
                TargetKind::Questionable => {
                    if present {
                        found_questionable += 1;
                    } else {
                        failures.push(format!(
                            "questionable target absent (regression or fix?): {}",
                            format_missing_target(target)));
                    }
                }
            }
        }
        (found_positive, found_questionable, failures)
    }

    /// Deduplicate spans and optionally filter to the query file.
    /// Returns the relevant (deduplicated) spans.
    ///
    /// An empty target list asserts "no results anywhere", so we keep spans
    /// from every file in that case. With non-empty same-file-only targets,
    /// we only assert about same-file spans and ignore cross-file results.
    fn deduplicate_spans<'a>(
        spans: &'a [ZeroSpan],
        ann: &ResolvedAnnotation,
        test_file: &Path,
    ) -> Vec<&'a ZeroSpan> {
        let query_file_path = ann.location.file_path.as_deref().unwrap_or(test_file);
        let query_rel = rel_to_test_files(query_file_path);
        let has_cross_file_targets = ann.targets.iter().any(|t| t.filename() != query_rel);
        let keep_all_files = has_cross_file_targets || ann.targets.is_empty();
        let mut seen_positions = HashSet::new();
        let mut result = Vec::new();
        for span in spans {
            let span_rel = rel_to_test_files(&span.path());
            let key = (span.range.row_start.0, span.range.col_start.0, span_rel.clone());
            if !seen_positions.insert(key) {
                continue;
            }
            if keep_all_files || span_rel == query_rel {
                result.push(span);
            }
        }
        result
    }

    /// Find extra (unexpected) spans that don't match any positive or
    /// questionable target. Negated targets are excluded — they're already
    /// validated in `match_targets_against_spans`. Questionable targets are
    /// treated like positive ones here so we don't double-report a known bug.
    /// Returns formatted display strings for each extra span.
    fn find_extra_spans(ann: &ResolvedAnnotation, spans: &[&ZeroSpan]) -> Vec<String> {
        spans.iter()
            .filter(|span| !ann.targets.iter().any(|t|
                !matches!(t.kind, TargetKind::Negated)
                && target_matches_span(t, span)))
            .map(|span| {
                format!("{}:{}:{}", rel_to_test_files(&span.path()),
                        span.range.row_start.0 + 1, span.range.col_start.0 + 1)
            })
            .collect()
    }

    /// Evaluate a single annotation against lookup results.
    /// Returns Ok(summary) on success, Err(detail) on failure.
    fn evaluate_annotation(
        ann: &ResolvedAnnotation,
        spans: &[ZeroSpan],
        test_file: &Path,
        location_str: &str,
    ) -> Result<String, String> {
        let relevant = deduplicate_spans(spans, ann, test_file);
        let positive_count = ann.targets.iter()
            .filter(|t| matches!(t.kind, TargetKind::Positive)).count();
        let negated_count = ann.targets.iter()
            .filter(|t| matches!(t.kind, TargetKind::Negated)).count();
        let questionable_count = ann.targets.iter()
            .filter(|t| matches!(t.kind, TargetKind::Questionable)).count();
        let (found_positive, found_questionable, target_failures) =
            match_targets_against_spans(&ann.targets, &relevant);
        let extra_targets = find_extra_spans(ann, &relevant);

        let counts_suffix = |sep: &str| {
            let mut s = String::new();
            if negated_count > 0 {
                s.push_str(&format!("{sep}{} negated", negated_count));
            }
            if questionable_count > 0 {
                s.push_str(&format!("{sep}{}/{} questionable",
                                    found_questionable, questionable_count));
            }
            s
        };

        if target_failures.is_empty() && extra_targets.is_empty() {
            let mut summary = format!("✓ {} {} on '{}' found {}/{} expected",
                                      location_str, ann.operation_type, ann.token,
                                      found_positive, positive_count);
            if negated_count > 0 {
                summary.push_str(&format!(", {} correctly absent", negated_count));
            }
            if questionable_count > 0 {
                summary.push_str(&format!(", {} questionable (known-bug) still present",
                                          questionable_count));
            }
            return Ok(summary);
        }

        let mut detail = format!("✗ {} {} on '{}' found {}/{} expected",
                                 location_str, ann.operation_type, ann.token,
                                 found_positive, positive_count);
        detail.push_str(&counts_suffix(", "));
        for f in &target_failures {
            detail.push_str(&format!("\n      {}", f));
        }
        for e in &extra_targets {
            detail.push_str(&format!("\n      extra:   {}", e));
        }
        Err(detail)
    }

    /// Generic function to test any goto operation.
    /// Accepts a pre-filtered slice of annotations.
    /// Returns `(failure_count, total_count, failure_details)`
    fn test_goto_operation(
        ctx: &InitActionContext<MockOutput>,
        test_file: &Path,
        test_annotations: &[&ResolvedAnnotation],
        lookup_fn: LookupFn,
    ) -> (usize, usize, Vec<String>) {
        let mut failures = Vec::new();

        for ann in test_annotations {
            let query_file = ann.location.file_path.as_deref().unwrap_or(test_file);
            let file_pos = make_file_position(query_file, ann.location.line(), ann.location.col());
            let mut limitations = HashSet::new();

            let query_filename = query_file.file_name()
                .and_then(|n| n.to_str())
                .unwrap_or("<unknown>");
            let location_str = format!("{}:{}:{}",
                                       query_filename,
                                       ann.location.line() + 1,
                                       ann.location.col() + 1);

            match lookup_fn(ctx, &file_pos, &mut limitations) {
                Ok(spans) => {
                    if let Err(detail) = evaluate_annotation(ann, &spans, test_file, &location_str) {
                        failures.push(detail);
                    }
                }
                Err(e) => {
                    failures.push(format!("✗ {} error: {:?}", location_str, e));
                }
            }
        }

        let fail_count = failures.len();
        (fail_count, test_annotations.len(), failures)
    }

    /// Goto-def on an `import "./..."` in a device file should resolve to
    /// the imported commoncode file (relative path resolution).
    #[test]
    fn test_goto_def_on_relative_import() {
        init_logging();
        let setup = setup_test(
            &["imports/test1_device.dml", "imports/test1_common.dml"],
        );
        run_fixture_annotations(&setup);
    }

    /// Goto-def on an import in a commoncode file should also resolve, so
    /// chains of commoncode-only imports can be navigated.
    #[test]
    fn test_goto_def_on_commoncode_import() {
        init_logging();
        let setup = setup_test(
            &[
                "imports/test2_device.dml",
                "imports/test2_common_a.dml",
                "imports/test2_common_b.dml",
            ],
        );
        run_fixture_annotations(&setup);
    }

    /// When the same commoncode file is imported by two devices that
    /// resolve a given import string to different files (via different
    /// include paths), goto-def on that import should return BOTH
    /// resolutions.
    #[test]
    fn test_goto_def_on_import_resolves_per_device_context() {
        init_logging();
        let setup = setup_test_with_imports(
            &[
                "imports/test3_device_a.dml",
                "imports/test3_device_b.dml",
                "imports/test3_common.dml",
            ],
            &[
                ("imports/test3_device_a.dml", &["imports/test3_inc_a"]),
                ("imports/test3_device_b.dml", &["imports/test3_inc_b"]),
            ],
        );

        // Find the canonical paths of the two expected `shared.dml` targets.
        let base_dir = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("tests/test_files");
        let expected_a = CanonPath::from_path_buf(
            base_dir.join("imports/test3_inc_a/shared.dml")).unwrap();
        let expected_b = CanonPath::from_path_buf(
            base_dir.join("imports/test3_inc_b/shared.dml")).unwrap();

        // The import we're testing is `import "shared.dml";` on line 6
        // (0-indexed row 5) of test3_common.dml. Position the lookup inside
        // the quoted import string (col 11, 1-indexed => col 10, 0-indexed).
        let common_path = base_dir.join("imports/test3_common.dml");
        let file_pos = make_file_position(&common_path, 5, 10);

        let mut limitations = HashSet::new();
        let spans = definitions_at_fp(&setup.ctx, &file_pos, &mut limitations)
            .expect("definitions_at_fp failed");

        let result_paths: HashSet<PathBuf> = spans.iter()
            .map(|s| s.path())
            .collect();

        assert!(result_paths.contains(expected_a.as_path()),
                "expected to find variant-A shared.dml at {:?}, got {:?}",
                expected_a.as_path(), result_paths);
        assert!(result_paths.contains(expected_b.as_path()),
                "expected to find variant-B shared.dml at {:?}, got {:?}",
                expected_b.as_path(), result_paths);
        assert_eq!(spans.len(), 2,
                   "expected exactly 2 targets, got {}: {:?}",
                   spans.len(), result_paths);

        // Each result span should be at (0,0) per definitions_at_fp's
        // file-reference contract.
        for span in &spans {
            assert_eq!(span.range.row_start.0, 0);
            assert_eq!(span.range.col_start.0, 0);
        }
    }
}
