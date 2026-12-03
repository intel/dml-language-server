//  © 2024 Intel Corporation
//  SPDX-License-Identifier: Apache-2.0 and MIT
//! SCIP (Source Code Intelligence Protocol) export support.
//!
//! This module walks the structural tree of each `IsolatedAnalysis`
//! to produce SCIP symbols based on code namespaces.
//!
//! For example, a method `foo` inside template `t` in file
//! `src/dev.dml` gets the symbol:
//!
//! ```text
//! dml simics . . src. `dev.dml`. t# foo().
//! ```
//!
//! The symbol path is: file path segments (as term descriptors) →
//! template/object nesting (as type/term descriptors) → leaf symbol.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use protobuf::Enum;
use protobuf::MessageField;

use scip::types::{
    Document, Index, Metadata, Occurrence, PositionEncoding, Relationship,
    SymbolInformation, SymbolRole, ToolInfo,
    symbol_information::Kind as ScipSymbolKind,
};

use crate::analysis::structure::objects::{
    CompObjectKind, DMLObjectCommon, MethodArgument, MethodModifier,
};
use crate::analysis::structure::toplevel::{ObjectDecl, StatementSpec};
use crate::analysis::symbols::{DMLSymbolKind, SymbolSource};
use crate::analysis::templating::objects::DMLNamedMember;
use crate::analysis::templating::types::{direct_members, TypeUse};
use crate::analysis::reference::Reference;
use crate::analysis::{DeviceAnalysis, LocationSpan};
use crate::analysis::IsolatedAnalysis;
use crate::Span as ZeroSpan;
use crate::file_management::CanonPath;

use log::debug;

// ---------------------------------------------------------------------------
// Shared types and utilities
// ---------------------------------------------------------------------------

/// Per-file import resolution data for SCIP export.
///
/// Maps each source file (canonical path) to its list of
/// (import_statement_span, resolved_target_canonical_path) pairs.
pub type FileImportData = HashMap<CanonPath, Vec<(ZeroSpan, CanonPath)>>;

/// Map from declaration name spans to the SCIP symbol strings
/// emitted during the structural walk.  Built in the first pass
/// and consumed by the relationship-extraction pass to resolve
/// both source and target symbols from actual emitted data.
pub type SpanSymbolMap = HashMap<ZeroSpan, String>;

/// Extract relationship data from DeviceAnalysis semantic models.
///
/// Uses the `span_map` (built during the structural walk) to resolve
/// both source and target SCIP symbols from their declaration spans.
/// Returns a map from source SCIP symbol string → relationships,
/// which can be applied to SymbolInformation entries in the final index.
///
/// This covers:
/// - Template instantiation: composite objects → templates they `is`
/// - Method overrides: methods → the method they override via `default`
fn extract_relationships(
    devices: &[&DeviceAnalysis],
    span_map: &SpanSymbolMap,
) -> HashMap<String, Vec<Relationship>> {
    let mut result: HashMap<String, Vec<Relationship>> = HashMap::new();

    for device in devices {
        let container = &device.objects;

        // --- Composite object → template instantiation ---
        for (key, sym_ref) in &device.symbol_info.object_symbols {
            let sym = sym_ref.symbol.lock().unwrap();
            let source_span = &sym.loc;

            // Look up the SCIP symbol emitted for this object
            let Some(source_scip) = span_map.get(source_span) else {
                continue;
            };

            if let Some(comp_obj) = container.get(*key) {
                let mut rels: Vec<Relationship> = Vec::new();

                // Template instantiation relationships
                for templ_arc in comp_obj.templates.values() {
                    if let Some(loc) = &templ_arc.location {
                        // Look up the template's emitted SCIP symbol
                        if let Some(target_scip) = span_map.get(loc) {
                            let mut rel = Relationship::new();
                            rel.symbol = target_scip.clone();
                            rel.is_implementation = true;
                            rels.push(rel);
                        }
                    }
                }

                if !rels.is_empty() {
                    result.entry(source_scip.clone())
                        .or_default()
                        .extend(rels);
                }
            }
        }

        // --- Method → override relationships ---
        for key_map in device.symbol_info.method_symbols.values() {
            for sym_ref in key_map.values() {
                let sym = sym_ref.symbol.lock().unwrap();
                if let SymbolSource::Method(_, methref) = &sym.source {
                    let source_span = methref.location();
                    let Some(source_scip) = span_map.get(source_span) else {
                        continue;
                    };

                    if let Some(default_call) = methref.get_default() {
                        let mut rels: Vec<Relationship> = Vec::new();
                        for overridden in default_call.flat_refs() {
                            let target_span = overridden.location();
                            if let Some(target_scip) = span_map.get(target_span) {
                                if target_scip != source_scip {
                                    let mut rel = Relationship::new();
                                    rel.symbol = target_scip.clone();
                                    rel.is_implementation = true;
                                    rels.push(rel);
                                }
                            }
                        }
                        if !rels.is_empty() {
                            result.entry(source_scip.clone())
                                .or_default()
                                .extend(rels);
                        }
                    }
                }
            }
        }

        // --- Template → template inheritance (is) ---
        for sym_ref in device.symbol_info.template_symbols.values() {
            let sym = sym_ref.symbol.lock().unwrap();
            let source_span = &sym.loc;

            let Some(source_scip) = span_map.get(source_span) else {
                continue;
            };

            if let SymbolSource::Template(templ_arc) = &sym.source {
                let mut rels: Vec<Relationship> = Vec::new();

                for parent_trait in templ_arc.traitspec.parents.values() {
                    if let Some(loc) = &parent_trait.loc {
                        if let Some(target_scip) = span_map.get(loc) {
                            let mut rel = Relationship::new();
                            rel.symbol = target_scip.clone();
                            rel.is_implementation = true;
                            rels.push(rel);
                        }
                    }
                }

                if !rels.is_empty() {
                    result.entry(source_scip.clone())
                        .or_default()
                        .extend(rels);
                }
            }
        }
    }

    // Deduplicate relationships across devices (multiple devices
    // may share source files and produce identical relationships).
    for rels in result.values_mut() {
        rels.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        rels.dedup_by(|a, b| a.symbol == b.symbol);
    }

    result
}

/// Build a `file://`-prefixed project root URI with a trailing slash.
fn make_project_root_uri(root: &Path) -> String {
    let s = root.to_string_lossy();
    if s.ends_with('/') {
        format!("file://{s}")
    } else {
        format!("file://{s}/")
    }
}

/// Convert a ZeroSpan range into the SCIP occurrence range format.
///
/// SCIP uses `[startLine, startChar, endLine, endChar]` (4 elements)
/// or `[startLine, startChar, endChar]` (3 elements, same-line).
/// All values are 0-based.
fn span_to_scip_range(span: &ZeroSpan) -> Vec<i32> {
    let r = &span.range;
    vec![
        r.row_start.0 as i32,
        r.col_start.0 as i32,
        r.row_end.0 as i32,
        r.col_end.0 as i32,
    ]
}

/// Map a DMLSymbolKind to a SCIP SymbolInformation Kind.
fn dml_kind_to_scip_kind(kind: &DMLSymbolKind) -> ScipSymbolKind {
    match kind {
        DMLSymbolKind::CompObject(comp_kind) => match comp_kind {
            CompObjectKind::Interface => ScipSymbolKind::Interface,
            CompObjectKind::Implement => ScipSymbolKind::Object,
            _ => ScipSymbolKind::Object,
        },
        DMLSymbolKind::Parameter => ScipSymbolKind::Constant,
        DMLSymbolKind::Constant => ScipSymbolKind::Constant,
        DMLSymbolKind::Extern => ScipSymbolKind::Variable,
        DMLSymbolKind::Field => ScipSymbolKind::Field,
        DMLSymbolKind::Hook => ScipSymbolKind::Event,
        DMLSymbolKind::Local => ScipSymbolKind::Variable,
        DMLSymbolKind::Loggroup => ScipSymbolKind::Constant,
        DMLSymbolKind::Method => ScipSymbolKind::Method,
        DMLSymbolKind::MethodArg => ScipSymbolKind::Parameter,
        DMLSymbolKind::Saved => ScipSymbolKind::Variable,
        DMLSymbolKind::Session => ScipSymbolKind::Variable,
        DMLSymbolKind::Template => ScipSymbolKind::Class,
        DMLSymbolKind::Typedef => ScipSymbolKind::TypeAlias,
    }
}

/// Check whether a character is a SCIP identifier character.
///
/// Per the SCIP symbol grammar:
///   `<identifier-character> ::= '_' | '+' | '-' | '$' | ASCII letter or digit`
fn is_scip_identifier_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || matches!(c, '_' | '+' | '-' | '$')
}

/// Append a name to `out` as a SCIP descriptor identifier.
///
/// Names consisting entirely of SCIP identifier characters are emitted
/// as-is (a "simple identifier").  Names that contain other characters
/// (e.g. dots, spaces) are backtick-escaped, with interior backticks
/// doubled.
///
/// Writing directly into a caller-provided buffer avoids the
/// intermediate `String` allocation that `sanitize_name` would
/// otherwise produce on every emission.
fn push_sanitized(out: &mut String, name: &str) {
    if !name.is_empty() && name.chars().all(is_scip_identifier_char) {
        out.push_str(name);
    } else {
        out.push('`');
        for c in name.chars() {
            if c == '`' {
                out.push_str("``");
            } else {
                out.push(c);
            }
        }
        out.push('`');
    }
}

/// Encode a name as a SCIP descriptor identifier (allocating variant).
fn sanitize_name(name: &str) -> String {
    let mut out = String::new();
    push_sanitized(&mut out, name);
    out
}

/// Build a SCIP symbol string representing a DML source file.
///
/// File symbols use the path relative to the project root (or the
/// full path for external files) as the descriptor.  Each path
/// component becomes a term descriptor with proper SCIP escaping.
fn make_file_symbol(path: &Path, project_root: &Path) -> String {
    let mut out = String::from("dml simics . . ");
    push_file_descriptors(&mut out, path, project_root);
    out
}

/// Append the file-path descriptor block (each path component as a
/// term descriptor) to `out`.
fn push_file_descriptors(out: &mut String, path: &Path, project_root: &Path) {
    let rel = path.strip_prefix(project_root).unwrap_or(path);
    for component in rel.components() {
        if let Some(s) = component.as_os_str().to_str() {
            push_sanitized(out, s);
            out.push('.');
        }
    }
}

/// Extract import resolution data from an AnalysisStorage for a set
/// of device analyses.
///
/// For each file involved in any of the given devices, collects the
/// (import_span, resolved_path) pairs from the IsolatedAnalysis
/// import data and the import_map resolution data.
pub fn extract_import_data(
    isolated_analyses: &HashMap<CanonPath,
        crate::actions::analysis_storage::TimestampedStorage<IsolatedAnalysis>>,
    import_map: &HashMap<CanonPath,
        HashMap<Option<CanonPath>,
                HashMap<crate::analysis::structure::objects::Import, CanonPath>>>,
    devices: &[&DeviceAnalysis],
) -> FileImportData {
    let mut result = FileImportData::new();
    for device in devices {
        let device_context = Some(device.path.clone());
        for file_path in &device.dependant_files {
            if result.contains_key(file_path) {
                continue;
            }
            let mut imports = Vec::new();
            if let Some(analysis) = isolated_analyses.get(file_path) {
                let context_map = import_map.get(file_path);
                let resolved = context_map
                    .and_then(|cm| cm.get(&device_context))
                    .or_else(|| context_map.and_then(|cm| cm.get(&None)));
                for import_decl in analysis.stored.get_imports() {
                    let import = &import_decl.obj;
                    if let Some(resolved_map) = resolved {
                        if let Some(canon) = resolved_map.get(import) {
                            imports.push((import.span, canon.clone()));
                        }
                    }
                }
            }
            result.insert(file_path.clone(), imports);
        }
    }
    result
}

/// Holds per-file occurrence and symbol information data
/// that will be assembled into SCIP Documents.
///
/// Uses HashMaps keyed by dedup keys so that duplicate entries
/// from multiple device analyses are naturally collapsed.
#[derive(Default, Clone)]
struct FileData {
    /// Occurrences keyed by (symbol, range, roles) to avoid duplicates.
    occurrences: HashMap<(String, Vec<i32>, i32), Occurrence>,
    /// SymbolInformation keyed by SCIP symbol string.
    symbols: HashMap<String, SymbolInformation>,
}

impl FileData {
    /// Insert an occurrence, deduplicating by (symbol, range, roles).
    fn add_occurrence(&mut self, occ: Occurrence) {
        let key = (
            occ.symbol.clone(),
            occ.range.clone(),
            occ.symbol_roles,
        );
        self.occurrences.entry(key).or_insert(occ);
    }

    /// Insert a SymbolInformation entry, deduplicating by symbol string.
    fn add_symbol_info(&mut self, sym_info: SymbolInformation) {
        self.symbols.entry(sym_info.symbol.clone()).or_insert(sym_info);
    }

    fn into_vecs(self) -> (Vec<Occurrence>, Vec<SymbolInformation>) {
        let mut occs: Vec<_> = self.occurrences.into_values().collect();
        occs.sort_by(|a, b| a.range.cmp(&b.range));
        let mut syms: Vec<_> = self.symbols.into_values().collect();
        syms.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        (occs, syms)
    }
}

// ---------------------------------------------------------------------------
// Namespace path construction
// ---------------------------------------------------------------------------

/// Descriptor suffix for SCIP symbol construction.
#[derive(Debug, Clone, Copy)]
enum DescriptorSuffix {
    /// Term descriptor: `name.`
    Term,
    /// Type descriptor: `name#`
    Type,
    /// Method descriptor: `name().`
    Method,
}

impl DescriptorSuffix {
    fn as_str(self) -> &'static str {
        match self {
            DescriptorSuffix::Term => ".",
            DescriptorSuffix::Type => "#",
            DescriptorSuffix::Method => "().",
        }
    }
}

/// Incremental builder for the SCIP symbol string of nested
/// declarations within a single file.
///
/// Maintains the full symbol prefix
/// `dml simics . . <file_descriptors> <segment_descriptors>...`
/// in a single `String` that grows on `push` and shrinks on `pop`.
/// This avoids rebuilding the entire prefix (file path components +
/// every ancestor segment, each re-sanitized) for every emitted
/// declaration, which was previously the dominant cost of the walk
/// for deep object trees.
struct NamespaceBuilder {
    /// Current accumulated symbol string.
    buf: String,
    /// Stack of buffer lengths so `pop` can truncate back to the
    /// pre-push state in O(1).
    lengths: Vec<usize>,
}

impl NamespaceBuilder {
    fn new(file_path: &Path, project_root: &Path) -> Self {
        let mut buf = String::from("dml simics . . ");
        push_file_descriptors(&mut buf, file_path, project_root);
        Self {
            buf,
            lengths: Vec::new(),
        }
    }

    /// Push a code-namespace segment onto the builder, appending its
    /// sanitized name and descriptor suffix to the buffer.
    fn push(&mut self, name: &str, suffix: DescriptorSuffix) {
        self.lengths.push(self.buf.len());
        push_sanitized(&mut self.buf, name);
        self.buf.push_str(suffix.as_str());
    }

    /// Pop the most recently pushed segment, truncating the buffer.
    fn pop(&mut self) {
        let len = self.lengths.pop().expect("unbalanced NamespaceBuilder pop");
        self.buf.truncate(len);
    }

    /// The current full SCIP symbol string for the active namespace.
    fn current(&self) -> &str {
        &self.buf
    }
}

/// Build a document-local SCIP symbol for a method argument or local.
fn make_local_symbol(name: &str, id: u64) -> String {
    format!("local {}_{}", sanitize_name(name), id)
}

// ---------------------------------------------------------------------------
// Symbol emission helpers
// ---------------------------------------------------------------------------

/// Emit a definition occurrence + SymbolInformation for a named
/// declaration whose SCIP symbol uses a term descriptor.
fn emit_term_symbol(
    object: &DMLObjectCommon,
    scip_kind: ScipSymbolKind,
    doc_text: &str,
    namespace: &mut NamespaceBuilder,
    file_data: &mut FileData,
    span_map: &mut SpanSymbolMap,
) {
    let name = &object.name.val;
    let name_span = &object.name.span;
    let full_span = &object.span;

    namespace.push(name, DescriptorSuffix::Term);
    let sym: String = namespace.current().to_string();

    span_map.insert(*name_span, sym.clone());

    let mut occ = Occurrence::new();
    occ.range = span_to_scip_range(name_span);
    occ.symbol = sym.clone();
    occ.symbol_roles = SymbolRole::Definition.value();
    occ.enclosing_range = span_to_scip_range(full_span);
    file_data.add_occurrence(occ);

    let mut sym_info = SymbolInformation::new();
    sym_info.symbol = sym;
    sym_info.kind = scip_kind.into();
    sym_info.display_name = name.clone();
    sym_info.documentation = vec![doc_text.to_string()];
    file_data.add_symbol_info(sym_info);

    namespace.pop();
}

// ---------------------------------------------------------------------------
// Recursive structural-tree walk
// ---------------------------------------------------------------------------

/// Recursively walk a `StatementSpec` and emit SCIP definition
/// occurrences and SymbolInformation entries for every declaration.
fn walk_spec(
    spec: &StatementSpec,
    namespace: &mut NamespaceBuilder,
    file_data: &mut FileData,
    local_counter: &mut u64,
    span_map: &mut SpanSymbolMap,
) {
    // --- Templates ---
    for template_decl in &spec.templates {
        emit_template(template_decl, namespace, file_data,
                      local_counter, span_map);
    }

    // --- Composite objects (bank, register, group, …) ---
    for obj_decl in &spec.objects {
        emit_composite_object(obj_decl, namespace, file_data,
                              local_counter, span_map);
    }

    // --- Methods ---
    for method_decl in &spec.methods {
        emit_method(method_decl, namespace, file_data,
                    local_counter, span_map);
    }

    // --- Parameters ---
    for param_decl in &spec.params {
        let doc = if param_decl.obj.is_default {
            "parameter default"
        } else {
            "parameter"
        };
        emit_term_symbol(
            &param_decl.obj.object,
            ScipSymbolKind::Constant,
            doc,
            namespace, file_data, span_map,
        );
    }

    for external in &spec.externs {
        emit_term_symbol(&external.var.object, ScipSymbolKind::Variable,
                         "extern", namespace, file_data, span_map);
    }

    // --- Session variables ---
    for sess_decl in &spec.sessions {
        for var_decl in &sess_decl.obj.vars {
            emit_term_symbol(
                &var_decl.object,
                ScipSymbolKind::Variable,
                "session",
                namespace, file_data, span_map,
            );
        }
    }

    // --- Saved variables ---
    for saved_decl in &spec.saveds {
        for var_decl in &saved_decl.obj.vars {
            emit_term_symbol(
                &var_decl.object,
                ScipSymbolKind::Variable,
                "saved",
                namespace, file_data, span_map,
            );
        }
    }

    // --- Hooks ---
    for hook_decl in &spec.hooks {
        let doc = if hook_decl.obj.shared { "shared hook" } else { "hook" };
        emit_term_symbol(
            &hook_decl.obj.object,
            ScipSymbolKind::Event,
            doc,
            namespace, file_data, span_map,
        );
    }

    // --- Constants ---
    for const_decl in &spec.constants {
        emit_term_symbol(
            &const_decl.obj.object,
            ScipSymbolKind::Constant,
            "constant",
            namespace, file_data, span_map,
        );
    }

    // --- In-each blocks ---
    //
    // An `in each (foo, bar) { ... }` block applies its contents as
    // template additions, not as a true child namespace.  We still
    // need to give nested declarations *some* unique scope to avoid
    // collisions with siblings of the in-each.  We synthesize a
    // namespace segment from the target template list, formatted
    // with characters that are not valid in DML identifiers (`<`,
    // `>`, `:`, `,`, ` `).  `sanitize_name` will backtick-escape
    // the whole segment, guaranteeing it cannot collide with a
    // real DML object name.
    //
    // A per-spec counter is folded into the segment so that two
    // in-each blocks with the *same* target template list in the
    // same enclosing scope still produce distinct namespace
    // segments — otherwise equally-named members would collide in
    // `file_data.symbols` and silently overwrite one another.
    for ineach_decl in &spec.ineachs {
        *local_counter += 1;
        let ineach_idx = *local_counter;
        let targets = ineach_decl.obj.spec.iter()
            .map(|t| t.val.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        let scope_name = format!("<in each #{ineach_idx}: {targets}>");
        namespace.push(&scope_name, DescriptorSuffix::Term);
        walk_spec(
            &ineach_decl.spec,
            namespace,
            file_data,
            local_counter,
            span_map,
        );
        namespace.pop();
    }
}

// ---------------------------------------------------------------------------
// Per-declaration emitters
// ---------------------------------------------------------------------------

/// Emit SCIP data for a template declaration and recurse into its body.
fn emit_template(
    template_decl: &ObjectDecl<crate::analysis::structure::objects::Template>,
    namespace: &mut NamespaceBuilder,
    file_data: &mut FileData,
    local_counter: &mut u64,
    span_map: &mut SpanSymbolMap,
) {
    let tmpl = &template_decl.obj;
    let name = &tmpl.object.name.val;
    let name_span = &tmpl.object.name.span;
    let full_span = &tmpl.object.span;

    namespace.push(name, DescriptorSuffix::Type);
    let sym: String = namespace.current().to_string();

    span_map.insert(*name_span, sym.clone());

    // Definition occurrence
    let mut occ = Occurrence::new();
    occ.range = span_to_scip_range(name_span);
    occ.symbol = sym.clone();
    occ.symbol_roles = SymbolRole::Definition.value();
    occ.enclosing_range = span_to_scip_range(full_span);
    file_data.add_occurrence(occ);

    // SymbolInformation
    let mut sym_info = SymbolInformation::new();
    sym_info.symbol = sym;
    sym_info.kind = ScipSymbolKind::Class.into();
    sym_info.display_name = name.clone();
    sym_info.documentation = vec!["template".to_string()];
    file_data.add_symbol_info(sym_info);

    // Recurse into the template's flattened spec
    walk_spec(
        &template_decl.spec,
        namespace,
        file_data,
        local_counter,
        span_map,
    );

    namespace.pop();
}

/// Emit SCIP data for a composite object declaration and recurse.
fn emit_composite_object(
    obj_decl: &ObjectDecl<crate::analysis::structure::objects::CompositeObject>,
    namespace: &mut NamespaceBuilder,
    file_data: &mut FileData,
    local_counter: &mut u64,
    span_map: &mut SpanSymbolMap,
) {
    let comp = &obj_decl.obj;
    let name = &comp.object.name.val;
    let name_span = &comp.object.name.span;
    let full_span = &comp.object.span;
    let scip_kind = dml_kind_to_scip_kind(
        &DMLSymbolKind::CompObject(comp.kind.kind));

    namespace.push(name, DescriptorSuffix::Term);
    let sym: String = namespace.current().to_string();

    span_map.insert(*name_span, sym.clone());

    let mut occ = Occurrence::new();
    occ.range = span_to_scip_range(name_span);
    occ.symbol = sym.clone();
    occ.symbol_roles = SymbolRole::Definition.value();
    occ.enclosing_range = span_to_scip_range(full_span);
    file_data.add_occurrence(occ);

    let mut sym_info = SymbolInformation::new();
    sym_info.symbol = sym;
    sym_info.kind = scip_kind.into();
    sym_info.display_name = name.clone();
    sym_info.documentation = vec![comp.kind.kind.kind_name().to_string()];
    file_data.add_symbol_info(sym_info);

    // Recurse into nested declarations
    walk_spec(
        &obj_decl.spec,
        namespace,
        file_data,
        local_counter,
        span_map,
    );

    namespace.pop();
}

/// Emit SCIP data for a method declaration, including its arguments.
fn emit_method(
    method_decl: &ObjectDecl<crate::analysis::structure::objects::Method>,
    namespace: &mut NamespaceBuilder,
    file_data: &mut FileData,
    local_counter: &mut u64,
    span_map: &mut SpanSymbolMap,
) {
    let meth = &method_decl.obj;
    let name = &meth.object.name.val;
    let name_span = &meth.object.name.span;
    let full_span = &meth.object.span;

    namespace.push(name, DescriptorSuffix::Method);
    let sym: String = namespace.current().to_string();

    span_map.insert(*name_span, sym.clone());

    // Definition occurrence
    let mut occ = Occurrence::new();
    occ.range = span_to_scip_range(name_span);
    occ.symbol = sym.clone();
    occ.symbol_roles = SymbolRole::Definition.value();
    occ.enclosing_range = span_to_scip_range(full_span);
    file_data.add_occurrence(occ);

    // Documentation: modifier keywords
    let mut doc_parts: Vec<&str> = Vec::new();
    if meth.independent {
        doc_parts.push("independent");
    }
    match meth.modifier {
        MethodModifier::Shared => doc_parts.push("shared"),
        MethodModifier::Inline => doc_parts.push("inline"),
        MethodModifier::None => {}
    }
    doc_parts.push("method");
    if meth.default {
        doc_parts.push("default");
    }
    if meth.throws {
        doc_parts.push("throws");
    }

    let mut sym_info = SymbolInformation::new();
    sym_info.symbol = sym;
    sym_info.kind = ScipSymbolKind::Method.into();
    sym_info.display_name = name.clone();
    sym_info.documentation = vec![doc_parts.join(" ")];
    file_data.add_symbol_info(sym_info);

    // Method arguments as document-local symbols
    for arg in &meth.arguments {
        let arg_name_str = match arg {
            MethodArgument::Typed(n, _) | MethodArgument::Inline(n) => n,
        };

        *local_counter += 1;
        let arg_sym = make_local_symbol(&arg_name_str.val, *local_counter);
        span_map.insert(arg_name_str.span, arg_sym.clone());

        let mut arg_occ = Occurrence::new();
        arg_occ.range = span_to_scip_range(&arg_name_str.span);
        arg_occ.symbol = arg_sym.clone();
        arg_occ.symbol_roles = SymbolRole::Definition.value();
        arg_occ.enclosing_range = span_to_scip_range(full_span);
        file_data.add_occurrence(arg_occ);

        let mut arg_info = SymbolInformation::new();
        arg_info.symbol = arg_sym;
        arg_info.kind = ScipSymbolKind::Parameter.into();
        arg_info.display_name = arg_name_str.val.clone();
        file_data.add_symbol_info(arg_info);
    }

    namespace.pop();
}

// ---------------------------------------------------------------------------
// Per-file processing
// ---------------------------------------------------------------------------

/// Process a single `IsolatedAnalysis` into SCIP file data.
///
/// Returns a `FileData` containing all occurrences and symbol-info
/// entries for the file, plus the source path.
fn process_file(
    analysis: &IsolatedAnalysis,
    project_root: &Path,
    canon_map: &HashMap<&Path, PathBuf>,
    import_data: Option<&FileImportData>,
    span_map: &mut SpanSymbolMap,
) -> (PathBuf, FileData) {
    let file_path: PathBuf = analysis.path.clone().into();
    let mut file_data = FileData::default();
    let mut local_counter: u64 = 0;
    let mut namespace = NamespaceBuilder::new(&file_path, project_root);

    // File-level symbol (definition at line 0)
    let file_sym = make_file_symbol(&file_path, project_root);
    {
        let mut def_occ = Occurrence::new();
        def_occ.range = vec![0, 0, 0]; // line 0, char 0, end char 0
        def_occ.symbol = file_sym.clone();
        def_occ.symbol_roles = SymbolRole::Definition.value();
        file_data.add_occurrence(def_occ);

        let mut sym_info = SymbolInformation::new();
        sym_info.symbol = file_sym.clone();
        sym_info.kind = ScipSymbolKind::File.into();
        sym_info.display_name = file_path
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_default();

        // Import occurrences and relationships: for each import statement,
        // emit an Import-role occurrence referencing the imported file's
        // symbol, and also record an is_reference Relationship on this
        // file's SymbolInformation for explicit dependency tracking.
        let canon = &analysis.path;
        if let Some(imports) = import_data.and_then(|id| id.get(canon)) {
            for (import_span, resolved_path) in imports {
                let target_pathbuf: PathBuf = resolved_path.clone().into();
                let target_root = closest_root(&target_pathbuf, canon_map)
                    .unwrap_or(project_root);
                let target_sym = make_file_symbol(&target_pathbuf, target_root);

                let mut imp_occ = Occurrence::new();
                imp_occ.range = span_to_scip_range(import_span);
                imp_occ.symbol = target_sym.clone();
                imp_occ.symbol_roles = SymbolRole::Import.value();
                file_data.add_occurrence(imp_occ);

                let mut rel = Relationship::new();
                rel.symbol = target_sym;
                rel.is_reference = true;
                sym_info.relationships.push(rel);
            }
        }

        file_data.add_symbol_info(sym_info);
    }

    let tl = &analysis.toplevel;

    // Top-level typedefs (not in StatementSpec)
    for typedef in &tl.typedefs {
        // Typedefs are type-like; use a type descriptor.
        let typedef_name = &typedef.object.name.val;
        namespace.push(typedef_name, DescriptorSuffix::Type);
        let sym: String = namespace.current().to_string();

        let mut occ = Occurrence::new();
        occ.range = span_to_scip_range(&typedef.object.name.span);
        occ.symbol = sym.clone();
        occ.symbol_roles = SymbolRole::Definition.value();
        occ.enclosing_range = span_to_scip_range(&typedef.object.span);
        file_data.add_occurrence(occ);

        span_map.insert(typedef.object.name.span, sym.clone());
        for member in direct_members(&typedef.typed).into_iter().flatten() {
            if let Some(name) = &member.name {
                emit_term_symbol(&DMLObjectCommon { name: name.clone(), span: member.span },
                                 ScipSymbolKind::Field, "field", &mut namespace, &mut file_data, span_map);
            }
        }

        let mut sym_info = SymbolInformation::new();
        sym_info.symbol = sym;
        sym_info.kind = ScipSymbolKind::TypeAlias.into();
        sym_info.display_name = typedef_name.clone();
        sym_info.documentation = vec![if typedef.is_extern {
            "extern typedef".to_string()
        } else {
            "typedef".to_string()
        }];
        file_data.add_symbol_info(sym_info);

        namespace.pop();
    }

    // Top-level loggroups (not in StatementSpec)
    for loggroup in &tl.loggroups {
        emit_term_symbol(
            &DMLObjectCommon {
                name: loggroup.obj.name.clone(),
                span: loggroup.obj.span,
            },
            ScipSymbolKind::Constant,
            "loggroup",
            &mut namespace,
            &mut file_data,
            span_map,
        );
    }

    // Walk the main StatementSpec (templates, objects, methods, …)
    walk_spec(
        &tl.spec,
        &mut namespace,
        &mut file_data,
        &mut local_counter,
        span_map,
    );

    (file_path, file_data)
}

// ---------------------------------------------------------------------------
// Type member declarations
// ---------------------------------------------------------------------------

fn emit_anonymous_types(device: &DeviceAnalysis, files: &mut HashMap<PathBuf, FileData>,
                        span_map: &mut SpanSymbolMap, roots: &HashMap<&Path, PathBuf>, default: &Path) {
    for (span, members) in &device.symbol_info.anonymous_type_members {
        if span_map.contains_key(span) { continue; }
        let path = span.path();
        let Some(file) = files.get_mut(&path) else { continue };
        let mut namespace = NamespaceBuilder::new(&path, closest_root(&path, roots).unwrap_or(default));
        let range = &span.range;
        let name = format!("<anonymous {}:{}-{}:{}>", range.row_start.0, range.col_start.0,
                           range.row_end.0, range.col_end.0);
        namespace.push(&name, DescriptorSuffix::Type);
        let symbol = namespace.current().to_owned();
        span_map.insert(*span, symbol.clone());
        let mut occ = Occurrence::new();
        occ.range = span_to_scip_range(span);
        occ.symbol_roles = SymbolRole::Definition.value();
        occ.symbol = symbol.clone();
        file.add_occurrence(occ);
        let mut info = SymbolInformation::new();
        info.symbol = symbol;
        info.kind = ScipSymbolKind::Type.into();
        info.display_name = name;
        file.add_symbol_info(info);
        for member in members {
            emit_term_symbol(&DMLObjectCommon { name: member.clone(), span: member.span },
                             ScipSymbolKind::Field, "field", &mut namespace, file, span_map);
        }
    }
}

// ---------------------------------------------------------------------------
// AST reference collection
// ---------------------------------------------------------------------------

/// Recursively walk a `StatementSpec` tree and collect all `Reference`
/// objects from templates, composite objects, methods, and in-each blocks.
fn collect_refs_from_spec(spec: &StatementSpec, results: &mut Vec<Reference>) {
    for template_decl in &spec.templates {
        results.extend_from_slice(&template_decl.obj.references);
        collect_refs_from_spec(&template_decl.spec, results);
    }
    for obj_decl in &spec.objects {
        results.extend_from_slice(&obj_decl.obj.references);
        collect_refs_from_spec(&obj_decl.spec, results);
    }
    for method_decl in &spec.methods {
        results.extend_from_slice(&method_decl.obj.references);
    }
    for ineach_decl in &spec.ineachs {
        results.extend_from_slice(&ineach_decl.obj.references);
        collect_refs_from_spec(&ineach_decl.spec, results);
    }
}

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

/// Assign a file path to its closest matching project root.
///
/// Returns the canonical root path with the longest prefix match,
/// or `None` if the path doesn't fall under any root.
fn closest_root<'a>(
    path: &Path,
    canon_map: &'a HashMap<&Path, PathBuf>,
) -> Option<&'a Path> {
    let mut best: Option<(&'a Path, usize)> = None;
    for canon_root in canon_map.values() {
        if path.starts_with(canon_root) {
            let depth = canon_root.components().count();
            if best.is_none_or(|(_, d)| depth > d) {
                best = Some((canon_root.as_path(), depth));
            }
        }
    }
    best.map(|(r, _)| r)
}

/// Build one or more SCIP indices from per-file analyses, partitioned
/// by project root.
///
/// Each file is assigned to its closest matching root (longest prefix
/// match).  A separate `Index` is produced for every root.  Files that
/// don't fall under any root ("orphan" files) do not get a Document;
/// instead, their `SymbolInformation` may appear in `external_symbols`
/// of any index that references them but does not define them locally.
/// Files under *other* roots are not included as external symbols
/// because they get their own dedicated index, per the SCIP spec.
///
/// Symbol strings are consistent across all indices: they use the
/// file's *own* root to build the path-based prefix.  This means a
/// consumer can merge the indices and the symbol identifiers will
/// agree.
///
/// # Arguments
/// * `analyses` – map from canonical path to per-file analysis
/// * `project_roots` – one or more workspace roots; each produces
///   its own `Index`
/// * `import_data` – optional pre-resolved import data
/// * `devices` – device analyses for relationship extraction
///
/// # Returns
/// A vec of `(root_path, Index)` pairs, one per project root that
/// had at least one file assigned to it.
pub fn build_scip_indices(
    analyses: &HashMap<CanonPath, &IsolatedAnalysis>,
    project_roots: &[PathBuf],
    import_data: Option<&FileImportData>,
    devices: &[&DeviceAnalysis],
) -> Vec<(PathBuf, Index)> {
    assert!(!project_roots.is_empty(), "need at least one project root");

    debug!(
        "Building namespace-based SCIP index for {} file(s) with {} root(s)",
        analyses.len(),
        project_roots.len()
    );

    // Pre-canonicalize all roots once to avoid repeated filesystem
    // calls during matching.  The original `project_roots` are kept
    // for metadata/output so user-facing paths remain unchanged.
    let canon_map: HashMap<&Path, PathBuf> = project_roots
        .iter()
        .map(|r| (r.as_path(), r.canonicalize().unwrap_or_else(|_| r.clone())))
        .collect();
    let default_canon = &canon_map[project_roots[0].as_path()];

    // --- Pass 1: walk all files, emit symbols, build span→symbol map ---
    let mut span_map = SpanSymbolMap::new();
    let mut file_results: HashMap<PathBuf, FileData> = HashMap::new();

    for analysis in analyses.values() {
        let file_path: PathBuf = analysis.path.clone().into();
        let root = closest_root(&file_path, &canon_map)
            .unwrap_or(default_canon);
        let (path, data) = process_file(
            analysis, root, &canon_map, import_data, &mut span_map);
        file_results.insert(path, data);
    }

    // --- Pass 2: extract relationships from DeviceAnalysis using span_map ---
    for device in devices {
        emit_anonymous_types(device, &mut file_results, &mut span_map, &canon_map, default_canon);
    }
    let sym_rels = extract_relationships(devices, &span_map);

    // --- Pass 2b: emit reference occurrences from AST references ---
    let mut ref_span_to_scip: HashMap<ZeroSpan, Vec<String>> = HashMap::new();
    for device in devices {
        for sym_ref in device.symbol_info.all_symbols() {
            let sym = sym_ref.symbol.lock().unwrap();
            if let SymbolSource::MethodLocal(_, name) = &sym.source {
                if let std::collections::hash_map::Entry::Vacant(slot) = span_map.entry(sym.loc) {
                    let Some(file) = file_results.get_mut(&sym.loc.path()) else { continue };
                    let range = sym.loc.range;
                    let symbol = slot.insert(format!("local var_{}_{}_v", range.row_start.0, range.col_start.0));
                    let mut occ = Occurrence::new();
                    occ.symbol = symbol.clone();
                    occ.range = span_to_scip_range(&sym.loc);
                    occ.symbol_roles = SymbolRole::Definition.value();
                    file.add_occurrence(occ);
                    let mut info = SymbolInformation::new();
                    info.symbol = symbol.clone();
                    info.kind = ScipSymbolKind::Variable.into();
                    info.display_name = name.val.clone();
                    file.add_symbol_info(info);
                }
            }
            let Some(scip_sym) = span_map.get(&sym.loc) else {
                continue;
            };
            let typed = match sym.typed {
                Some(TypeUse::Declared(id)) => device.types.declaration(id).map(|decl| decl.name.span),
                Some(TypeUse::Anonymous(span)) => Some(span),
                None => None,
            };
            for target in sym.type_definitions.iter().copied().chain(typed)
                .filter_map(|span| span_map.get(&span)).filter(|target| *target != scip_sym) {
                let Some(info) = file_results.get_mut(&sym.loc.path())
                    .and_then(|file| file.symbols.get_mut(scip_sym)) else { continue };
                if !info.relationships.iter().any(|rel| rel.symbol == *target && rel.is_type_definition) {
                    let mut rel = Relationship::new();
                    rel.symbol = target.clone();
                    rel.is_type_definition = true;
                    info.relationships.push(rel);
                }
            }
            if matches!(sym.kind, DMLSymbolKind::Typedef | DMLSymbolKind::Field |
                        DMLSymbolKind::MethodArg | DMLSymbolKind::Local) {
                for span in &sym.references {
                    if let Some(file) = file_results.get_mut(&span.path()) {
                        let mut occ = Occurrence::new();
                        occ.range = span_to_scip_range(span);
                        occ.symbol = scip_sym.clone();
                        file.add_occurrence(occ);
                    }
                }
                continue;
            }
            let scip_sym = scip_sym.clone();
            for ref_span in sym.references.iter()
                .chain(sym.implementations.iter())
            {
                ref_span_to_scip.entry(*ref_span)
                    .or_default()
                    .push(scip_sym.clone());
            }
        }
    }
    for syms in ref_span_to_scip.values_mut() {
        syms.sort();
        syms.dedup();
    }
    for analysis in analyses.values() {
        let file_path: PathBuf = analysis.path.clone().into();
        let mut refs = Vec::new();
        refs.extend_from_slice(&analysis.toplevel.references);
        collect_refs_from_spec(&analysis.toplevel.spec, &mut refs);
        if let Some(file_data) = file_results.get_mut(&file_path) {
            for ast_ref in &refs {
                let ref_span = *ast_ref.loc_span();
                if let Some(scip_syms) = ref_span_to_scip.get(&ref_span) {
                    for scip_sym in scip_syms {
                        let mut occ = Occurrence::new();
                        occ.range = span_to_scip_range(&ref_span);
                        occ.symbol = scip_sym.clone();
                        file_data.add_occurrence(occ);
                    }
                }
            }
        }
    }

    // --- Pass 3: inject relationships into SymbolInformation, partition by root ---

    // Apply relationships first (before partitioning).
    // Use extend rather than replace so that pre-existing
    // relationships (e.g. import relationships from process_file)
    // are preserved.
    for data in file_results.values_mut() {
        for sym_info in data.symbols.values_mut() {
            if let Some(rels) = sym_rels.get(&sym_info.symbol) {
                sym_info.relationships.extend(rels.iter().cloned());
            }
            sym_info.relationships.sort_by(|left, right| left.symbol.cmp(&right.symbol));
        }
    }

    // Partition files into buckets by closest canonical root.
    // None-bucket = files not under any root ("orphan" files);
    // they never get a Document but their SymbolInformation may
    // appear in external_symbols if referenced.
    let mut root_buckets: HashMap<Option<&Path>, Vec<(PathBuf, FileData)>> =
        HashMap::new();
    for (path, data) in file_results.drain() {
        let bucket = closest_root(&path, &canon_map);
        root_buckets.entry(bucket).or_default().push((path, data));
    }

    // For each root, build an Index.
    let mut results: Vec<(PathBuf, Index)> = Vec::new();

    for root in project_roots {
        let canon_root = canon_map[root.as_path()].as_path();

        let mut tool_info = ToolInfo::new();
        tool_info.name = "dls".to_string();
        tool_info.version = crate::version().to_owned();

        let mut metadata = Metadata::new();
        metadata.tool_info = MessageField::some(tool_info);
        metadata.project_root = make_project_root_uri(root);
        metadata.text_document_encoding =
            scip::types::TextEncoding::UTF8.into();

        let mut documents = Vec::new();
        let mut external_symbols = Vec::new();

        // Files belonging to this root → Documents.
        // Move the bucket out so we don't have to clone each
        // FileData (which carries hashmaps full of String keys).
        if let Some(files) = root_buckets.remove(&Some(canon_root)) {
            for (path, data) in files {
                let (occs, syms) = data.into_vecs();
                let rel = path.strip_prefix(canon_root).unwrap_or(&path);
                let mut doc = Document::new();
                doc.relative_path = rel.to_string_lossy().to_string();
                doc.language = "dml".to_string();
                doc.position_encoding =
                    PositionEncoding::UTF16CodeUnitOffsetFromLineStart.into();
                doc.occurrences = occs;
                doc.symbols = syms;
                documents.push(doc);
            }
        }

        // Collect the set of symbol strings referenced from this
        // root's documents and the set already defined locally.
        let mut referenced: HashSet<String> = HashSet::new();
        let mut defined_locally: HashSet<String> = HashSet::new();
        for doc in &documents {
            for occ in &doc.occurrences {
                if !occ.symbol.is_empty() {
                    referenced.insert(occ.symbol.clone());
                }
            }
            for sym in &doc.symbols {
                defined_locally.insert(sym.symbol.clone());
                referenced.extend(sym.relationships.iter().map(|rel| rel.symbol.clone()));
            }
        }

        // Only emit external_symbols for symbols from files that
        // are NOT under any project root (orphan files). Files
        // under other roots get their own index, so per the SCIP
        // spec we leave those out ("the external package will get
        // indexed separately").
        // Additionally, only include symbols that are actually
        // referenced from this root's documents but not already
        // defined locally.
        if let Some(orphan_files) = root_buckets.get(&None) {
            for (_path, data) in orphan_files {
                let (_, syms) = data.clone().into_vecs();
                for sym in syms {
                    if referenced.contains(&sym.symbol)
                        && !defined_locally.contains(&sym.symbol)
                    {
                        external_symbols.push(sym);
                    }
                }
            }
        }

        documents.sort_by(|a, b| a.relative_path.cmp(&b.relative_path));
        external_symbols.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        external_symbols.dedup_by(|a, b| a.symbol == b.symbol);

        if documents.is_empty() && external_symbols.is_empty() {
            continue;
        }

        let mut index = Index::new();
        index.metadata = MessageField::some(metadata);
        index.documents = documents;
        index.external_symbols = external_symbols;

        debug!(
            "SCIP index for root {:?}: {} document(s), {} external symbol(s)",
            root,
            index.documents.len(),
            index.external_symbols.len()
        );
        results.push((root.clone(), index));
    }

    results
}

/// Build a single SCIP Index using one project root.
///
/// Convenience wrapper around `build_scip_indices` for the
/// single-root case.
pub fn build_scip_index(
    analyses: &HashMap<CanonPath, &IsolatedAnalysis>,
    project_root: &Path,
    import_data: Option<&FileImportData>,
    devices: &[&DeviceAnalysis],
) -> Index {
    let roots = vec![project_root.to_path_buf()];
    let mut indices = build_scip_indices(
        analyses, &roots, import_data, devices);
    indices.pop().map(|(_, idx)| idx).unwrap_or_else(|| {
        let mut index = Index::new();
        let mut tool_info = ToolInfo::new();
        tool_info.name = "dls".to_string();
        tool_info.version = crate::version().to_owned();
        let mut metadata = Metadata::new();
        metadata.tool_info = MessageField::some(tool_info);
        metadata.project_root = make_project_root_uri(project_root);
        index.metadata = MessageField::some(metadata);
        index
    })
}

/// Build just the span→SCIP-symbol map without producing the full index.
///
/// This is useful for other backends (e.g. object hierarchy) that need
/// to look up SCIP symbol paths for declarations.
pub fn build_span_symbol_map(
    analyses: &HashMap<CanonPath, &IsolatedAnalysis>,
    project_root: &Path,
) -> SpanSymbolMap {
    let canon_root = project_root.canonicalize()
        .unwrap_or_else(|_| project_root.to_path_buf());
    let canon_map: HashMap<&Path, PathBuf> =
        HashMap::from([(project_root, canon_root)]);
    let mut span_map = SpanSymbolMap::new();
    for analysis in analyses.values() {
        process_file(analysis, &canon_map[project_root],
                     &canon_map, None, &mut span_map);
    }
    span_map
}

/// Write a SCIP index to a file.
pub fn write_scip_to_file(index: Index, output_path: &Path)
                          -> Result<(), String> {
    debug!("Writing SCIP index to {:?}", output_path);
    scip::write_message_to_file(output_path, index)
        .map_err(|e| format!("Failed to write SCIP index: {}", e))
}
