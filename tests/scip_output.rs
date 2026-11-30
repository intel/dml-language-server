//  © 2026 Intel Corporation
//  SPDX-License-Identifier: Apache-2.0 and MIT

use std::{fs, path::Path, process::Command, sync::OnceLock};

use protobuf::{Enum, Message};
use scip::types::{symbol_information::Kind, Document, Index, PositionEncoding, SymbolInformation, SymbolRole};

fn export() -> Index {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/scip");
    let output = std::env::temp_dir().join(format!("dls-scip-test-{}", std::process::id()));
    fs::create_dir(&output).unwrap();
    let run = Command::new(env!("CARGO_BIN_EXE_dfa"))
        .args(["-l", "false", env!("CARGO_BIN_EXE_dls"), "-w"])
        .arg(&root).arg("--scip-output").arg(&output).arg(root.join("controller.dml"))
        .output().unwrap();
    let bytes = fs::read(output.join("scip.scip"));
    fs::remove_dir_all(&output).unwrap();
    let stdout = String::from_utf8_lossy(&run.stdout);
    assert!(run.status.success() && !stdout.lines().any(|line| line.contains(".dml line ")), "{}\n{}", stdout,
            String::from_utf8_lossy(&run.stderr));
    Index::parse_from_bytes(&bytes.unwrap()).unwrap()
}

fn index() -> &'static Index {
    static INDEX: OnceLock<Index> = OnceLock::new();
    INDEX.get_or_init(export)
}

fn document(path: &str) -> &'static Document {
    index().documents.iter().find(|doc| doc.relative_path == path).unwrap_or_else(|| panic!("missing document {}", path))
}

fn qualified(doc: &Document, descriptor: &str) -> String {
    format!("dml simics . . `{}`.{descriptor}", doc.relative_path)
}

fn symbol<'a>(doc: &'a Document, descriptor: &str) -> &'a SymbolInformation {
    let name = qualified(doc, descriptor);
    doc.symbols.iter().find(|sym| sym.symbol == name).unwrap_or_else(|| panic!("missing {}", name))
}

#[test]
fn declarations() {
    assert_eq!(index().documents.iter().map(|doc| doc.relative_path.as_str()).collect::<Vec<_>>(),
               ["channels.dml", "controller.dml", "dml-builtins.dml", "simics/device-api.dml"]);
    for (doc, expected) in [(document("controller.dml"), &[
        ("regs.", Kind::Object, "bank"), ("regs.channel.", Kind::Object, "group"),
        ("regs.channel.status.", Kind::Object, "register"), ("regs.channel.status.ready.", Kind::Object, "field"),
        ("regs.channel.status.update().", Kind::Method, "method"), ("peer.", Kind::Object, "connect"),
        ("peer.telemetry.", Kind::Interface, "interface"), ("monitor.", Kind::Object, "port"),
        ("monitor.telemetry.", Kind::Object, "implement"), ("enabled.", Kind::Object, "attribute"),
        ("tick.", Kind::Object, "event"), ("changed.", Kind::Event, "hook"),
    ][..]), (document("channels.dml"), &[
        ("activity.", Kind::Constant, "loggroup"), ("telemetry_interface_t#", Kind::TypeAlias, "extern typedef"),
        ("counter_t#", Kind::TypeAlias, "typedef"), ("observed.", Kind::Variable, "extern"),
        ("limit.", Kind::Constant, "constant"), ("counter#", Kind::Class, "template"),
        ("counter#total.", Kind::Variable, "saved"), ("counter#previous.", Kind::Variable, "session"),
        ("counter#update().", Kind::Method, "method default"), ("counted#threshold.", Kind::Constant, "parameter default"),
    ][..])] {
        assert_eq!(doc.language, "dml");
        assert_eq!(doc.position_encoding.enum_value(), Ok(PositionEncoding::UTF16CodeUnitOffsetFromLineStart));
        for &(name, kind, description) in expected {
            let info = symbol(doc, name);
            assert_eq!(info.kind.enum_value(), Ok(kind), "{name}");
            assert_eq!(info.documentation, [description], "{name}");
        }
    }
}

#[test]
fn occurrences() {
    let controller = document("controller.dml");
    let channels = document("channels.dml");
    let argument = controller.symbols.iter().find(|sym| sym.display_name == "amount" && sym.kind.enum_value() == Ok(Kind::Parameter)).unwrap();
    assert!(argument.symbol.starts_with("local "));
    let in_each = controller.symbols.iter().find(|sym| sym.display_name == "threshold").unwrap();
    assert!(in_each.symbol.contains(": counted>`.threshold."));
    for (name, role, range) in [
        (qualified(controller, "regs.channel.status.ready."), SymbolRole::Definition.value(), [10, 18, 10, 23]),
        (argument.symbol.clone(), SymbolRole::Definition.value(), [11, 33, 11, 39]),
        (qualified(channels, "counter#total."), 0, [12, 16, 12, 21]),
        (qualified(channels, "telemetry_interface_t#"), 0, [18, 14, 18, 23]),
        (qualified(channels, ""), SymbolRole::Import.value(), [5, 0, 5, 22]),
    ] {
        assert!(controller.occurrences.iter().any(|occ| occ.symbol == name && occ.symbol_roles == role && occ.range == range),
                "missing {name} with role {role} at {range:?}; candidates: {:?}", controller.occurrences.iter().filter(|occ| occ.symbol == name).collect::<Vec<_>>());
    }
    let method = qualified(controller, "regs.channel.status.update().");
    let definition = controller.occurrences.iter().find(|occ| occ.symbol == method && occ.symbol_roles == SymbolRole::Definition.value()).unwrap();
    assert_eq!(definition.enclosing_range, [11, 12, 13, 13]);
}

#[test]
fn type_navigation() {
    let channels = document("channels.dml");
    let controller = document("controller.dml");
    let source = include_str!("fixtures/scip/controller.dml");
    let types = include_str!("fixtures/scip/channels.dml");
    for (doc, text, line, token, last, target, definition) in [
        (channels, types, "typedef struct { counter_t", "counter_t", false, "counter_t#", false),
        (channels, types, "typedef struct { counter_t", "value", false, "sample_t#value.", true),
        (controller, source, "session sample_t", "sample_t", false, "sample_t#", false),
        (controller, source, "    sample.value", "value", false, "sample_t#value.", false),
        (controller, source, "    sample.value", "value", true, "telemetry_interface_t#value.", false),
    ] {
        let (row, line) = text.lines().enumerate().find(|(_, text)| text.starts_with(line)).unwrap();
        let col = if last { line.rfind(token) } else { line.find(token) }.unwrap();
        let range = [row as i32, col as i32, row as i32, (col + token.len()) as i32];
        let matches: Vec<_> = doc.occurrences.iter().filter(|occ| occ.range == range)
            .map(|occ| (&occ.symbol, occ.symbol_roles & SymbolRole::Definition.value() != 0)).collect();
        assert_eq!(matches, [(&qualified(channels, target), definition)], "{line} at {col}");
    }
    assert_eq!(symbol(channels, "sample_t#value.").kind.enum_value(), Ok(Kind::Field));
    let (row, line) = source.lines().enumerate().find(|(_, line)| line.starts_with("session struct")).unwrap();
    let anonymous = symbol(controller, "snapshot.").relationships.iter()
        .find(|edge| edge.is_type_definition).expect("anonymous type of snapshot");
    let start = line.find("struct").unwrap() as i32;
    let end = line.rfind(';').unwrap() as i32;
    assert!(controller.occurrences.iter().any(|occ| occ.symbol == anonymous.symbol &&
        occ.symbol_roles == SymbolRole::Definition.value() && occ.range == [row as i32, start, row as i32, end]));
    let field = format!("{}value.", anonymous.symbol);
    assert!(controller.occurrences.iter().any(|occ| occ.symbol == field && occ.symbol_roles == 0 &&
        occ.range == [row as i32 + 3, 13, row as i32 + 3, 18]));
    for (name, site) in [("input", "copy = input"), ("copy", "= copy.value")] {
        let local = controller.symbols.iter().find(|info| info.display_name == name).unwrap();
        assert!(local.symbol.starts_with("local "));
        assert!(local.relationships.iter().any(|edge| edge.is_type_definition &&
            edge.symbol == qualified(channels, "sample_t#")));
        let (row, line) = source.lines().enumerate().find(|(_, line)| line.contains(site)).unwrap();
        let col = line.rfind(name).unwrap();
        assert!(controller.occurrences.iter().any(|occ| occ.symbol == local.symbol && occ.symbol_roles == 0 &&
            occ.range == [row as i32, col as i32, row as i32, (col + name.len()) as i32]), "{}", name);
    }
    for (owner, name, target) in [(controller, "sample.", "sample_t#"),
                                  (channels, "sample_t#value.", "counter_t#")] {
        let edges: Vec<_> = symbol(owner, name).relationships.iter().filter(|rel| rel.is_type_definition)
            .map(|rel| rel.symbol.as_str()).collect();
        assert_eq!(edges, [qualified(channels, target)], "{name}");
    }
}

#[test]
fn relationships() {
    let controller = document("controller.dml");
    let channels = document("channels.dml");
    for (owner, source, target, flags) in [
        (controller, "", "", (true, false, false)),
        (controller, "regs.channel.status.", "counted#", (false, true, false)),
        (channels, "counted#", "counter#", (false, true, false)),
        (controller, "regs.channel.status.update().", "counter#update().", (false, true, false)),
        (controller, "peer.telemetry.", "telemetry_interface_t#", (false, false, true)),
        (controller, "monitor.telemetry.", "telemetry_interface_t#", (false, false, true)),
    ] {
        let target = qualified(channels, target);
        let edges = &symbol(owner, source).relationships;
        assert_eq!(edges.iter().filter(|rel| rel.symbol == target && (rel.is_reference, rel.is_implementation, rel.is_type_definition) == flags).count(),
                   1, "{}:{source} -> {target}: {edges:?}", owner.relative_path);
    }
}
