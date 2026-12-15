//  © 2024 Intel Corporation
//  SPDX-License-Identifier: Apache-2.0 and MIT

#![cfg(any(unix, windows))]

use std::{fs, io::{BufReader, Write},
          process::{Child, Command, Stdio}, thread, time::Duration};

use crossbeam::channel::{unbounded, Receiver};
use dls::{cmd, config::Config, lsp_data::parse_uri, server::io::read_message};
use serde_json::{json, Value};

struct Session {
    workspace: tempfile::TempDir,
    root_uri: String,
    messages: Receiver<String>,
    server: Child,
    diagnostics: std::collections::BTreeMap<String, Value>,
}

impl Session {
    fn new(analyse_on_save: bool) -> Self {
    let workspace = tempfile::tempdir().unwrap();
    let real = workspace.path().join("real");
    fs::create_dir(&real).unwrap();
    #[cfg(unix)]
    std::os::unix::fs::symlink(&real, workspace.path().join("alias")).unwrap();
    #[cfg(windows)]
    {
        let output = Command::new("cmd.exe").args(["/d", "/c", "mklink", "/J", "alias", "real"])
            .current_dir(workspace.path()).output().expect("run mklink /J");
        assert!(output.status.success(), "could not create directory junction: {:?}", output);
    }
    let workspace_path = real.to_str().unwrap();
    let workspace_uri = parse_uri(workspace.path().to_str().unwrap()).unwrap();

    let mut server = Command::new(env!("CARGO_BIN_EXE_dls"))
        .current_dir(&real).stdin(Stdio::piped()).stdout(Stdio::piped())
        .stderr(fs::File::create(workspace.path().join("dls.stderr")).unwrap())
        .spawn().expect("start DLS");
    let mut stdout = BufReader::new(server.stdout.take().unwrap());
    let (output, messages) = unbounded();
    thread::spawn(move || while let Ok(message) = read_message(&mut stdout) {
        if output.send(message).is_err() { break; }
    });
    let init = cmd::initialize(workspace_path.to_owned());
    let mut session = Self { workspace, root_uri: workspace_uri.as_str().into(),
        messages, server, diagnostics: Default::default() };
    session.send(init.to_string());
    session.receive_until(|message| message.get("result").is_some());
    session.notify("initialized", json!({}));
    session.send(cmd::update_config(Config {
        analyse_on_save, linting_enabled: false, ..Config::default()
    }).to_string());
    session
    }

    fn receive_until(&mut self, predicate: impl Fn(&Value) -> bool) -> Value {
        let deadline = std::time::Instant::now() + Duration::from_secs(10);
        loop {
            let raw = self.messages.recv_deadline(deadline).expect("timed out waiting for DLS");
            let message: Value = serde_json::from_str(&raw).unwrap();
            if message["method"] == "textDocument/publishDiagnostics" {
                let params = &message["params"];
                self.diagnostics.insert(params["uri"].as_str().unwrap().into(), params["diagnostics"].clone());
            }
            if predicate(&message) { return message; }
        }
    }

    fn send(&mut self, message: String) {
        let stdin = self.server.stdin.as_mut().unwrap();
        write!(stdin, "Content-Length: {}\r\n\r\n{}", message.len(), message).unwrap();
        stdin.flush().unwrap();
    }

    fn notify(&mut self, method: &str, params: Value) {
        self.send(json!({"jsonrpc":"2.0", "method":method, "params":params}).to_string());
    }

    fn uri(&self, directory: &str, file: &str) -> String {
        format!("{}/{}/{}", self.root_uri, directory, file)
    }

    fn write(&self, file: &str, text: &str) {
        fs::write(self.workspace.path().join("real").join(file), text).unwrap();
    }

    fn open(&mut self, uri: &str, text: &str, version: u32) {
        self.notify("textDocument/didOpen", json!({"textDocument":{
        "uri":uri, "languageId":"dml", "version":version, "text":text
    }}));
    }

    fn change(&mut self, uri: &str, version: u32, change: Value) {
        self.notify("textDocument/didChange", json!({"textDocument":{"uri":uri,"version":version},"contentChanges":[change]}));
    }

    fn wait_for_analysis(&mut self) {
        let begin = self.receive_until(|message| {
            message["method"] == "$/progress" && message["params"]["value"]["kind"] == "begin"
                && message["params"]["value"]["title"] == "Analysing"
        });
        self.receive_until(|message| {
            message["method"] == "$/progress" && message["params"]["value"]["kind"] == "end"
                && message["params"]["token"] == begin["params"]["token"]
        });
    }

    fn definition(&mut self, uri: &str, line: u32, character: u32) -> Value {

    self.send(json!({"jsonrpc":"2.0", "id":"definition", "method":"textDocument/definition",
        "params":{"textDocument":{"uri":uri}, "position":{"line":line,"character":character}}
    }).to_string());
    let response = self.receive_until(|message| message["id"] == "definition");
    let locations = response["result"].as_array().unwrap_or_else(|| panic!("expected definition locations at {}:{} in {}: {}", line, character, uri, response));
    assert_eq!(locations.len(), 1, "expected one definition at {}:{} in {}: {}", line, character, uri, response);
    locations[0].clone()
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        if thread::panicking() {
            let _ = self.server.kill();
        } else {
            self.send(cmd::shutdown().to_string());
            self.send(cmd::exit().to_string());
        }
        let status = self.server.wait();
        if let Ok(stderr) = fs::read(self.workspace.path().join("dls.stderr")) {
            if !stderr.is_empty() {
                eprintln!("DLS stderr:\n{}", String::from_utf8_lossy(&stderr));
            }
        }
        if !thread::panicking() {
            assert!(status.unwrap().success(), "DLS did not exit cleanly");
        }
    }
}

const HEADER: &str = "dml 1.4;\ndevice example;\n";
const PARAMS: &str = "dml 1.4;\ndevice example;\nparam foo = a;\nparam a = 4;\n";

fn check_definition(directory: &str, unsaved_edit: bool) {
    let mut session = Session::new(false);
    let uri = session.uri(directory, "device.dml");
    let disk_text = if unsaved_edit { HEADER } else { PARAMS };
    session.write("device.dml", disk_text);
    session.open(&uri, disk_text, 1);
    session.wait_for_analysis();
    if unsaved_edit {
        session.change(&uri, 2, json!({"text":PARAMS}));
        session.wait_for_analysis();
    }
    let location = session.definition(&uri, 2, 12);
    assert_eq!(location["range"], json!({"start":{"line":3,"character":6}, "end":{"line":3,"character":7}}));
    assert_eq!(location["uri"], uri, "definition must preserve the didOpen URI");
}

#[test]
fn workspace_symbol_preserves_exact_open_uri() {
    let mut session = Session::new(false);
    let uri = session.uri("alias", "%64evice.dml");
    session.write("device.dml", PARAMS);
    session.open(&uri, PARAMS, 1);
    session.wait_for_analysis();
    session.send(json!({"jsonrpc":"2.0", "id":"symbols", "method":"workspace/symbol",
                        "params":{"query":"foo"}}).to_string());
    let response = session.receive_until(|message| message["id"] == "symbols");
    let symbols = response["result"].as_array().unwrap();
    assert_eq!(symbols.len(), 1);
    assert_eq!(symbols[0]["location"]["uri"], uri);
}

#[test]
fn unsaved_definition_via_canonical_directory() {
    check_definition("real", true);
}

#[test]
fn duplicate_open_does_not_replace_text_or_version() {
    let mut session = Session::new(false);
    let uri = session.uri("real", "device.dml");
    session.write("device.dml", PARAMS);
    session.open(&uri, PARAMS, 1);
    session.wait_for_analysis();
    session.open(&uri, &PARAMS.replace("foo = a", "foo = b"), 100);
    assert_eq!(session.definition(&uri, 2, 12)["range"]["start"]["line"], 3);
    session.change(&uri, 2, json!({"text":PARAMS.replace("param a =", "\nparam a =")}));
    session.wait_for_analysis();
    assert_eq!(session.definition(&uri, 2, 12)["range"]["start"]["line"], 4);
}

#[test]
fn unsaved_definition_via_symlink_directory() {
    check_definition("alias", true);
}

#[test]
fn on_disk_definition_preserves_symlink_uri() {
    check_definition("alias", false);
}

const DEVICE: &str = "dml 1.4;\ndevice example;\nimport \"library.dml\";\nparam foo = a;\n";
const LIBRARY: &str = "dml 1.4;\nparam a = 4;\n";

fn imported_device(session: &mut Session) -> String {
    session.write("device.dml", DEVICE);
    session.write("library.dml", LIBRARY);
    let device = session.uri("real", "device.dml");
    session.open(&device, DEVICE, 1);
    session.wait_for_analysis();
    device
}

#[test]
fn cross_file_definition_tracks_open_target_uri() {
    let mut session = Session::new(false);
    let device = imported_device(&mut session);
    let canonical = session.uri("real", "library.dml");
    let alias = session.uri("alias", "library.dml");
    let unopened = session.definition(&device, 3, 12);
    session.open(&alias, LIBRARY, 1);
    let opened = session.definition(&device, 3, 12);
    session.notify("textDocument/didClose", json!({"textDocument":{"uri":alias}}));
    let closed = session.definition(&device, 3, 12);
    assert_eq!(unopened["range"], json!({"start":{"line":1,"character":6},"end":{"line":1,"character":7}}));
    assert_eq!(unopened["uri"], canonical);
    assert_eq!(closed, unopened);
    assert_eq!(opened["range"], unopened["range"]);
    assert_eq!(opened["uri"], alias);
}

fn open_replaces_cached_import(directory: &str) {
    let mut session = Session::new(false);
    let device = imported_device(&mut session);
    assert_eq!(session.definition(&device, 3, 12)["range"]["start"]["line"], 1);
    let library = session.uri(directory, "library.dml");
    session.open(&library, "dml 1.4;\n\nparam a = changed;\nparam changed = 8;\n", 1);
    session.wait_for_analysis();
    let location = session.definition(&library, 2, 10);
    assert_eq!(location["range"], json!({"start":{"line":3,"character":6},"end":{"line":3,"character":13}}));
    assert_eq!(location["uri"], library);
}

#[test]
fn canonical_did_open_replaces_cached_import() { open_replaces_cached_import("real"); }

#[test]
fn aliased_did_open_replaces_cached_import() { open_replaces_cached_import("alias"); }

fn ranged_edit_on_save(directory: &str) {
    let mut session = Session::new(true);
    let uri = session.uri(directory, "device.dml");
    let text = "dml 1.4;\ndevice example;\ngroup g {\n    param first = 1;\n    param other = 2;\n    param use_it = first;\n}\n";
    session.write("device.dml", text);
    session.open(&uri, text, 1);
    let save = |session: &mut Session| session.notify("textDocument/didSave", json!({"textDocument":{"uri":uri}}));
    save(&mut session);
    session.wait_for_analysis();
    session.change(&uri, 2, json!({"range":{"start":{"line":5,"character":19},"end":{"line":5,"character":24}},"text":"other"}));
    session.write("device.dml", &text.replace("= first;", "= other;"));
    save(&mut session);
    session.wait_for_analysis();
    let location = session.definition(&uri, 5, 20);
    assert_eq!(location["range"], json!({"start":{"line":4,"character":10},"end":{"line":4,"character":15}}));
    assert_eq!(location["uri"], uri);
}

#[test]
fn canonical_ranged_edit_on_save() { ranged_edit_on_save("real"); }

#[test]
fn aliased_ranged_edit_on_save() { ranged_edit_on_save("alias"); }

#[test]
fn both_open_aliases_and_surviving_document_version() {
    let mut session = Session::new(false);
    let real = session.uri("real", "device.dml");
    let alias = session.uri("alias", "device.dml");
    session.write("device.dml", PARAMS);
    session.open(&real, PARAMS, 40);
    session.wait_for_analysis();
    session.open(&alias, PARAMS, 1);
    session.change(&real, 41, json!({"text":PARAMS}));
    session.wait_for_analysis();
    let from_real = session.definition(&real, 2, 12);
    let from_alias = session.definition(&alias, 2, 12);
    session.notify("textDocument/didClose", json!({"textDocument":{"uri":real}}));
    session.change(&alias, 2, json!({"text":PARAMS.replace("param a =", "\nparam a =")}));
    session.wait_for_analysis();
    let survivor = session.definition(&alias, 2, 12);
    assert_eq!(survivor["range"]["start"]["line"], 4, "surviving URI must accept its own version 2");
    assert_eq!(survivor["uri"], alias);
    assert_eq!(from_alias["uri"], alias);
    assert_eq!(from_real["uri"], real);
}

fn duplicate_diagnostic(device_directory: &str, library_directories: &[&str]) {
    let mut session = Session::new(false);
    let device_file = "duplicate_template_device.dml";
    let library_file = "duplicate_template_import.dml";
    let device_text = include_str!("test_files/duplicate_template_device.dml");
    let library_text = include_str!("test_files/duplicate_template_import.dml");
    session.write(device_file, device_text);
    session.write(library_file, library_text);
    session.write("dml-builtins.dml", "dml 1.4;\ntemplate device {}\n");
    fs::create_dir(session.workspace.path().join("real/simics")).unwrap();
    session.write("simics/device-api.dml", "dml 1.4;\n");
    let device = session.uri(device_directory, device_file);
    let libraries: Vec<_> = library_directories.iter().map(|directory| session.uri(directory, library_file)).collect();
    session.open(&libraries[0], library_text, 1);
    session.wait_for_analysis();
    for library in &libraries[1..] { session.open(library, library_text, 1); }
    session.open(&device, device_text, 1);
    session.wait_for_analysis();
    for library in &libraries {
    let published = session.diagnostics.get(library).unwrap_or_else(|| panic!("expected diagnostics for {}, published to {:?}", library, session.diagnostics.keys()));
    let duplicate = published.as_array().unwrap().iter().find(|diag| diag["message"] == "Duplicate template name; 't'")
        .unwrap_or_else(|| panic!("missing duplicate diagnostic: {}", published));
    assert_eq!(duplicate["relatedInformation"][0]["location"]["uri"], device);
    }
    session.diagnostics.clear();
    session.change(&device, 2, json!({"text":device_text.replace("template t {", "template renamed {")}));
    session.wait_for_analysis();
    for library in &libraries {
        assert_eq!(session.diagnostics.get(library), Some(&json!([])), "client must receive an explicit clear for {}", library);
    }
    if let [survivor, closing] = libraries.as_slice() {
        session.change(&device, 3, json!({"text":device_text}));
        session.wait_for_analysis();
        assert!(!session.diagnostics[closing].as_array().unwrap().is_empty());
        session.notify("textDocument/didClose", json!({"textDocument":{"uri":closing}}));
        session.receive_until(|message| message["method"] == "textDocument/publishDiagnostics"
                              && message["params"]["uri"] == *closing
                              && message["params"]["diagnostics"] == json!([]));
        assert!(!session.diagnostics[survivor].as_array().unwrap().is_empty());
    }
}

#[test]
fn canonical_diagnostic_related_uri_and_clear() { duplicate_diagnostic("real", &["real"]); }

#[test]
fn diagnostic_preserves_related_alias_uri() { duplicate_diagnostic("alias", &["real"]); }

#[test]
fn diagnostics_publish_and_clear_on_both_open_uris() { duplicate_diagnostic("real", &["real", "alias"]); }
