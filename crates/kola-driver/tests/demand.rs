use std::{cell::RefCell, io, rc::Rc, sync::Arc};

use camino::{Utf8Path, Utf8PathBuf};
use kola_bindings::{BoundFile, BoundFileProvider};
use kola_driver::{Driver, Workspace};
use kola_linker::{LinkError, LinkMode, SourceLinkError, link};
use kola_span::{
    DiagnosticSources, Issue, Report, SourceId,
    io::{FileSystem, MockFileSystem, ReadDir},
};

struct RecordingFileSystem {
    files: MockFileSystem,
    reads: Rc<RefCell<Vec<Utf8PathBuf>>>,
}

impl FileSystem for RecordingFileSystem {
    fn read_dir(&self, path: &Utf8Path) -> io::Result<ReadDir> {
        self.files.read_dir(path)
    }

    fn read_file(&self, path: &Utf8Path) -> io::Result<String> {
        self.reads.borrow_mut().push(path.to_owned());
        self.files.read_file(path)
    }

    fn is_dir(&self, path: &Utf8Path) -> bool {
        self.files.is_dir(path)
    }

    fn is_file(&self, path: &Utf8Path) -> bool {
        self.files.is_file(path)
    }

    fn canonicalize(&self, path: &Utf8Path) -> io::Result<Utf8PathBuf> {
        self.files.canonicalize(path)
    }
}

#[test]
fn type_check_prints_quantifiers_and_patterns() {
    let mut fs = MockFileSystem::new();
    fs.add_file(
        "/main.kl".into(),
        r#"{
            get : forall (r : Row) . { name : Str | r } -> Str =
                fn record => case record | { name, ... } => name,
            main = let name = (get { name = "Kola" }) in case name | _ => name,
        }"#
        .into(),
    );
    let mut workspace = Workspace::new(fs);
    let typed = Driver::default()
        .type_check(&mut workspace, "/main.kl")
        .unwrap();
    assert!(typed.is_some());
}

#[test]
fn compile_reads_only_the_files_required_by_main() {
    let reads = Rc::new(RefCell::new(Vec::new()));
    let mut files = MockFileSystem::new();
    files.add_file(
        "/main.kl".into(),
        "{ module used = import used, module unused = import unused,
           base = 40, main = used::answer + used::answer }"
            .into(),
    );
    files.add_file(
        "/main/used.kl".into(),
        "{ answer = super::base + 2, private ignored = super::unused::broken }".into(),
    );
    files.add_file("/main/unused.kl".into(), "{ broken = }".into());
    let mut driver = Driver::default();
    let mut workspace = Workspace::new(RecordingFileSystem {
        files,
        reads: Rc::clone(&reads),
    });

    assert!(
        driver
            .compile(&mut workspace, "/main.kl")
            .unwrap()
            .is_some()
    );
    assert_eq!(&*reads.borrow(), &["/main.kl", "/main/used.kl"]);

    reads.borrow_mut().clear();
    assert!(driver.link(&mut workspace, "/main.kl").unwrap().is_none());
    assert_eq!(&*reads.borrow(), &["/main/unused.kl"]);
}

struct RecordingBoundFiles {
    workspace: Workspace,
    requests: Vec<SourceId>,
}

impl BoundFileProvider for RecordingBoundFiles {
    fn bound_file(&mut self, file: SourceId, report: &mut Report) -> Option<Arc<BoundFile>> {
        self.requests.push(file);
        self.workspace.bound_file(file, report)
    }
}

#[test]
fn linker_requests_each_needed_file_once_and_workspace_reuses_bindings() {
    let mut fs = MockFileSystem::new();
    fs.add_file(
        "/main.kl".into(),
        "{ module used = import used, module unused = import unused, main = used::n + used::n }"
            .into(),
    );
    fs.add_file("/main/used.kl".into(), "{ n = 21 }".into());
    let mut workspace = Workspace::new(fs);
    let entry = workspace
        .register_source(Utf8Path::new("/main.kl"))
        .unwrap();
    let used = workspace
        .register_source(Utf8Path::new("/main/used.kl"))
        .unwrap();
    let mut files = RecordingBoundFiles {
        workspace,
        requests: Vec::new(),
    };

    let mut report = Report::new();
    let first = link(&mut files, entry, LinkMode::Entry, &mut report).unwrap();
    assert_eq!(files.requests, [entry, used]);
    let second = link(&mut files, entry, LinkMode::Entry, &mut report).unwrap();
    assert!(Arc::ptr_eq(
        first.bound().file(used).unwrap(),
        second.bound().file(used).unwrap(),
    ));
}

#[test]
fn demanded_missing_import_points_to_its_declaration() {
    let source = "{ module absent = import absent, main = absent::n }";
    let mut fs = MockFileSystem::new();
    fs.add_file("/main.kl".into(), source.into());
    let mut workspace = Workspace::new(fs);
    let entry = workspace
        .register_source(Utf8Path::new("/main.kl"))
        .unwrap();

    let mut report = Report::new();
    report.add_issue(Issue::error("Earlier issue", 0));
    let checkpoint = report.checkpoint();
    let Err(LinkError::Source(SourceLinkError::MissingImport { file, loc })) =
        link(&mut workspace, entry, LinkMode::Entry, &mut report)
    else {
        panic!("expected a missing import");
    };
    assert!(!report.has_messages_since(checkpoint));
    assert_eq!(loc.path, entry);
    assert_eq!(&source[loc.span.start..loc.span.end], "import absent");
    assert_eq!(workspace.path(file), "/main/absent.kl");
}

#[test]
fn demanded_invalid_file_reports_its_parser_diagnostic() {
    let mut fs = MockFileSystem::new();
    fs.add_file(
        "/main.kl".into(),
        "{ module child = import child, main = child::n }".into(),
    );
    fs.add_file("/main/child.kl".into(), "{ n = }".into());
    let mut workspace = Workspace::new(fs);
    let entry = workspace
        .register_source(Utf8Path::new("/main.kl"))
        .unwrap();
    let child = workspace
        .register_source(Utf8Path::new("/main/child.kl"))
        .unwrap();

    let mut report = Report::new();
    let checkpoint = report.checkpoint();
    let Err(error @ LinkError::Frontend) =
        link(&mut workspace, entry, LinkMode::Entry, &mut report)
    else {
        panic!("expected a reported frontend failure");
    };
    assert!(report.has_messages_since(checkpoint));
    assert!(report.diagnostics.iter().any(|diag| diag.loc.path == child));
    let diagnosed = report.checkpoint();
    error.report(&Default::default(), &mut report);
    assert!(!report.has_messages_since(diagnosed));
}

#[test]
fn parse_assigns_import_keys_without_reading_targets() {
    let reads = Rc::new(RefCell::new(Vec::new()));
    let mut files = MockFileSystem::new();
    files.add_file(
        "/main.kl".into(),
        "{ module absent = import absent }".into(),
    );
    files.add_file(
        "/uppercase.kl".into(),
        "{ module mixed = import Upper }".into(),
    );
    let mut driver = Driver::default();
    let mut workspace = Workspace::new(RecordingFileSystem {
        files,
        reads: Rc::clone(&reads),
    });

    let parsed = driver
        .parse(&mut workspace, ["/uppercase.kl", "/main.kl"])
        .unwrap();
    assert_eq!(parsed.len(), 1);
    assert_eq!(&*reads.borrow(), &["/uppercase.kl", "/main.kl"]);

    reads.borrow_mut().clear();
    let bound = driver.bind(&mut workspace, ["/main.kl"]).unwrap();
    assert_eq!(bound.file_ids().count(), 1);
    assert!(reads.borrow().is_empty());

    reads.borrow_mut().clear();
    assert!(driver.link(&mut workspace, "/main.kl").unwrap().is_none());
    assert_eq!(&*reads.borrow(), &["/main/absent.kl"]);
}

#[test]
fn whole_project_link_seeds_transitive_imports_without_main() {
    let reads = Rc::new(RefCell::new(Vec::new()));
    let mut files = MockFileSystem::new();
    files.add_file("/main.kl".into(), "{ module child = import child }".into());
    files.add_file(
        "/main/child.kl".into(),
        "{ private module leaf = import leaf }".into(),
    );
    files.add_file(
        "/main/child/leaf.kl".into(),
        "{ private value = 42 }".into(),
    );
    let mut workspace = Workspace::new(RecordingFileSystem {
        files,
        reads: Rc::clone(&reads),
    });
    let mut driver = Driver::default();

    let program = driver.link(&mut workspace, "/main.kl").unwrap().unwrap();
    assert_eq!(program.bound().file_ids().count(), 3);
    assert_eq!(
        &*reads.borrow(),
        &["/main.kl", "/main/child.kl", "/main/child/leaf.kl"]
    );
}

#[test]
fn project_link_follows_private_imports_in_anonymous_operands() {
    let source = "{ module app = { private module bad = import missing } with {}, main = 1 }";
    let reads = Rc::new(RefCell::new(Vec::new()));
    let mut files = MockFileSystem::new();
    files.add_file("/main.kl".into(), source.into());
    let mut workspace = Workspace::new(RecordingFileSystem {
        files,
        reads: Rc::clone(&reads),
    });
    let mut driver = Driver::default();
    assert!(
        driver
            .compile(&mut workspace, "/main.kl")
            .unwrap()
            .is_some()
    );
    assert_eq!(&*reads.borrow(), &["/main.kl"]);

    let entry = workspace
        .register_source(Utf8Path::new("/main.kl"))
        .unwrap();
    let Err(LinkError::Source(SourceLinkError::MissingImport { loc, .. })) =
        link(&mut workspace, entry, LinkMode::Project, &mut Report::new())
    else {
        panic!("expected project linking to follow the private import");
    };
    assert_eq!(loc.path, entry);
    assert_eq!(&source[loc.span.start..loc.span.end], "import missing");
    assert_eq!(&*reads.borrow(), &["/main.kl", "/main/missing.kl"]);
}

#[test]
fn project_checks_the_provider_surface_and_compile_checks_used_forwarders() {
    for (answer, compile_succeeds) in [("42", true), ("unused", false)] {
        let source = format!(
            "{{ module lib = import lib,
                module app = {{ answer : Num }} using {{ answer = {answer}, unused = lib::n }},
                main = app::answer }}"
        );
        let reads = Rc::new(RefCell::new(Vec::new()));
        let mut files = MockFileSystem::new();
        files.add_file("/main.kl".into(), source.clone());
        files.add_file("/main/lib.kl".into(), "{ other = 1 }".into());
        let mut workspace = Workspace::new(RecordingFileSystem {
            files,
            reads: Rc::clone(&reads),
        });
        let mut driver = Driver::default();
        let compiled = driver.compile(&mut workspace, "/main.kl").unwrap();
        assert_eq!(compiled.is_some(), compile_succeeds);
        let expected_reads = if compile_succeeds {
            &["/main.kl"][..]
        } else {
            &["/main.kl", "/main/lib.kl"][..]
        };
        assert_eq!(&*reads.borrow(), expected_reads);

        let entry = workspace
            .register_source(Utf8Path::new("/main.kl"))
            .unwrap();
        let Err(LinkError::Source(SourceLinkError::SelectsMissing { loc, .. })) =
            link(&mut workspace, entry, LinkMode::Project, &mut Report::new())
        else {
            panic!("expected project linking to check the unused provider value");
        };
        assert_eq!(loc.path, entry);
        assert_eq!(&source[loc.span.start..loc.span.end], "n");
        assert_eq!(&*reads.borrow(), &["/main.kl", "/main/lib.kl"]);
    }
}
