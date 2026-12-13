use kola_interner::StrInterner;
use kola_lexer::lex_file;
use kola_parser::parser::{ParseInput, parse};
use kola_span::{Report, Source, SourcePaths};
use tower_lsp_server::ls_types as ls;

use crate::{server::Server, utils};

/// Analyze a full editor buffer and publish diagnostics with its document version.
async fn on_enter(server: &Server, uri: ls::Uri, version: i32, text: String) {
    let Some(path) = utils::uri_to_path(&uri) else {
        server
            .client
            .log_message(ls::MessageType::ERROR, "Invalid URI")
            .await;
        return;
    };

    let source = Source::from(text);
    let (report, parse_output) = {
        let mut paths = SourcePaths::default();
        let file = paths.intern(path.as_path());
        let mut report = Report::new();
        let tokens = lex_file(file, source.text(), &mut report);
        let parsed = if report.is_empty() {
            let mut names = StrInterner::default();
            let mut parsed = parse(
                ParseInput::new(file, source.text(), tokens, &mut names, &mut paths),
                &mut report,
            );
            report.append(std::mem::take(&mut parsed.recovered));
            Some(parsed)
        } else {
            None
        };
        (report, parsed)
    };

    if !report.is_empty() {
        publish(server, uri.clone(), version, &source, report).await;
    }

    if let Some(parse_output) = parse_output {
        server.outputs.insert(path.clone(), parse_output);
    }
    server.sources.insert(path, source);
}

async fn publish(server: &Server, uri: ls::Uri, version: i32, source: &Source, report: Report) {
    let diags = utils::report_to_diags(report, source);
    server
        .client
        .publish_diagnostics(uri, diags, Some(version))
        .await;
}

pub async fn on_opened(server: &Server, params: ls::DidOpenTextDocumentParams) {
    let msg = format!("File opened: {:?}", &params.text_document.uri);
    server.client.log_message(ls::MessageType::INFO, msg).await;

    let ls::DidOpenTextDocumentParams {
        text_document:
            ls::TextDocumentItem {
                uri,
                language_id: _,
                version,
                text,
            },
    } = params;

    on_enter(server, uri, version, text).await;
}

pub async fn on_changed(server: &Server, params: ls::DidChangeTextDocumentParams) {
    let msg = format!("File changed: {:?}", &params.text_document.uri);
    server.client.log_message(ls::MessageType::INFO, msg).await;

    let ls::DidChangeTextDocumentParams {
        text_document: ls::VersionedTextDocumentIdentifier { uri, version },
        mut content_changes,
    } = params;

    let text = content_changes.remove(0).text;

    on_enter(server, uri, version, text).await;
}

pub async fn on_saved(server: &Server, params: ls::DidSaveTextDocumentParams) {
    let msg = format!("File saved: {:?}", &params.text_document.uri);
    server.client.log_message(ls::MessageType::INFO, msg).await;
}

pub async fn on_closed(server: &Server, params: ls::DidCloseTextDocumentParams) {
    let msg = format!("File closed: {:?}", &params.text_document.uri);
    server.client.log_message(ls::MessageType::INFO, msg).await;
}
