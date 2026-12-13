use unscanny::Scanner;

use kola_span::{Diagnostic, IntoDiagnostic, Loc, Report, SourceId, Span};

use crate::{
    token::{Token, TokenKind, Tokens},
    vocabulary::Punct,
};

/// Scan one source buffer into lexical tokens and report lexical errors.
pub fn lex_file(source: SourceId, text: &str, report: &mut Report) -> Tokens {
    let mut tokens = Vec::new();
    let mut lexer = Lexer::new(source, text);
    while let Some(result) = lexer.next_token() {
        match result {
            Ok(token) => tokens.push(token),
            Err(diagnostic) => report.add_diagnostic(diagnostic),
        }
    }
    tokens
}

#[derive(Debug, thiserror::Error)]
enum LexErrorKind {
    #[error("unexpected character '{0}'")]
    Unexpected(char),
    #[error("unterminated string literal")]
    UnterminatedString,
}

impl IntoDiagnostic for LexErrorKind {}

/// Scans a single source buffer and advances past each token or error.
struct Lexer<'t> {
    source: SourceId,
    scanner: Scanner<'t>,
}

impl<'t> Lexer<'t> {
    fn new(source: SourceId, text: &'t str) -> Self {
        Self {
            source,
            scanner: Scanner::new(text),
        }
    }

    fn next_token(&mut self) -> Option<Result<Token, Diagnostic>> {
        self.scanner.eat_whitespace();
        let first = self.scanner.peek()?;
        let start = self.scanner.cursor();

        let kind = match first {
            '#' => Ok(self.comment()),
            '"' => self.string(),
            c if c.is_ascii_digit() => Ok(self.number()),
            c if c.is_ascii_alphabetic() || c == '_' => {
                self.scanner
                    .eat_while(|c: char| c.is_ascii_alphanumeric() || c == '_');
                Ok(TokenKind::Word)
            }
            c => self.punct(c),
        };
        let span = Span::new(start, self.scanner.cursor());
        Some(
            kind.map(|kind| Token { kind, span })
                .map_err(|kind| kind.into_diagnostic(Loc::new(self.source, span))),
        )
    }

    fn comment(&mut self) -> TokenKind {
        self.scanner.eat();
        let doc = self.scanner.eat_if('|');
        self.scanner.eat_until('\n');
        if doc {
            TokenKind::DocComment
        } else {
            TokenKind::Comment
        }
    }

    fn string(&mut self) -> Result<TokenKind, LexErrorKind> {
        self.scanner.eat();
        while let Some(c) = self.scanner.eat() {
            match c {
                '"' => return Ok(TokenKind::String),
                // An escaped quote is part of the string.
                '\\' => {
                    self.scanner.eat();
                }
                _ => {}
            }
        }
        Err(LexErrorKind::UnterminatedString)
    }

    fn number(&mut self) -> TokenKind {
        self.scanner.eat_while(|c: char| c.is_ascii_digit());
        // A dot starts a decimal part only when followed by a digit, as in 42.5.
        if matches!(self.scanner.after().as_bytes(), [b'.', digit, ..] if digit.is_ascii_digit()) {
            self.scanner.eat();
            self.scanner.eat_while(|c: char| c.is_ascii_digit());
        }
        TokenKind::Number
    }

    fn punct(&mut self, first: char) -> Result<TokenKind, LexErrorKind> {
        let Some(spelling) = Punct::prefix(self.scanner.after()) else {
            self.scanner.eat();
            return Err(LexErrorKind::Unexpected(first));
        };
        self.scanner.jump(self.scanner.cursor() + spelling.len());
        Ok(TokenKind::Punct)
    }
}

#[cfg(test)]
mod test {
    use camino::Utf8Path;
    use kola_span::{Diagnostic, Loc, Report, SourcePaths, Span};

    use super::{Lexer, Token, lex_file};
    use crate::token::{TokenKind, TokenKind::*, Tokens};

    fn tokenize(text: &str) -> (Tokens, Report) {
        let source = SourcePaths::default().intern(Utf8Path::new("test.kl"));
        let mut report = Report::new();
        let tokens = lex_file(source, text, &mut report);
        (tokens, report)
    }

    fn tokenize_str(text: &str) -> Vec<(TokenKind, &str)> {
        let (tokens, errors) = tokenize(text);
        assert!(errors.is_empty(), "Unexpected errors: {:?}", errors);

        tokens
            .into_iter()
            .map(|token| (token.kind, token.lexeme(text).text))
            .collect()
    }

    #[test]
    fn test_empty() {
        let tokens = tokenize_str("");
        assert!(tokens.is_empty());
    }

    #[test]
    fn test_whitespace() {
        let tokens = tokenize_str("   \n\t   ");
        assert!(tokens.is_empty());
    }

    #[test]
    fn test_comments() {
        let tokens = tokenize_str("# This is a comment\n# And another one");
        assert_eq!(tokens.len(), 2);
        assert_eq!(tokens[0], (Comment, "# This is a comment"));
        assert_eq!(tokens[1], (Comment, "# And another one"));

        let tokens = tokenize_str("# Comment\nlet");
        assert_eq!(tokens.len(), 2);
        assert_eq!(tokens[0], (Comment, "# Comment"));
        assert_eq!(tokens[1], (Word, "let"));
    }

    #[test]
    fn test_doc_comments() {
        let tokens = tokenize_str("#| This is a doc comment");
        assert_eq!(tokens.len(), 1);
        assert_eq!(tokens[0], (DocComment, "#| This is a doc comment"));
    }

    #[test]
    fn test_lower_symbols() {
        let tokens = tokenize_str("x y z abc_123 camelCase snake_case");
        assert_eq!(tokens.len(), 6);
        assert_eq!(tokens[0], (Word, "x"));
        assert_eq!(tokens[1], (Word, "y"));
        assert_eq!(tokens[2], (Word, "z"));
        assert_eq!(tokens[3], (Word, "abc_123"));
        assert_eq!(tokens[4], (Word, "camelCase"));
        assert_eq!(tokens[5], (Word, "snake_case"));
    }

    #[test]
    fn test_upper_symbols() {
        let tokens = tokenize_str("Option Some Empty MyType");
        assert_eq!(tokens.len(), 4);
        assert_eq!(tokens[0], (Word, "Option"));
        assert_eq!(tokens[1], (Word, "Some"));
        assert_eq!(tokens[2], (Word, "Empty"));
        assert_eq!(tokens[3], (Word, "MyType"));
    }

    #[test]
    fn test_keywords() {
        let input = "module effect type forall fn let in if then else case handle with over using private do None";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 18);
        assert_eq!(tokens[0], (Word, "module"));
        assert_eq!(tokens[1], (Word, "effect"));
        assert_eq!(tokens[2], (Word, "type"));
        assert_eq!(tokens[3], (Word, "forall"));
        assert_eq!(tokens[4], (Word, "fn"));
        assert_eq!(tokens[5], (Word, "let"));
        assert_eq!(tokens[6], (Word, "in"));
        assert_eq!(tokens[7], (Word, "if"));
        assert_eq!(tokens[8], (Word, "then"));
        assert_eq!(tokens[9], (Word, "else"));
        assert_eq!(tokens[10], (Word, "case"));
        assert_eq!(tokens[11], (Word, "handle"));
        assert_eq!(tokens[12], (Word, "with"));
        assert_eq!(tokens[13], (Word, "over"));
        assert_eq!(tokens[14], (Word, "using"));
        assert_eq!(tokens[15], (Word, "private"));
        assert_eq!(tokens[16], (Word, "do"));
        assert_eq!(tokens[17], (Word, "None"));
    }

    #[test]
    fn test_keyword_prefixed_idents() {
        let tokens = tokenize_str("letter inform donut types");
        assert_eq!(tokens.len(), 4);
        assert_eq!(tokens[0], (Word, "letter"));
        assert_eq!(tokens[1], (Word, "inform"));
        assert_eq!(tokens[2], (Word, "donut"));
        assert_eq!(tokens[3], (Word, "types"));
    }

    #[test]
    fn test_numeric_literals() {
        let tokens = tokenize_str("123 45.67 0 0.0");
        assert_eq!(tokens.len(), 4);
        assert_eq!(tokens[0], (Number, "123"));
        assert_eq!(tokens[1], (Number, "45.67"));
        assert_eq!(tokens[2], (Number, "0"));
        assert_eq!(tokens[3], (Number, "0.0"));
    }

    #[test]
    fn test_boolean_literals() {
        let tokens = tokenize_str("true false");
        assert_eq!(tokens.len(), 2);
        assert_eq!(tokens[0], (Word, "true"));
        assert_eq!(tokens[1], (Word, "false"));
    }

    #[test]
    fn test_string_literals() {
        let tokens = tokenize_str(r#""hello" "world" "\"quoted\"" "\n\t""#);
        assert_eq!(tokens.len(), 4);
        assert_eq!(tokens[0], (String, "\"hello\""));
        assert_eq!(tokens[1], (String, "\"world\""));
        assert_eq!(tokens[2], (String, "\"\\\"quoted\\\"\""));
        assert_eq!(tokens[3], (String, "\"\\n\\t\""));
    }

    #[test]
    fn test_unit_literal() {
        let tokens = tokenize_str("()");
        assert_eq!(tokens.len(), 1);
        assert_eq!(tokens[0], (Punct, "()"));
    }

    #[test]
    fn test_single_character_punctuation_and_underscore() {
        let tokens = tokenize_str("= + - * / % ! & . : , ~ | \\ _");
        assert_eq!(tokens.len(), 15);
        assert_eq!(tokens[0], (Punct, "="));
        assert_eq!(tokens[1], (Punct, "+"));
        assert_eq!(tokens[2], (Punct, "-"));
        assert_eq!(tokens[3], (Punct, "*"));
        assert_eq!(tokens[4], (Punct, "/"));
        assert_eq!(tokens[5], (Punct, "%"));
        assert_eq!(tokens[6], (Punct, "!"));
        assert_eq!(tokens[7], (Punct, "&"));
        assert_eq!(tokens[8], (Punct, "."));
        assert_eq!(tokens[9], (Punct, ":"));
        assert_eq!(tokens[10], (Punct, ","));
        assert_eq!(tokens[11], (Punct, "~"));
        assert_eq!(tokens[12], (Punct, "|"));
        assert_eq!(tokens[13], (Punct, "\\"));
        assert_eq!(tokens[14], (Word, "_"));
    }

    #[test]
    fn test_delimiters() {
        let tokens = tokenize_str("( [ { ) ] } < >");
        assert_eq!(tokens.len(), 8);
        assert_eq!(tokens[0], (Punct, "("));
        assert_eq!(tokens[1], (Punct, "["));
        assert_eq!(tokens[2], (Punct, "{"));
        assert_eq!(tokens[3], (Punct, ")"));
        assert_eq!(tokens[4], (Punct, "]"));
        assert_eq!(tokens[5], (Punct, "}"));
        assert_eq!(tokens[6], (Punct, "<"));
        assert_eq!(tokens[7], (Punct, ">"));
    }

    #[test]
    fn test_two_character_punctuation() {
        let tokens = tokenize_str("+= -= *= /= %= <= >= == != -> => :: |> <| && || ++");
        assert_eq!(tokens.len(), 17);
        assert_eq!(tokens[0], (Punct, "+="));
        assert_eq!(tokens[1], (Punct, "-="));
        assert_eq!(tokens[2], (Punct, "*="));
        assert_eq!(tokens[3], (Punct, "/="));
        assert_eq!(tokens[4], (Punct, "%="));
        assert_eq!(tokens[5], (Punct, "<="));
        assert_eq!(tokens[6], (Punct, ">="));
        assert_eq!(tokens[7], (Punct, "=="));
        assert_eq!(tokens[8], (Punct, "!="));
        assert_eq!(tokens[9], (Punct, "->"));
        assert_eq!(tokens[10], (Punct, "=>"));
        assert_eq!(tokens[11], (Punct, "::"));
        assert_eq!(tokens[12], (Punct, "|>"));
        assert_eq!(tokens[13], (Punct, "<|"));
        assert_eq!(tokens[14], (Punct, "&&"));
        assert_eq!(tokens[15], (Punct, "||"));
        assert_eq!(tokens[16], (Punct, "++"));
    }

    #[test]
    fn test_triple_dot() {
        let tokens = tokenize_str("...");
        assert_eq!(tokens.len(), 1);
        assert_eq!(tokens[0], (Punct, "..."));
    }

    #[test]
    fn test_complex_expressions() {
        let input = "let x = 42 in x + 10";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 8);
        assert_eq!(tokens[0], (Word, "let"));
        assert_eq!(tokens[1], (Word, "x"));
        assert_eq!(tokens[2], (Punct, "="));
        assert_eq!(tokens[3], (Number, "42"));
        assert_eq!(tokens[4], (Word, "in"));
        assert_eq!(tokens[5], (Word, "x"));
        assert_eq!(tokens[6], (Punct, "+"));
        assert_eq!(tokens[7], (Number, "10"));

        let input = "fn x => x * 2";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 6);
        assert_eq!(tokens[0], (Word, "fn"));
        assert_eq!(tokens[1], (Word, "x"));
        assert_eq!(tokens[2], (Punct, "=>"));
        assert_eq!(tokens[3], (Word, "x"));
        assert_eq!(tokens[4], (Punct, "*"));
        assert_eq!(tokens[5], (Number, "2"));

        let input = "if a == b then \"equal\" else \"not equal\"";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 8);
        assert_eq!(tokens[0], (Word, "if"));
        assert_eq!(tokens[1], (Word, "a"));
        assert_eq!(tokens[2], (Punct, "=="));
        assert_eq!(tokens[3], (Word, "b"));
        assert_eq!(tokens[4], (Word, "then"));
        assert_eq!(tokens[5], (String, "\"equal\""));
        assert_eq!(tokens[6], (Word, "else"));
        assert_eq!(tokens[7], (String, "\"not equal\""));
    }

    #[test]
    fn test_complex_types() {
        let input = "forall a . a -> a";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 6);
        assert_eq!(tokens[0], (Word, "forall"));
        assert_eq!(tokens[1], (Word, "a"));
        assert_eq!(tokens[2], (Punct, "."));
        assert_eq!(tokens[3], (Word, "a"));
        assert_eq!(tokens[4], (Punct, "->"));
        assert_eq!(tokens[5], (Word, "a"));

        let input = "type Option = forall a . < Some: a, Empty >";
        let tokens = tokenize_str(input);
        assert_eq!(tokens.len(), 13);
        assert_eq!(tokens[0], (Word, "type"));
        assert_eq!(tokens[1], (Word, "Option"));
        assert_eq!(tokens[2], (Punct, "="));
        assert_eq!(tokens[3], (Word, "forall"));
        assert_eq!(tokens[4], (Word, "a"));
        assert_eq!(tokens[5], (Punct, "."));
        assert_eq!(tokens[6], (Punct, "<"));
        assert_eq!(tokens[7], (Word, "Some"));
        assert_eq!(tokens[8], (Punct, ":"));
        assert_eq!(tokens[9], (Word, "a"));
        assert_eq!(tokens[10], (Punct, ","));
        assert_eq!(tokens[11], (Word, "Empty"));
        assert_eq!(tokens[12], (Punct, ">"));
    }

    #[test]
    fn lexer_advances_past_errors() {
        let text = "é 42 \"open";
        let source = SourcePaths::default().intern(Utf8Path::new("test.kl"));
        let mut lexer = Lexer::new(source, text);

        assert_eq!(
            lexer.next_token().unwrap().unwrap_err(),
            Diagnostic::error(
                Loc::new(source, Span::new(0, 2)),
                "unexpected character 'é'"
            ),
        );
        assert!(matches!(
            lexer.next_token(),
            Some(Ok(Token { kind: Number, span })) if span == Span::new(3, 5)
        ));
        assert_eq!(
            lexer.next_token().unwrap().unwrap_err(),
            Diagnostic::error(
                Loc::new(source, Span::new(6, text.len())),
                "unterminated string literal",
            ),
        );
        assert!(lexer.next_token().is_none());
    }

    #[test]
    fn test_recovery() {
        // Invalid tokens should be skipped and lexing should continue
        let (tokens, errors) = tokenize("let x = ` 42");
        assert_eq!(errors.diagnostics.len(), 1);
        assert_eq!(tokens.len(), 4); // let, x, =, 42
    }

    #[test]
    fn test_spans() {
        let input = "let x = 42";
        let (tokens, report) = tokenize(input);
        assert!(report.is_empty());

        assert_eq!(tokens[0].span, Span::new(0, 3)); // "let"
        assert_eq!(tokens[1].span, Span::new(4, 5)); // "x"
        assert_eq!(tokens[2].span, Span::new(6, 7)); // "="
        assert_eq!(tokens[3].span, Span::new(8, 10)); // "42"
    }

    #[test]
    fn splits_only_at_lexical_boundaries() {
        assert_eq!(
            tokenize_str(".... .. 42.method _name () ( )"),
            [
                (Punct, "..."),
                (Punct, "."),
                (Punct, "."),
                (Punct, "."),
                (Number, "42"),
                (Punct, "."),
                (Word, "method"),
                (Word, "_name"),
                (Punct, "()"),
                (Punct, "("),
                (Punct, ")"),
            ]
        );
    }
}
