use crate::{
    grammar::{ExprParser, ItemListParser, TypeParser},
    source::{SourceId, SourceMap, SourceSpan, Span},
    syntax::{
        ast::{Expr, Item, Program, RawType},
        lexer::{Lexer, LocatedLexError},
        token::Token,
    },
};
use lalrpop_util::ParseError;
use std::fmt;

#[derive(Clone, Debug, PartialEq)]
pub enum ParserActionError {
    Lex(LocatedLexError),
    DuplicateTypeAnnotation { range: Span },
}

impl fmt::Display for ParserActionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lex(error) => error.kind.fmt(f),
            Self::DuplicateTypeAnnotation { range } => write!(
                f,
                "DuplicateTypeAnnotation {{ span: ({}, {}) }}",
                range.start(),
                range.end()
            ),
        }
    }
}

pub type RelativeParseError = ParseError<usize, Token, ParserActionError>;

#[derive(Clone, Debug, PartialEq)]
pub struct LocatedParseError {
    span: SourceSpan,
    cause: RelativeParseError,
}

impl LocatedParseError {
    pub fn source(&self) -> SourceId {
        self.span.source()
    }
    pub fn span(&self) -> SourceSpan {
        self.span
    }
    pub fn cause(&self) -> &RelativeParseError {
        &self.cause
    }
    pub fn is_unrecognized_eof(&self) -> bool {
        matches!(self.cause, ParseError::UnrecognizedEof { .. })
    }
}

impl fmt::Display for LocatedParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.cause.fmt(f)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum ParseSourceError {
    UnknownSource(SourceId),
    Syntax(LocatedParseError),
}

impl fmt::Display for ParseSourceError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnknownSource(id) => write!(f, "unknown source {id:?}"),
            Self::Syntax(error) => write!(f, "parse error: {error}"),
        }
    }
}

impl std::error::Error for ParseSourceError {}

pub(crate) fn at(sources: &SourceMap, source: SourceId, start: usize, end: usize) -> SourceSpan {
    let range = Span::new(start, end).expect("parser produced reversed source bounds");
    sources
        .span(source, range)
        .expect("parser produced invalid source bounds")
}

fn locate(
    sources: &SourceMap,
    source: SourceId,
    len: usize,
    cause: RelativeParseError,
) -> LocatedParseError {
    let (start, end) = match &cause {
        ParseError::InvalidToken { location } => (*location, *location),
        ParseError::UnrecognizedEof { .. } => (len, len),
        ParseError::UnrecognizedToken {
            token: (start, _, end),
            ..
        }
        | ParseError::ExtraToken {
            token: (start, _, end),
        } => (*start, *end),
        ParseError::User { error } => {
            let range = match error {
                ParserActionError::Lex(error) => error.range,
                ParserActionError::DuplicateTypeAnnotation { range } => *range,
            };
            (range.start(), range.end())
        }
    };
    LocatedParseError {
        span: at(sources, source, start, end),
        cause,
    }
}

fn parse_registered<T>(
    sources: &SourceMap,
    source: SourceId,
    parse: impl FnOnce(Lexer<'_>) -> Result<T, RelativeParseError>,
) -> Result<T, ParseSourceError> {
    let text = sources
        .get(source)
        .ok_or(ParseSourceError::UnknownSource(source))?
        .text();
    parse(Lexer::new(text))
        .map_err(|cause| ParseSourceError::Syntax(locate(sources, source, text.len(), cause)))
}

pub fn parse_items(sources: &SourceMap, source: SourceId) -> Result<Vec<Item>, ParseSourceError> {
    parse_registered(sources, source, |lexer| {
        ItemListParser::new().parse(
            source,
            sources,
            lexer.map(|token| token.map_err(ParserActionError::Lex)),
        )
    })
}

pub fn parse(sources: &SourceMap, source: SourceId) -> Result<Program, ParseSourceError> {
    parse_items(sources, source)
}

pub fn parse_expr(sources: &SourceMap, source: SourceId) -> Result<Expr, ParseSourceError> {
    parse_registered(sources, source, |lexer| {
        ExprParser::new().parse(
            source,
            sources,
            lexer.map(|token| token.map_err(ParserActionError::Lex)),
        )
    })
}

pub fn parse_type(sources: &SourceMap, source: SourceId) -> Result<RawType, ParseSourceError> {
    parse_registered(sources, source, |lexer| {
        TypeParser::new().parse(
            source,
            sources,
            lexer.map(|token| token.map_err(ParserActionError::Lex)),
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::SourceOrigin;

    fn register(map: &mut SourceMap, text: &str) -> SourceId {
        map.register(SourceOrigin::Api, text.into()).unwrap()
    }

    #[test]
    fn registered_parse_separates_identical_text_and_rejects_unknown_id() {
        let mut map = SourceMap::default();
        let text = "/* λ */ 1";
        let first = register(&mut map, text);
        let second = register(&mut map, text);
        let a = parse_expr(&map, first).unwrap().span.unwrap();
        let b = parse_expr(&map, second).unwrap().span.unwrap();
        assert_ne!(a, b);
        assert_eq!(a.range(), b.range());
        assert_eq!(map.slice(a), Some("1"));
        assert_eq!(map.slice(b), Some("1"));
        assert_eq!(
            parse_expr(&SourceMap::default(), first).unwrap_err(),
            ParseSourceError::UnknownSource(first)
        );
    }

    #[test]
    fn lexical_failures_keep_exact_logos_ranges() {
        let mut map = SourceMap::default();
        for text in ["💣", "99999999999999999999999999999", "\"unterminated"] {
            let id = register(&mut map, text);
            let ParseSourceError::Syntax(error) = parse_expr(&map, id).unwrap_err() else {
                panic!("expected syntax failure");
            };
            let ParseError::User {
                error: ParserActionError::Lex(lex),
            } = error.cause()
            else {
                panic!("{error:?}");
            };
            let original = Lexer::new(text).next().unwrap().unwrap_err();
            assert_eq!(lex, &original);
            assert_eq!(error.source(), id);
            assert_eq!(
                map.slice(error.span()),
                text.get(lex.range.start()..lex.range.end())
            );
            if text == "💣" {
                assert_eq!(map.slice(error.span()), Some(text));
            }
        }
    }

    #[test]
    fn parse_variants_use_validated_token_ranges_and_physical_eof() {
        let mut map = SourceMap::default();
        let text = "1 + /* λ */";
        let id = register(&mut map, text);
        let ParseSourceError::Syntax(error) = parse_expr(&map, id).unwrap_err() else {
            panic!("expected EOF");
        };
        assert!(error.is_unrecognized_eof());
        assert_eq!(
            error.span().range(),
            Span::new(text.len(), text.len()).unwrap()
        );
        assert!(matches!(
            error.cause(),
            ParseError::UnrecognizedEof { location: 3, .. }
        ));

        let empty = register(&mut map, "");
        let ParseSourceError::Syntax(error) = parse_items(&map, empty).unwrap_err() else {
            panic!("expected EOF");
        };
        assert_eq!(map.slice(error.span()), Some(""));

        for (cause, expected) in [
            (ParseError::InvalidToken { location: 0 }, ""),
            (
                ParseError::UnrecognizedToken {
                    token: (0, Token::RParen, 1),
                    expected: vec![],
                },
                "1",
            ),
            (
                ParseError::ExtraToken {
                    token: (0, Token::RParen, 1),
                },
                "1",
            ),
        ] {
            let error = locate(&map, id, text.len(), cause.clone());
            assert_eq!(error.cause(), &cause);
            assert_eq!(map.slice(error.span()), Some(expected));
        }

        let duplicate = register(&mut map, "(1 : Int) : Bool");
        let ParseSourceError::Syntax(error) = parse_expr(&map, duplicate).unwrap_err() else {
            panic!("expected duplicate annotation");
        };
        assert!(matches!(
            error.cause(),
            ParseError::User {
                error: ParserActionError::DuplicateTypeAnnotation { .. }
            }
        ));
        assert_eq!(map.slice(error.span()), Some(": Bool"));
    }

    #[test]
    fn empty_module_blocks_are_rejected_but_empty_expression_blocks_are_valid() {
        let mut map = SourceMap::default();
        for text in ["mod m {};", "mod m {  };", "mod m { /* empty */ };"] {
            let id = register(&mut map, text);
            assert!(
                matches!(parse_items(&map, id), Err(ParseSourceError::Syntax(_))),
                "{text}"
            );
        }
        for text in ["mod m;", "mod m { let x = 1; };", "{}"] {
            let id = register(&mut map, text);
            parse_items(&map, id).unwrap();
        }
    }
}
