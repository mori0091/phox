use super::token::{LexicalError, Token};
use crate::source::Span;
use logos::{Logos, SpannedIter};

pub type Spanned<Tok, Loc, Error> = Result<(Loc, Tok, Loc), Error>;

#[derive(Clone, Debug, PartialEq)]
pub struct LocatedLexError {
    pub kind: LexicalError,
    pub range: Span,
}

pub struct Lexer<'input> {
    // instead of an iterator over characters, we have a token iterator
    token_stream: SpannedIter<'input, Token>,
}

impl<'input> Lexer<'input> {
    pub fn new(input: &'input str) -> Self {
        // the Token::lexer() method is provided by the Logos trait
        Self {
            token_stream: Token::lexer(input).spanned(),
        }
    }
}

impl<'input> Iterator for Lexer<'input> {
    type Item = Spanned<Token, usize, LocatedLexError>;

    fn next(&mut self) -> Option<Self::Item> {
        self.token_stream.next().map(|(token, span)| {
            token
                .map(|token| (span.start, token, span.end))
                .map_err(|kind| LocatedLexError {
                    kind,
                    range: Span::new(span.start, span.end).expect("Logos range is ordered"),
                })
        })
    }
}
