use crate::{parser, Parser, ParserError};

pub struct Literal {
    pub value: &'static str,
    pub parser_name: &'static str,
}

impl<'a, C, E> Parser<'a, C, (), E> for Literal
where
    E: From<ParserError> + 'a,
    C: 'a,
{
    fn parse(&self, ctx: &'a crate::prelude::ParserContext<'a, C, E>) -> Option<()> {
        let matched = self
            .value
            .bytes()
            .zip(ctx.slice().bytes())
            .take_while(|(a, b)| a == b)
            .count();
        ctx.advance(matched);
        if matched == self.value.len() {
            return Some(());
        }
        let err = ParserError::ExpectedLiteral(self.value, self.parser_name).into();
        ctx.err(err);
        ctx.reset(ctx.cursor() - matched);
        None
    }
}

/// Create a parser which parses a string literal. Generates errors for partial matches.
#[inline(always)]
pub fn literal(value: &'static str, parser_name: &'static str) -> Literal {
    Literal { value, parser_name }
}

/// Create a parser which parses a single character matching a predicate.
#[inline(always)]
pub fn char_filter<'p, C, E>(
    f: impl Fn(&char) -> bool + 'static,
    token_name: &'static str,
) -> impl Parser<'p, C, char, E>
where
    E: From<ParserError> + 'p,
    C: 'p,
{
    parser(move |ctx| {
        let next = ctx.slice().chars().next();
        if let Some(next) = next {
            if f(&next) {
                ctx.advance(next.len_utf8());
                return Some(next);
            }
        };
        let error = ParserError::ExpectedToken(token_name).into();
        ctx.err(error);
        None
    })
}
