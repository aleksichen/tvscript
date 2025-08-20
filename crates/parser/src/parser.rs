use std::cell::RefCell;

use lexer::lexer::LexedToken;
use lexer::lexer::Token;
use lexer::lexer::TvLexer as Lexer;
use lexer::span::Span;

use crate::ast::Ast;
use crate::ast::AstIndex;
use crate::core::ParserCore;
use crate::core::ParserCoreBuilder;
use crate::error::Error;
use crate::error::Result;
use crate::node::AstVec;
use crate::node::Node;
use crate::pratt::create_pratt_parser;
use crate::pratt::Expr;
use crate::pratt::PrattParser;

// 
pub struct Parser<'source> {
    core: ParserCore<'source>,
}

impl<'source> Parser <'source>{
    pub fn new (source: &'source str) -> Self {
        let core = ParserCoreBuilder::build(source);
        Parser { core }
    }

    pub fn parse_program(&mut self) -> Result<AstIndex> {
        todo!()
    }

    pub fn parse_statement(&mut self) -> Result<Option<AstIndex>> {
        todo!()
    }

    pub fn parse_expression(&mut self) -> Result<Option<AstIndex>> {
        // 按需创建临时的 PrattParser
        todo!()
    }
}   
