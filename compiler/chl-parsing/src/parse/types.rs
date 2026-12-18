use crate::parse::{
    ParserData,
    expressions::{parse_argument, parse_expr},
};
use crate::{assert_token_matches, log::parse_point_error, peek_kind, try_next};
use chl_hir::ast::expression::HIRExpression;
use chl_hir::ast::types::{DeclaredContextuality, HIRAlignment};
use chl_hir::ast::{
    modifiers::{HIR_CONST, HIR_RESTRICT, HIR_VOLATILE, HIRTypeQualifiers, LinkageMode},
    types::{HIRType, HIRTypeKind, HIRTypeLookup},
};
use chl_hir::intrinsic_types::is_intrinsic_type;
use chl_log::CHLResult;
use chl_log::catalogue::parse::*;
use chl_namespace::module::QualifiedName;
use chl_tokens::token::{AttributeType, SpecifierType, TokenKind};
use chl_tokens::{identifier, intrinsic, keyword, operator, punctuator, specifier, TokenIter};

use crate::parse::{parse_intrinsic, parser::LocalName, try_parse_qualified_name};
use declarator::pointer_modifier;

pub(super) enum TypePosition {
    Statement,
    Expression,
    AsTarget,
    Cast,
}

pub(super) fn qualified_type(data: &ParserData) -> bool {
    !data.c_mode
        && matches!(
            data.tokens
                .slice
                .get(data.tokens.index + 1)
                .map(|token| &token.kind),
            Some(keyword!(Type) | operator!(Caret))
        )
}

pub(super) fn starts_type(data: &mut ParserData, position: TypePosition) -> CHLResult<bool> {
    let Some(token) = data.tokens.peek() else {
        return Ok(false);
    };

    Ok(match &token.kind {
        intrinsic!() | specifier!() | keyword!(Struct, Union, Enum, Register, Alignas) => true,

        TokenKind::Attribute(_) => matches!(position, TypePosition::Statement),

        keyword!(Type, Fn) => true,
        TokenKind::CompilerIdentifier(name) if !data.c_mode && !data.in_include() => {
            matches!(name.as_str(), "strong" | "type" | "section")
        }
        operator!(Plus) | operator!(Minus) => qualified_type(data),
        operator!(Caret) => !data.c_mode,

        identifier!() => {
            let start = data.tokens.index;
            let name = try_parse_qualified_name(&mut data.tokens);
            let end = std::mem::replace(&mut data.tokens.index, start);
            let name = name?.expect("an identifier starts a qualified name");
            let suffix = &data.tokens.slice[end..];
            let following = suffix.first().map(|token| &token.kind);
            let native = !data.c_mode && !data.in_include();
            let pointer = pointer_modifier(suffix, native).is_some();

            if matches!(
                following,
                Some(TokenKind::Assignment(_) | operator!(Access) | operator!(Arrow))
            ) {
                return Ok(false);
            }
            if type_application_before_declarator(data, end) {
                return Ok(true);
            }
            if let Some(kind) = data.local_name(&name) {
                return Ok(match kind {
                    LocalName::Type => true,
                    LocalName::Value => false,
                    LocalName::Inferred => {
                        let mut tail = suffix;
                        while let Some(token) = tail.first() {
                            if let Some((_, consumed)) = pointer_modifier(tail, native) {
                                tail = &tail[consumed..];
                            } else if matches!(token.kind, operator!(Ampersand) | specifier!()) {
                                tail = &tail[1..];
                            } else {
                                break;
                            }
                        }
                        let mut tail = tail.iter();
                        let next = tail.next().map(|token| &token.kind);
                        let indirect = pointer || matches!(following, Some(operator!(Ampersand)));
                        match position {
                            TypePosition::Statement => matches!(next, Some(identifier!())),
                            TypePosition::Expression => {
                                indirect
                                    && matches!(
                                        next,
                                        Some(
                                            punctuator!(CloseParen)
                                                | punctuator!(CloseBracket)
                                                | operator!(Comma)
                                        )
                                    )
                            }
                            TypePosition::AsTarget => indirect,
                            TypePosition::Cast => {
                                matches!(next, Some(punctuator!(CloseParen)))
                                    && (indirect
                                        || matches!(
                                            tail.next().map(|token| &token.kind),
                                            Some(
                                                identifier!()
                                                    | TokenKind::IntLiteral(_)
                                                    | TokenKind::FloatLiteral(_)
                                                    | TokenKind::StringLiteral(_)
                                                    | TokenKind::CompilerIdentifier(_)
                                                    | punctuator!(OpenBrace)
                                            )
                                        ))
                            }
                        }
                    }
                });
            }
            if name
                .root_name_ref()
                .is_some_and(|root| (native || root.as_str() != "str") && is_intrinsic_type(root.as_str()))
            {
                return Ok(true);
            }
            if data.is_generator(&name)? {
                let scoped = matches!(position, TypePosition::Statement)
                    && matches!(
                        application_suffix(&data.tokens, end),
                        Some(operator!(ScopeRes))
                    );
                if matches!(following, Some(punctuator!(OpenParen))) {
                    return Ok(!scoped);
                }
                let declarator =
                    pointer || matches!(following, Some(specifier!() | operator!(Ampersand)));
                match position {
                    TypePosition::Statement => {
                        declarator || matches!(following, Some(identifier!()))
                    }
                    TypePosition::Cast => match following {
                        Some(punctuator!(CloseParen)) => !matches!(
                            data.tokens.slice.get(end + 1).map(|token| &token.kind),
                            Some(punctuator!(OpenParen))
                        ),
                        _ => declarator,
                    },
                    TypePosition::Expression | TypePosition::AsTarget => false,
                }
            } else {
                data.is_module_type(&name)?
            }
        }

        _ => false,
    })
}

fn type_application_before_declarator(data: &ParserData, end: usize) -> bool {
    !data.c_mode && matches!(application_suffix(&data.tokens, end), Some(identifier!()))
}

fn is_type_application(data: &ParserData, name: &QualifiedName) -> CHLResult<bool> {
    if data.is_generator(name)? {
        return Ok(true);
    }
    if !type_application_before_declarator(data, data.tokens.index) {
        return Ok(false);
    }
    match data.local_name(name) {
        Some(kind) => Ok(kind == LocalName::Value),
        None => Ok(!data.is_module_type(name)?),
    }
}

pub(super) fn application_suffix<'a>(tokens: &TokenIter<'a>, open: usize) -> Option<&'a TokenKind> {
    if !matches!(tokens.slice.get(open)?.kind, punctuator!(OpenParen)) {
        return None;
    }
    let mut depth = 0usize;
    for (index, token) in tokens.slice.iter().enumerate().skip(open) {
        match &token.kind {
            punctuator!(OpenParen) => depth += 1,
            punctuator!(CloseParen) => {
                depth -= 1;
                if depth == 0 {
                    return tokens.slice.get(index + 1).map(|token| &token.kind);
                }
            }
            _ => {}
        }
    }
    None
}

fn parse_specifier(tokens: &mut TokenIter) -> HIRTypeQualifiers {
    let mut spec_acc: HIRTypeQualifiers = 0;
    loop {
        match tokens.peek().map(|token| &token.kind) {
            Some(TokenKind::Specifier(SpecifierType::Const)) => spec_acc |= HIR_CONST,
            Some(TokenKind::Specifier(SpecifierType::Volatile)) => spec_acc |= HIR_VOLATILE,
            Some(TokenKind::Specifier(SpecifierType::Restrict)) => spec_acc |= HIR_RESTRICT,
            _ => break,
        }
        tokens.next();
    }
    spec_acc
}

#[derive(Clone, Default)]
pub(crate) struct ParsedSpecifiers {
    pub(crate) qualifiers: HIRTypeQualifiers,
    pub(crate) linkage: LinkageMode,
    pub(crate) noreturn: bool,
    pub(crate) thread_local: bool,
    pub(crate) packed: bool,
    pub(crate) section: Option<String>,
    pub(crate) alignments: Vec<HIRAlignment>,
}

pub(crate) fn parse_alignas(data: &mut ParserData) -> CHLResult<HIRAlignment> {
    assert_token_matches!(data.tokens, keyword!(Alignas), "'alignas'");
    assert_token_matches!(data.tokens, punctuator!(OpenParen), "'('");
    let alignment = if starts_type(data, TypePosition::Expression)? {
        HIRAlignment::Type(Box::new(parse_abstract_type(data, TagScope::Value)?))
    } else {
        HIRAlignment::Expr(Box::new(parse_expr(data)?))
    };
    assert_token_matches!(data.tokens, punctuator!(CloseParen), "')'");
    Ok(alignment)
}

pub(crate) fn parse_section_attr(data: &mut ParserData) -> CHLResult<Option<String>> {
    match data.tokens.peek().map(|token| &token.kind) {
        Some(TokenKind::Attribute(AttributeType::Section(name))) => {
            let name = name.clone();
            data.tokens.next();
            Ok(Some(name))
        }
        Some(TokenKind::CompilerIdentifier(attr))
            if attr == "section" && !data.c_mode && !data.in_include() =>
        {
            data.tokens.next();
            assert_token_matches!(data.tokens, punctuator!(OpenParen), "'('");
            assert_token_matches!(
                data.tokens,
                TokenKind::StringLiteral(name),
                "a section name string literal"
            );
            let name = name.clone();
            assert_token_matches!(data.tokens, punctuator!(CloseParen), "')'");
            Ok(Some(name))
        }
        _ => Ok(None),
    }
}

#[derive(Default)]
pub(crate) struct TrailingDeclAttrs {
    pub(crate) noreturn: bool,
    pub(crate) packed: bool,
    pub(crate) section: Option<String>,
    pub(crate) alignments: Vec<HIRAlignment>,
}

pub(crate) fn parse_trailing_decl_attrs(data: &mut ParserData) -> CHLResult<TrailingDeclAttrs> {
    let mut attrs = TrailingDeclAttrs::default();
    loop {
        if try_next!(data.tokens, TokenKind::Attribute(AttributeType::Noreturn)) {
            attrs.noreturn = true;
            continue;
        }
        if try_next!(data.tokens, TokenKind::Attribute(AttributeType::Packed)) {
            attrs.packed = true;
            continue;
        }
        if let Some(name) = parse_section_attr(data)? {
            attrs.section = Some(name);
            continue;
        }
        if peek_kind!(data.tokens, keyword!(Alignas)) {
            attrs.alignments.push(parse_alignas(data)?);
            continue;
        }
        break;
    }
    Ok(attrs)
}

pub(crate) fn apply_packed(ty: &mut HIRType) {
    match &mut ty.kind {
        HIRTypeKind::Structured { attributes, .. }
        | HIRTypeKind::Union { attributes, .. }
        | HIRTypeKind::TaggedUnion { attributes, .. } => attributes.packed = true,
        HIRTypeKind::Aligned { inner, .. } => apply_packed(inner),
        _ => {}
    }
}

pub(crate) fn apply_alignments(mut ty: HIRType, alignments: &[HIRAlignment]) -> HIRType {
    for alignment in alignments {
        let range = ty.range.clone();
        ty = HIRTypeKind::Aligned {
            inner: Box::new(ty),
            alignment: alignment.clone(),
        }
        .to_type()
        .with_range(range);
    }
    ty
}

fn parse_decl_specifiers(data: &mut ParserData) -> CHLResult<ParsedSpecifiers> {
    let mut specifiers = ParsedSpecifiers::default();

    loop {
        match data.tokens.peek().map(|token| &token.kind) {
            Some(TokenKind::Specifier(spec)) => {
                match spec {
                    SpecifierType::Const => specifiers.qualifiers |= HIR_CONST,
                    SpecifierType::Volatile => specifiers.qualifiers |= HIR_VOLATILE,
                    SpecifierType::Restrict => specifiers.qualifiers |= HIR_RESTRICT,
                    SpecifierType::Extern => specifiers.linkage = LinkageMode::Extern,
                    SpecifierType::Static => specifiers.linkage = LinkageMode::Static,
                    SpecifierType::ThreadLocal => specifiers.thread_local = true,
                    SpecifierType::Inline => {}
                    SpecifierType::Public | SpecifierType::Private => break,
                }
                data.tokens.next();
            }
            Some(TokenKind::Attribute(AttributeType::Noreturn)) => {
                specifiers.noreturn = true;
                data.tokens.next();
            }
            Some(TokenKind::Attribute(AttributeType::Packed)) => {
                specifiers.packed = true;
                data.tokens.next();
            }
            Some(TokenKind::Attribute(AttributeType::Section(_))) => {
                specifiers.section = parse_section_attr(data)?;
            }
            Some(TokenKind::CompilerIdentifier(attr))
                if attr == "section" && !data.c_mode && !data.in_include() =>
            {
                specifiers.section = parse_section_attr(data)?;
            }
            Some(keyword!(Alignas)) => {
                specifiers.alignments.push(parse_alignas(data)?);
            }
            _ => break,
        }
    }
    Ok(specifiers)
}

fn parse_type_base(data: &mut ParserData, scope: TagScope) -> CHLResult<HIRType> {
    let Some(next_token) = data.tokens.peek() else {
        return parse_point_error(&data.tokens, &UNEXPECTED_END, Some("type".into()));
    };

    match &next_token.kind {
        identifier!() => {
            let Some(name) = try_parse_qualified_name(&mut data.tokens)? else {
                unreachable!();
            };

            let args = if peek_kind!(data.tokens, punctuator!(OpenParen))
                && is_type_application(data, &name)?
            {
                Some(parse_args(data)?)
            } else {
                None
            };

            Ok(HIRTypeKind::Identifier {
                name,
                lookup: HIRTypeLookup::Standard,
                args,
            }
            .to_type())
        }

        intrinsic!(Auto) if !data.c_mode => {
            data.tokens.next();
            Ok(HIRTypeKind::Auto.to_type())
        }

        keyword!(Type) => {
            data.tokens.next();
            Ok(HIRTypeKind::Universe(DeclaredContextuality::Implicit).to_type())
        }

        TokenKind::CompilerIdentifier(name)
            if name == "strong" && !data.c_mode && !data.in_include() =>
        {
            data.tokens.next();
            Ok(HIRTypeKind::Strong(Box::new(parse_abstract_type(data, scope)?)).to_type())
        }

        TokenKind::CompilerIdentifier(name)
            if name == "type" && !data.c_mode && !data.in_include() =>
        {
            data.tokens.next();
            assert_token_matches!(data.tokens, punctuator!(OpenParen), "'(' after '@type'");
            data.change_comma_mode(false);
            let expr = parse_expr(data);
            data.pop_comma_mode();
            let expr = expr?;
            assert_token_matches!(data.tokens, punctuator!(CloseParen), "')'");
            Ok(HIRTypeKind::Computed(Box::new(expr)).to_type())
        }

        intrinsic!() => Ok(HIRTypeKind::Identifier {
            name: QualifiedName::new_raw(parse_intrinsic(&mut data.tokens)?),
            lookup: HIRTypeLookup::Standard,
            args: None,
        }
        .to_type()),

        keyword!(Struct, Enum, Union) => parse_tag(data, scope),

        _ => parse_point_error(&data.tokens, &EXPECTED_SYNTAX, ("a type".into(), None)),
    }
}

// The parenthesized arguments of a call or of a generator, 'opt(int)'
pub(crate) fn parse_args(data: &mut ParserData) -> CHLResult<Vec<HIRExpression>> {
    fn arguments(data: &mut ParserData) -> CHLResult<Vec<HIRExpression>> {
        let mut args = Vec::new();

        while !try_next!(data.tokens, punctuator!(CloseParen)) {
            args.push(parse_argument(data)?);

            if !try_next!(data.tokens, operator!(Comma)) {
                assert_token_matches!(data.tokens, punctuator!(CloseParen), "')'");
                break;
            }
        }

        Ok(args)
    }

    assert_token_matches!(data.tokens, punctuator!(OpenParen), "'('");
    data.change_comma_mode(false);
    let args = arguments(data);
    data.pop_comma_mode();
    args
}

mod declarator;
pub(crate) use declarator::{
    parse_abstract_type, parse_declaration_head, parse_declarator, parse_typed_declarator,
    parse_typedef_declarator, parse_variable_initializer, DeclaratorKind,
};

mod tags;
use tags::parse_tag;
pub(crate) use tags::TagScope;
