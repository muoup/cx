use chl_util::identifier::CHLIdent;
use std::fmt::{Debug, Display, Formatter, Result};

use crate::ast::{
    HIR, HIRDefinition, HIRStmt,
    expression::{
        HIRBinOp, HIRBlockKind, HIRExprKind, HIRExpression, HIRInitIndex, HIRMemberDesignator,
    },
    function::{HIRFunctionBody, HIRFunctionKind, HIRFunctionPrototype},
    global_var::{HIREnumVariant, HIRGlobalVariable},
    pattern::{HIRBindingMode, HIRPattern},
    types::{HIRAggregateAttributes, HIRField, HIRMoveSemantics, HIRType, HIRTypeKind},
};

// Helper struct for indented formatting of CHLExpr
struct HIRExprFormatter<'a> {
    expr: &'a HIRExpression,
    depth: usize,
}

impl<'a> HIRExprFormatter<'a> {
    fn new(expr: &'a HIRExpression, depth: usize) -> Self {
        Self { expr, depth }
    }

    fn indent(&self, f: &mut Formatter<'_>) -> Result {
        for _ in 0..self.depth {
            write!(f, "  ")?;
        }
        Ok(())
    }

    fn indent_plus_one(&self, f: &mut Formatter<'_>) -> Result {
        for _ in 0..(self.depth + 1) {
            write!(f, "  ")?;
        }
        Ok(())
    }
}

impl Display for HIR {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        writeln!(
            f,
            "HIR for file: {}",
            self.module_path
                .as_path()
                .to_str()
                .unwrap_or("Cannot print file path")
        )?;

        for def in self.definition_stmts.iter() {
            writeln!(f, "{}", def)?;
        }

        Ok(())
    }
}

impl Display for HIREnumVariant {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(value) = &self.value {
            write!(f, "{} = {}", self.name, value)
        } else {
            write!(f, "{}", self.name)
        }
    }
}

impl Display for HIRGlobalVariable {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            HIRGlobalVariable::EnumDefinition(variant) => variant.fmt(f),

            HIRGlobalVariable::Standard {
                ty,
                is_mutable,
                initializer,
                ..
            } => {
                write!(
                    f,
                    "global variable {} {}",
                    if *is_mutable { "mut" } else { "const" },
                    ty
                )?;

                if let Some(initializer) = initializer {
                    write!(f, " = {}", initializer)?;
                }

                Ok(())
            }
        }
    }
}

impl Display for HIRDefinition {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if self.overwrite {
            write!(f, "@overwrite ")?;
        }
        Display::fmt(&self.stmt, f)
    }
}

impl Display for HIRFunctionBody {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            Self::Block { statements, .. } => {
                writeln!(f, "Function Body {{")?;
                for statement in statements.iter() {
                    HIRExprFormatter::new(statement, 1).fmt(f)?;
                }
                writeln!(f, "}}")
            }
            Self::Expression(expression) => {
                writeln!(f, "Function Expression Body =>")?;
                HIRExprFormatter::new(expression, 1).fmt(f)
            }
            Self::TypeAlias(ty) => write!(f, "Transparent Type Body = {ty}"),
        }
    }
}

impl Display for HIRStmt {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            HIRStmt::TypeDefinition {
                name,
                visibility,
                ty,
                ..
            } => {
                write!(f, "{visibility:?} ")?;

                match name {
                    Some(name) => write!(f, "type {name} = {ty};"),
                    None => write!(f, "type {ty};"),
                }
            }

            HIRStmt::FunctionDefinition {
                prototype,
                visibility,
                body,
            } => {
                write!(f, "{visibility:?} ")?;
                if prototype.comptime {
                    write!(f, "comptime ")?;
                }
                write!(f, "fn {prototype}")?;
                if let Some(body) = body {
                    write!(f, " {body}")
                } else {
                    write!(f, ";")
                }
            }

            HIRStmt::GlobalVariableDefinition {
                visibility,
                variable,
            } => write!(f, "{visibility:?} {variable};"),
        }
    }
}

impl Display for HIRExpression {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        HIRExprFormatter::new(self, 0).fmt(f)
    }
}

impl<'a> Display for HIRExprFormatter<'a> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        self.indent(f)?;
        match &self.expr.kind {
            HIRExprKind::Taken => writeln!(f, "Taken"),
            HIRExprKind::Block {
                exprs,
                kind,
            } => {
                writeln!(
                    f,
                    "{} {{",
                    match kind {
                        HIRBlockKind::Sequence => "Sequence",
                        HIRBlockKind::Statement => "Statement Block",
                        HIRBlockKind::Expression => "Expression Block",
                    }
                )?;
                for stmt in exprs.iter() {
                    HIRExprFormatter::new(stmt, self.depth + 1).fmt(f)?;
                }
                self.indent(f)?;
                writeln!(f, "}}")
            }
            HIRExprKind::Defer { expr } => {
                writeln!(f, "Defer")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::Closure { params, body } => {
                writeln!(
                    f,
                    "Closure |{}|",
                    params
                        .iter()
                        .map(|param| format!("{} {}", param.ty, param.name))
                        .collect::<Vec<_>>()
                        .join(", ")
                )?;
                HIRExprFormatter::new(body, self.depth + 1).fmt(f)
            }
            HIRExprKind::Then => writeln!(f, "Then"),
            HIRExprKind::Identifier { name } => writeln!(f, "Identifier {}", name),
            HIRExprKind::Type(ty) => writeln!(f, "Type {ty}"),
            HIRExprKind::Hole => writeln!(f, "Hole"),
            HIRExprKind::HoleBinding(name) => writeln!(f, "HoleBinding {name}"),
            HIRExprKind::ScopeAccess { base, member } => {
                writeln!(f, "ScopeAccess {member}")?;
                HIRExprFormatter::new(base, self.depth + 1).fmt(f)
            }
            HIRExprKind::VarDeclaration {
                name,
                ty,
                initial_value,
                ..
            } => {
                writeln!(f, "VarDeclaration {name}: {ty}")?;

                self.indent_plus_one(f)?;

                if let Some(init) = initial_value {
                    writeln!(f, "InitialValue:")?;
                    HIRExprFormatter::new(init, self.depth + 2).fmt(f)?;
                } else {
                    writeln!(f, "No initial value")?;
                }

                Ok(())
            }
            HIRExprKind::IntLiteral { magnitude, .. } => {
                writeln!(f, "IntLiteral {}", magnitude)
            }
            HIRExprKind::BoolLiteral(value) => writeln!(f, "BoolLiteral {}", value),
            HIRExprKind::FloatLiteral { val, .. } => writeln!(f, "FloatLiteral {}", val),
            HIRExprKind::StringLiteral { val, .. } => {
                writeln!(f, "StringLiteral \"{}\"", val.escape_default())
            }
            HIRExprKind::Return { value } => {
                writeln!(f, "Return")?;
                if let Some(value) = value {
                    HIRExprFormatter::new(value, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::Yield { value } => {
                writeln!(f, "Yield")?;
                if let Some(value) = value {
                    HIRExprFormatter::new(value, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::Emit { expr, qualifier } => {
                writeln!(f, "{qualifier}Emit")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::Comptime { expr } => {
                writeln!(f, "Comptime")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::BinOp { lhs, rhs, op } => {
                writeln!(f, "BinOp {:?}", op)?;
                HIRExprFormatter::new(lhs, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(rhs, self.depth + 1).fmt(f)?;
                Ok(())
            }
            HIRExprKind::Unpack { expr, bindings } => {
                writeln!(f, "Unpack")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)?;
                for binding in bindings {
                    self.indent_plus_one(f)?;
                    writeln!(f, "{}: {}", binding.field, binding.binding)?;
                }
                Ok(())
            }
            HIRExprKind::InitializerList { indices } => {
                writeln!(f, "InitializerList")?;
                for index in indices {
                    HIRInitIndexFormatter::new(index, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::UnOp { operator, operand } => {
                writeln!(f, "UnOp {:?}", operator)?;
                HIRExprFormatter::new(operand, self.depth + 1).fmt(f)
            }
            HIRExprKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                writeln!(f, "If")?;
                HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(then_branch, self.depth + 1).fmt(f)?;
                if let Some(else_branch) = else_branch {
                    HIRExprFormatter::new(else_branch, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::Ternary {
                condition,
                then_branch,
                else_branch,
            } => {
                writeln!(f, "Ternary")?;
                HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(then_branch, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(else_branch, self.depth + 1).fmt(f)?;
                Ok(())
            }
            HIRExprKind::For {
                init,
                condition,
                increment,
                body,
            } => {
                writeln!(f, "For")?;
                HIRExprFormatter::new(init, self.depth + 1).fmt(f)?;
                if let Some(condition) = condition {
                    HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                }
                HIRExprFormatter::new(increment, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(body, self.depth + 1).fmt(f)?;
                Ok(())
            }
            HIRExprKind::While {
                condition, body, ..
            } => {
                writeln!(f, "While")?;
                HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(body, self.depth + 1).fmt(f)?;
                Ok(())
            }

            HIRExprKind::Unsafe { expr } => {
                writeln!(f, "Unsafe")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::Reify { signature, value } => {
                writeln!(f, "Reify")?;
                HIRExprFormatter::new(signature, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(value, self.depth + 1).fmt(f)
            }
            HIRExprKind::Intrinsic { path, args } => {
                writeln!(f, "Intrinsic @{path}")?;
                for arg in args {
                    HIRExprFormatter::new(arg, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::NamedArgument { name, value } => {
                writeln!(f, "NamedArgument {name}")?;
                HIRExprFormatter::new(value, self.depth + 1).fmt(f)
            }
            HIRExprKind::SizeOfExpr { expr } => {
                writeln!(f, "SizeOf")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::SizeOfType { ty } => {
                writeln!(f, "SizeOfType ({ty})")
            }
            HIRExprKind::AlignOfExpr { expr } => {
                writeln!(f, "AlignOf")?;
                HIRExprFormatter::new(expr, self.depth + 1).fmt(f)
            }
            HIRExprKind::AlignOfType { ty } => {
                writeln!(f, "AlignOfType ({ty})")
            }
            HIRExprKind::OffsetOf { ty, member } => {
                writeln!(f, "OffsetOf ({ty})")?;
                for designator in member {
                    match designator {
                        HIRMemberDesignator::Field(name) => {
                            self.indent_plus_one(f)?;
                            writeln!(f, ".{name}")?;
                        }
                        HIRMemberDesignator::Index(index) => {
                            HIRExprFormatter::new(index, self.depth + 1).fmt(f)?;
                        }
                    }
                }
                Ok(())
            }
            HIRExprKind::Void => writeln!(f, "Unit"),
            HIRExprKind::Call { callee, args } => {
                writeln!(f, "Call")?;
                HIRExprFormatter::new(callee, self.depth + 1).fmt(f)?;
                for arg in args {
                    HIRExprFormatter::new(arg, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::Match { condition, arms } => {
                writeln!(f, "Match")?;
                HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                for (pattern, arm_expr) in arms {
                    self.indent_plus_one(f)?;
                    writeln!(f, "Pattern: {}", pattern)?;
                    HIRExprFormatter::new(arm_expr, self.depth + 1).fmt(f)?;
                }
                Ok(())
            }
            HIRExprKind::Switch { condition, body } => {
                writeln!(f, "Switch")?;
                HIRExprFormatter::new(condition, self.depth + 1).fmt(f)?;
                HIRExprFormatter::new(body, self.depth + 1).fmt(f)
            }
            HIRExprKind::Case { value, statement } => {
                match value {
                    Some(value) => {
                        writeln!(f, "Case")?;
                        HIRExprFormatter::new(value, self.depth + 1).fmt(f)?;
                    }
                    None => writeln!(f, "Default")?,
                }
                HIRExprFormatter::new(statement, self.depth + 1).fmt(f)
            }
            HIRExprKind::VaArg { list, .. } => {
                writeln!(f, "VaArg")?;
                HIRExprFormatter::new(list, self.depth + 1).fmt(f)
            }
            HIRExprKind::Break => writeln!(f, "Break"),
            HIRExprKind::Continue => writeln!(f, "Continue"),
            HIRExprKind::Goto { name } => writeln!(f, "Goto {name}"),
            HIRExprKind::IndirectGoto { target } => {
                writeln!(f, "IndirectGoto")?;
                HIRExprFormatter::new(target, self.depth + 1).fmt(f)
            }
            HIRExprKind::LabelAddress { name } => writeln!(f, "LabelAddress {name}"),
            HIRExprKind::Label { name, statement } => {
                writeln!(f, "Label {name}")?;
                HIRExprFormatter::new(statement, self.depth + 1).fmt(f)
            }
        }
    }
}

impl Display for HIRBinOp {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            HIRBinOp::Add => write!(f, "+"),
            HIRBinOp::Subtract => write!(f, "-"),
            HIRBinOp::Multiply => write!(f, "*"),
            HIRBinOp::Divide => write!(f, "/"),
            HIRBinOp::Modulus => write!(f, "%"),
            HIRBinOp::Equal => write!(f, "=="),
            HIRBinOp::NotEqual => write!(f, "!="),
            HIRBinOp::Less => write!(f, "<"),
            HIRBinOp::LessEqual => write!(f, "<="),
            HIRBinOp::Greater => write!(f, ">"),
            HIRBinOp::GreaterEqual => write!(f, ">="),
            HIRBinOp::Access { indirect } => f.write_str(if *indirect { "->" } else { "." }),
            HIRBinOp::As => write!(f, "as"),
            HIRBinOp::MethodCall => write!(f, "()"),
            HIRBinOp::ArrayIndex => write!(f, "[]"),
            HIRBinOp::Comma | HIRBinOp::GroupedComma => write!(f, ","),
            HIRBinOp::Assign(add) => {
                if let Some(add) = add {
                    write!(f, "{} =", add)
                } else {
                    write!(f, "=")
                }
            }

            HIRBinOp::LAnd => write!(f, "&&"),
            HIRBinOp::LOr => write!(f, "||"),
            HIRBinOp::BitAnd => write!(f, "&"),
            HIRBinOp::BitOr => write!(f, "|"),
            HIRBinOp::BitXor => write!(f, "^"),
            HIRBinOp::LShift => write!(f, "<<"),
            HIRBinOp::RShift => write!(f, ">>"),
            HIRBinOp::Pipe { index, emit } => {
                write!(f, "|>({index})")?;
                if let Some(qualifier) = emit {
                    write!(f, " {qualifier}emit")?;
                }
                Ok(())
            }
            HIRBinOp::BackwardPipe => write!(f, "<|"),
        }
    }
}

struct HIRInitIndexFormatter<'a> {
    index: &'a HIRInitIndex,
    depth: usize,
}

impl<'a> HIRInitIndexFormatter<'a> {
    fn new(index: &'a HIRInitIndex, depth: usize) -> Self {
        Self { index, depth }
    }

    fn indent(&self, f: &mut Formatter<'_>) -> Result {
        for _ in 0..self.depth {
            write!(f, "  ")?;
        }
        Ok(())
    }
}

impl<'a> Display for HIRInitIndexFormatter<'a> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        self.indent(f)?;
        if let Some(name) = &self.index.name {
            writeln!(f, ".{name} = ")?;
        } else {
            writeln!(f, "[] = ")?;
        }
        HIRExprFormatter::new(&self.index.value, self.depth + 1).fmt(f)?;
        Ok(())
    }
}

impl Display for HIRType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.kind)
    }
}

impl Display for HIRTypeKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            HIRTypeKind::Identifier { name, args, .. } => {
                write!(f, "{name}")?;
                if let Some(args) = args {
                    write!(f, "(<{} comptime arguments>)", args.len())?;
                }
                Ok(())
            }
            HIRTypeKind::Universe(q) => write!(f, "{q}type"),
            HIRTypeKind::Auto => write!(f, "auto"),
            HIRTypeKind::Computed(expr) => write!(f, "@type({expr})"),
            HIRTypeKind::Staged(inner, qualifier) => {
                write!(f, "{qualifier}^{inner}")
            }
            HIRTypeKind::Strong(inner) => write!(f, "@strong {inner}"),
            HIRTypeKind::Aligned { inner, alignment } => match alignment {
                crate::ast::types::HIRAlignment::Expr(_) => write!(f, "alignas(...) {inner}"),
                crate::ast::types::HIRAlignment::Type(ty) => write!(f, "alignas({ty}) {inner}"),
            },
            HIRTypeKind::ScopedTag(_, inner) => write!(f, "{inner}"),
            HIRTypeKind::ExplicitSizedArray(inner, size) => write!(f, "[{inner}; {size}]"),
            HIRTypeKind::ImplicitSizedArray(inner) => write!(f, "[{inner}]"),
            HIRTypeKind::MemoryReference {
                inner_type,
                lifetime,
            } => {
                write!(f, "{inner_type}")?;

                if let Some(lifetime) = lifetime {
                    write!(f, " '{lifetime}&")
                } else {
                    write!(f, "&")
                }
            },
            HIRTypeKind::PointerTo { inner_type, kind } => {
                write!(f, "{}{}", inner_type, kind.spelling())
            }

            HIRTypeKind::Structured {
                name,
                attributes,
                fields,
            } => {
                let fields_str = fields
                    .iter()
                    .map(|field| match field {
                        HIRField::Standard { ty, .. } => format!("{ty}"),
                        HIRField::Bitfield {
                            name,
                            integer_type,
                            width,
                        } => format!(
                            "{}{} : {}",
                            integer_type,
                            name.as_deref()
                                .map(|name| format!(" {name}"))
                                .unwrap_or_default(),
                            width
                        ),
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                write!(
                    f,
                    "struct {}{} {{ {} }}",
                    name.as_ref().map(|n| n.as_str()).unwrap_or("__anonymous__"),
                    aggregate_attributes(attributes),
                    fields_str
                )
            }
            HIRTypeKind::Union {
                name,
                fields,
                attributes,
            } => {
                let fields_str = fields
                    .iter()
                    .map(|field| match field {
                        HIRField::Standard { ty, .. } => format!("{ty}"),
                        HIRField::Bitfield {
                            name,
                            integer_type,
                            width,
                        } => format!(
                            "{}{} : {}",
                            integer_type,
                            name.as_deref()
                                .map(|name| format!(" {name}"))
                                .unwrap_or_default(),
                            width
                        ),
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                write!(
                    f,
                    "union {}{} {{ {} }}",
                    name.as_ref().map(|n| n.as_str()).unwrap_or(""),
                    aggregate_attributes(attributes),
                    fields_str
                )
            }
            HIRTypeKind::TaggedUnion {
                name,
                attributes,
                variants,
            } => {
                let variants_str = variants
                    .iter()
                    .map(|variant| match &variant.payload {
                        Some(ty) => format!("{} :: {ty}", variant.name),
                        None => variant.name.to_string(),
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                write!(
                    f,
                    "union class {}{} {{ {variants_str} }}",
                    name.as_ref().map(|n| n.as_str()).unwrap_or("__anonymous__"),
                    aggregate_attributes(attributes)
                )
            }
            HIRTypeKind::Function { prototype, c_form: true } => write!(f, "Function({prototype})"),
            HIRTypeKind::Function { prototype, c_form: false } => write!(f, "fn({prototype})"),
        }
    }
}

fn aggregate_attributes(attributes: &HIRAggregateAttributes) -> String {
    let mut attrs = Vec::new();
    match attributes.semantics {
        HIRMoveSemantics::POD => {}
        HIRMoveSemantics::Nocopy => attrs.push("@nocopy"),
        HIRMoveSemantics::Nodrop => attrs.push("@nodrop"),
    }
    if attributes.unsafe_move {
        attrs.push("@unsafe_move");
    }
    if attributes.comptime {
        attrs.push("@comptime");
    }
    if attrs.is_empty() {
        String::new()
    } else {
        format!(" : {}", attrs.join(", "))
    }
}

impl Display for HIRFunctionPrototype {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut params = Vec::new();

        params.extend(self.params.iter().map(|param| {
            let default = match &param.default {
                Some(HIRExpression { kind: HIRExprKind::Hole, .. }) => " = _",
                Some(_) => " = ...",
                None => "",
            };
            format!(
                "{}: {}{default}",
                param.name.as_ref().unwrap_or(&CHLIdent::new("_")),
                param.ty
            )
        }));

        let params_str = params.join(", ");
        let noreturn = if self.noreturn { "noreturn " } else { "" };
        let constexpr = if self.constexpr { "constexpr " } else { "" };
        write!(
            f,
            "{constexpr}{noreturn}{} :: {}({params_str})",
            self.return_type, self.kind
        )
    }
}

impl Display for HIRFunctionKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            HIRFunctionKind::Standard(name) => write!(f, "{name}"),
            HIRFunctionKind::AssociatedFunction { namespace, name } => {
                write!(f, "{namespace}::{name}")
            }
        }
    }
}

impl Display for HIRPattern {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            HIRPattern::Wildcard => write!(f, "_"),
            HIRPattern::Binding { name, mode, .. } => match mode {
                HIRBindingMode::Owned => write!(f, "auto {name}"),
                HIRBindingMode::Reference => write!(f, "auto& {name}"),
                HIRBindingMode::ConstReference => write!(f, "const auto& {name}"),
            },
            HIRPattern::Integer(value) => write!(f, "{value}"),
            HIRPattern::Float(value) => write!(f, "{value}"),
            HIRPattern::Value(_) => write!(f, "<value>"),
            HIRPattern::Variant { name, inner, .. } => {
                write!(f, "{name}(")?;
                if let Some(inner) = inner {
                    write!(f, "{inner}")?;
                }
                write!(f, ")")
            }
        }
    }
}
