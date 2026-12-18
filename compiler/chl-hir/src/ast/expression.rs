use crate::ast::types::DeclaredContextuality;
use chl_namespace::module::QualifiedName;
use chl_tokens::TokenRange;
use chl_tokens::token::{FloatSuffix, IntegerBase, IntegerSuffix};
use chl_util::{identifier::CHLIdent, unsafe_float::FloatWrapper};
use speedy::{Readable, Writable};

use crate::ast::{
    modifiers::LinkageMode,
    pattern::HIRPattern,
    types::{HIRType, PointerKind},
};

#[derive(Debug, PartialEq, Eq, Hash)]
pub struct HIRExpression {
    pub kind: HIRExprKind,
    pub range: TokenRange,
}

impl Clone for HIRExpression {
    fn clone(&self) -> Self {
        HIRExpression {
            kind: self.kind.clone(),
            range: self.range.clone(),
        }
    }
}

impl Default for HIRExpression {
    fn default() -> Self {
        HIRExpression {
            kind: HIRExprKind::Taken,
            range: TokenRange::internal(),
        }
    }
}

impl HIRExpression {
    pub fn token_range(&self) -> &TokenRange {
        &self.range
    }
}

/// One step from an aggregate to a subobject of it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum HIRMemberDesignator {
    Field(CHLIdent),
    Index(Box<HIRExpression>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum HIRExprKind {
    Taken,
    Void,

    Identifier {
        name: QualifiedName,
    },
    // A type written where a value is expected, such as a comptime argument
    Type(HIRType),
    // '_', a comptime argument left for the compiler to fill in
    Hole,
    HoleBinding(CHLIdent),
    // 'base::member' where the base is computed, 'opt(int)::some'
    ScopeAccess {
        base: Box<HIRExpression>,
        member: CHLIdent,
    },

    IntLiteral {
        magnitude: u64,
        base: IntegerBase,
        suffix: IntegerSuffix,
    },
    BoolLiteral(bool),
    FloatLiteral {
        val: FloatWrapper,
        suffix: FloatSuffix,
    },
    StringLiteral {
        val: String,
        c_mode: bool,
    },

    If {
        condition: Box<HIRExpression>,
        then_branch: Box<HIRExpression>,
        else_branch: Option<Box<HIRExpression>>,
    },
    Ternary {
        condition: Box<HIRExpression>,
        then_branch: Box<HIRExpression>,
        else_branch: Box<HIRExpression>,
    },
    While {
        condition: Box<HIRExpression>,
        body: Box<HIRExpression>,
        pre_eval: bool,
    },
    For {
        init: Box<HIRExpression>,
        condition: Option<Box<HIRExpression>>,
        increment: Box<HIRExpression>,
        body: Box<HIRExpression>,
    },

    Match {
        condition: Box<HIRExpression>,
        arms: Vec<(HIRPattern, HIRExpression)>,
    },

    Switch {
        condition: Box<HIRExpression>,
        body: Box<HIRExpression>,
    },
    /// A `case` label, or `default` when it has no value.
    Case {
        value: Option<Box<HIRExpression>>,
        statement: Box<HIRExpression>,
    },

    SizeOfExpr {
        expr: Box<HIRExpression>,
    },
    SizeOfType {
        ty: HIRType,
    },
    AlignOfExpr {
        expr: Box<HIRExpression>,
    },
    AlignOfType {
        ty: HIRType,
    },
    /// `__builtin_offsetof(ty, member)`, where `member` leads to a subobject of `ty`.
    OffsetOf {
        ty: HIRType,
        member: Vec<HIRMemberDesignator>,
    },

    VarDeclaration {
        ty: HIRType,
        name: CHLIdent,
        initial_value: Option<Box<HIRExpression>>,
        linkage: LinkageMode,
        section: Option<String>,
    },
    BinOp {
        lhs: Box<HIRExpression>,
        rhs: Box<HIRExpression>,
        op: HIRBinOp,
    },
    Call {
        callee: Box<HIRExpression>,
        args: Vec<HIRExpression>,
    },
    UnOp {
        operand: Box<HIRExpression>,
        operator: HIRUnOp,
    },

    Block {
        exprs: Box<[HIRExpression]>,
        kind: HIRBlockKind,
    },

    Defer {
        expr: Box<HIRExpression>,
    },
    Closure {
        params: Vec<HIRClosureParam>,
        body: Box<HIRExpression>,
    },
    Then,

    Break,
    Continue,
    Goto {
        name: CHLIdent,
    },
    /// `goto *target`, jumping to a label whose address was taken with `&&`.
    IndirectGoto {
        target: Box<HIRExpression>,
    },
    LabelAddress {
        name: CHLIdent,
    },
    Label {
        name: CHLIdent,
        statement: Box<HIRExpression>,
    },

    Return {
        value: Option<Box<HIRExpression>>,
    },
    Yield {
        value: Option<Box<HIRExpression>>,
    },
    Emit {
        qualifier: DeclaredContextuality,
        expr: Box<HIRExpression>,
    },
    Comptime {
        expr: Box<HIRExpression>,
    },

    Unsafe {
        expr: Box<HIRExpression>,
    },
    Unpack {
        expr: Box<HIRExpression>,
        bindings: Vec<HIRUnpackBinding>,
    },
    // '@reify(signature, value)': the function of that signature whose body is the staged value
    Reify {
        signature: Box<HIRExpression>,
        value: Box<HIRExpression>,
    },
    // '@family.name(args)': a native operation whose arguments are used as they are
    Intrinsic {
        path: CHLIdent,
        args: Vec<HIRExpression>,
    },
    // '.name = value' among the arguments of a call
    NamedArgument {
        name: CHLIdent,
        value: Box<HIRExpression>,
    },

    InitializerList {
        indices: Vec<HIRInitIndex>,
    },

    VaArg {
        list: Box<HIRExpression>,
        ty: HIRType,
    },
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct HIRClosureParam {
    pub name: CHLIdent,
    pub ty: HIRType,
    pub range: TokenRange,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HIRBlockKind {
    Sequence,
    Statement,
    Expression,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum HIRUnOp {
    Dereference,
    AddressOf(PointerKind),
    Negative,
    BNot,
    LNot,

    Move,

    ExplicitCast(HIRType),
    Is(Box<HIRPattern>),

    PreIncrement(i8),
    PostIncrement(i8),

    Escape,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Readable, Writable)]
pub enum HIRBinOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Modulus,
    Less,
    Greater,
    LessEqual,
    GreaterEqual,
    Equal,
    NotEqual,

    LAnd,
    LOr,
    BitAnd,
    BitOr,
    BitXor,
    LShift,
    RShift,

    Comma,
    // A parenthesised comma expression, kept apart from `Comma` so that it stays one call argument.
    GroupedComma,

    Assign(Option<Box<HIRBinOp>>),

    Access { indirect: bool },
    MethodCall,
    ArrayIndex,
    // The piped value becomes the argument at this index
    Pipe { index: u32, emit: Option<DeclaredContextuality> },
    BackwardPipe,
    As,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct HIRInitIndex {
    pub name: Option<String>,
    pub value: HIRExpression,
    pub index: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct HIRUnpackBinding {
    pub field: CHLIdent,
    pub binding: CHLIdent,
}

impl HIRExprKind {
    pub fn into_expr(
        self,
        start_index: usize,
        end_index: usize,
        range: TokenRange,
    ) -> HIRExpression {
        if start_index > end_index {
            return HIRExpression {
                kind: self,
                range: TokenRange::error("Expression range start is after range end"),
            };
        }

        HIRExpression { kind: self, range }
    }

    pub fn block_terminating(&self) -> bool {
        matches!(
            self,
            HIRExprKind::Return { .. }
                | HIRExprKind::Yield { .. }
                | HIRExprKind::Break
                | HIRExprKind::Continue
                | HIRExprKind::Taken
        )
    }
}
