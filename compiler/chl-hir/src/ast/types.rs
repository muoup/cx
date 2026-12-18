use chl_namespace::module::QualifiedName;
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::ast::{
    expression::HIRExpression, function::HIRFunctionPrototype, modifiers::HIRTypeQualifiers,
};

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct HIRType {
    pub kind: HIRTypeKind,
    pub specifiers: HIRTypeQualifiers,
    pub range: TokenRange,
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub enum PointerKind {
    Standard,
    NonNull,
    Ref,
}

impl PointerKind {
    pub fn spelling(self) -> &'static str {
        match self {
            Self::Standard => "*",
            Self::NonNull => " nonnull*",
            Self::Ref => " ref*",
        }
    }
}

#[derive(Debug, Hash, Clone, Copy, PartialEq, Eq)]
pub enum HIRTagKind {
    Struct,
    Union,
    Enum,
}

impl HIRTagKind {
    pub fn prefix(self) -> &'static str {
        match self {
            Self::Struct => "struct",
            Self::Union => "union",
            Self::Enum => "enum",
        }
    }
}

#[derive(Debug, Default, Hash, Clone, Copy, PartialEq, Eq)]
pub enum HIRTypeLookup {
    #[default]
    Standard,
    Tag(HIRTagKind),
}

#[derive(Debug, Default, Clone, Hash, PartialEq, Eq)]
pub struct HIRAggregateAttributes {
    pub semantics: HIRMoveSemantics,
    pub copy_traits: Vec<String>,
    pub unsafe_move: bool,
    pub comptime: bool,
    pub packed: bool,
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum HIRAlignment {
    Expr(Box<HIRExpression>),
    Type(Box<HIRType>),
}

#[derive(Debug, Default, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub enum HIRMoveSemantics {
    #[default]
    POD,
    Nocopy,
    Nodrop,
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum HIRField {
    Standard {
        name: String,
        ty: HIRType,
    },
    Bitfield {
        name: Option<String>,
        integer_type: HIRType,
        width: usize,
    },
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct HIRTaggedVariant {
    pub name: CHLIdent,
    pub payload: Option<HIRType>,
    pub range: TokenRange,
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq, speedy::Readable, speedy::Writable)]
pub enum DeclaredContextuality {
    Independent,
    Implicit,
    Contextual,
}

impl std::fmt::Display for DeclaredContextuality {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Independent => "-",
            Self::Implicit => "",
            Self::Contextual => "+",
        })
    }
}

pub const ANONYMOUS_MEMBER_PREFIX: &str = "__anonymous_member_";

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum HIRTypeKind {
    Identifier {
        name: QualifiedName,
        lookup: HIRTypeLookup,
        // Comptime arguments applied to a type generator, 'opt(int)'
        args: Option<Vec<HIRExpression>>,
    },
    // 'type', the type of types
    Universe(DeclaredContextuality),
    Auto,
    Computed(Box<HIRExpression>),
    // '^T', code producing a 'T'
    Staged(Box<HIRType>, DeclaredContextuality),
    Strong(Box<HIRType>),
    Aligned {
        inner: Box<HIRType>,
        alignment: HIRAlignment,
    },
    ScopedTag(HIRTagKind, Box<HIRType>),

    ExplicitSizedArray(Box<HIRType>, Box<HIRExpression>),
    ImplicitSizedArray(Box<HIRType>),

    MemoryReference {
        inner_type: Box<HIRType>,
        lifetime: Option<CHLIdent>,
    },
    PointerTo {
        inner_type: Box<HIRType>,
        kind: PointerKind,
    },

    Structured {
        name: Option<CHLIdent>,
        attributes: HIRAggregateAttributes,
        fields: Vec<HIRField>,
    },
    Union {
        name: Option<CHLIdent>,
        attributes: HIRAggregateAttributes,
        fields: Vec<HIRField>,
    },
    TaggedUnion {
        name: Option<CHLIdent>,
        attributes: HIRAggregateAttributes,
        variants: Vec<HIRTaggedVariant>,
    },

    // 'c_form' is set for C declarator syntax, whose parameters adjust to pointers; 'fn' types do not
    Function {
        prototype: Box<HIRFunctionPrototype>,
        c_form: bool,
    },
}

impl From<&str> for HIRType {
    fn from(value: &str) -> Self {
        HIRType::new(
            0,
            HIRTypeKind::Identifier {
                name: QualifiedName::new_raw(CHLIdent::from(value)),
                lookup: HIRTypeLookup::Standard,
                args: None,
            },
        )
    }
}

impl HIRType {
    pub fn new(specifiers: HIRTypeQualifiers, kind: HIRTypeKind) -> Self {
        Self {
            kind,
            specifiers,
            range: TokenRange::Internal,
        }
    }

    pub fn tag_kind(&self) -> Option<HIRTagKind> {
        match &self.kind {
            HIRTypeKind::Identifier {
                lookup: HIRTypeLookup::Tag(tag),
                ..
            } => Some(*tag),
            _ => None,
        }
    }

    pub fn pointer_to(self, kind: PointerKind, specifier: HIRTypeQualifiers) -> Self {
        let range = self.range.clone();
        let mut ty = Self::new(
            specifier,
            HIRTypeKind::PointerTo {
                inner_type: Box::new(self),
                kind,
            },
        );
        ty.range = range;
        ty
    }

    pub fn add_specifier(mut self, specifier: HIRTypeQualifiers) -> Self {
        self.specifiers |= specifier;
        self
    }

    pub fn with_range(mut self, range: TokenRange) -> Self {
        self.range = range;
        self
    }

    pub fn range(&self) -> &TokenRange {
        &self.range
    }

    pub fn get_name(&self) -> Option<&CHLIdent> {
        match &self.kind {
            HIRTypeKind::Identifier { name, .. } => Some(&name.name),
            HIRTypeKind::TaggedUnion { name, .. }
            | HIRTypeKind::Structured { name, .. }
            | HIRTypeKind::Union { name, .. } => name.as_ref(),

            _ => None,
        }
    }

    pub fn set_name(&mut self, to: CHLIdent) {
        match &mut self.kind {
            HIRTypeKind::Union { name, .. }
            | HIRTypeKind::Structured { name, .. }
            | HIRTypeKind::TaggedUnion { name, .. } => {
                *name = Some(to);
            }

            _ => {}
        }
    }
}

impl HIRTypeKind {
    pub fn to_type(self) -> HIRType {
        HIRType::new(0, self)
    }
}

impl HIRField {
    pub fn standard(name: String, ty: HIRType) -> Self {
        Self::Standard { name, ty }
    }

    pub fn name(&self) -> Option<&str> {
        match self {
            HIRField::Standard { name, .. } => Some(name.as_str()),
            HIRField::Bitfield { name, .. } => name.as_deref(),
        }
    }

    pub fn standard_parts(&self) -> Option<(&String, &HIRType)> {
        match self {
            HIRField::Standard { name, ty } => Some((name, ty)),
            HIRField::Bitfield { .. } => None,
        }
    }
}
