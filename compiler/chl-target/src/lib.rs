#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum CodeModel {
    #[default]
    Default,
    Small,
    Kernel,
    Medium,
    Large,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum RelocModel {
    #[default]
    Default,
    Static,
    Pic,
    DynamicNoPic,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct CodegenOptions {
    pub freestanding: bool,
    pub no_red_zone: bool,
    pub code_model: CodeModel,
    pub reloc_model: RelocModel,
    pub target_features: String,
}

impl CodegenOptions {
    pub const fn new() -> Self {
        Self {
            freestanding: false,
            no_red_zone: false,
            code_model: CodeModel::Default,
            reloc_model: RelocModel::Default,
            target_features: String::new(),
        }
    }

    pub fn sse_enabled(&self) -> bool {
        let mut enabled = true;
        for feature in self
            .target_features
            .split(',')
            .map(str::trim)
            .filter(|feature| !feature.is_empty())
        {
            match feature {
                "-sse" | "-sse2" => enabled = false,
                "+sse" | "+sse2" => enabled = true,
                _ => {}
            }
        }
        enabled
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ArchitectureConfig {
    pointer_size: usize,
    pointer_alignment: usize,
    pub codegen: CodegenOptions,
}

impl ArchitectureConfig {
    pub const fn new(pointer_size: usize, pointer_alignment: usize) -> Self {
        assert!(matches!(pointer_size, 1 | 2 | 4 | 8 | 16));
        assert!(pointer_alignment.is_power_of_two());
        assert!(pointer_alignment <= u8::MAX as usize);

        Self {
            pointer_size,
            pointer_alignment,
            codegen: CodegenOptions::new(),
        }
    }

    pub const fn native() -> ArchitectureConfig {
        Self {
            pointer_size: std::mem::size_of::<*const ()>(),
            pointer_alignment: std::mem::align_of::<*const ()>(),
            codegen: CodegenOptions::new(),
        }
    }

    pub fn with_codegen(mut self, codegen: CodegenOptions) -> Self {
        self.codegen = codegen;
        self
    }

    pub const fn pointer_size(&self) -> usize {
        self.pointer_size
    }

    pub const fn pointer_alignment(&self) -> usize {
        self.pointer_alignment
    }
}
