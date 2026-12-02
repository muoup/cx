use chl_lsp_data::LspDatabase;
use chl_target::ArchitectureConfig;

#[derive(Debug, Clone, Copy)]
pub struct HMIRSettings<'lsp> {
    architecture: ArchitectureConfig,
    require_explicit_return: bool,
    assertions: bool,
    c_interface: bool,
    lsp_data: Option<&'lsp LspDatabase>,
}

impl<'lsp> HMIRSettings<'lsp> {
    pub fn new(architecture: ArchitectureConfig) -> Self {
        Self {
            architecture,
            require_explicit_return: true,
            assertions: true,
            c_interface: false,
            lsp_data: None,
        }
    }

    pub fn with_lsp_data(mut self, lsp_data: Option<&'lsp LspDatabase>) -> Self {
        self.lsp_data = lsp_data;
        self
    }

    pub fn lsp_data(&self) -> Option<&'lsp LspDatabase> {
        self.lsp_data
    }

    pub fn with_c_interface(mut self, enabled: bool) -> Self {
        self.c_interface = enabled;
        self
    }

    pub fn c_interface(&self) -> bool {
        self.c_interface
    }

    pub fn with_explicit_return(mut self, required: bool) -> Self {
        self.require_explicit_return = required;
        self
    }

    pub fn with_assertions(mut self, enabled: bool) -> Self {
        self.assertions = enabled;
        self
    }

    pub fn architecture(&self) -> &ArchitectureConfig {
        &self.architecture
    }

    pub fn require_explicit_return(&self) -> bool {
        self.require_explicit_return
    }

    pub fn assertions(&self) -> bool {
        self.assertions
    }
}
