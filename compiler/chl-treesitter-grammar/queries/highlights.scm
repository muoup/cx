(comment) @comment
(preprocessor_directive) @keyword
(string_literal) @string
(char_literal) @string
(number_literal) @number
(unit_literal) @constant.builtin
(builtin_type) @type.builtin
(keyword) @keyword
(pointer_kind) @keyword
(compiler_identifier) @keyword
(operator) @operator
(lifetime_modifier) @type.parameter

(type (qualified_name) @type)
((type (qualified_name (identifier) @type.builtin) @_str)
 (#eq? @_str "str"))
(type (templated_name) @type)
(type (type_application (qualified_name) @type))
(struct_definition name: (identifier) @type)
(union_definition name: (identifier) @type)
(enum_definition name: (identifier) @type)
(enum_union_definition name: (identifier) @type)
(typedef_declarator (identifier) @type)
(template_parameter (identifier) @type.parameter)
(function_definition declarator: (function_declarator (callable_name) @function))
(function_declaration (function_declarator (callable_name) @function))
(comptime_function_definition name: (callable_name) @function)
(parameter (declarator (identifier) @variable.parameter))
(parameter (function_type_declarator name: (identifier) @variable.parameter))
(field_declaration (function_type_declarator name: (identifier) @property))
(indexed_pipe) @operator
["comptime" "move"] @keyword
(field_declarator (declarator (identifier) @property))
