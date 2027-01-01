; From Zed's Scala extension (scalameta/metals-zed 0.2.5, Apache-2.0), with these
; differences: an address is left out of its credit; an end marker is the newer grammar's
; node, and no longer a keyword of its own; and the modifiers and the capture-checking syntax
; which the newer grammar reads are highlighted (the last part of this file).

; CREDITS @stumash

(class_definition
  name: (identifier) @type)

(enum_definition
  name: (identifier) @enum)

(object_definition
  name: (identifier) @type)

(trait_definition
  name: (identifier) @type)

(full_enum_case
  name: (identifier) @type)

(simple_enum_case
  name: (identifier) @type)

;; variables

(class_parameter
  name: (identifier) @property)

(self_type (identifier) @property)

(interpolation (identifier) @none)
(interpolation (block) @none)

;; types

(type_definition
  name: (type_identifier) @type.definition)

(type_identifier) @type

;; val/var definitions/declarations

(val_definition
  pattern: (identifier) @variable)

(var_definition
  pattern: (identifier) @variable)

(val_declaration
  name: (identifier) @variable)

(var_declaration
  name: (identifier) @variable)

; method definition

(function_declaration
      name: (identifier) @function.method)

(function_definition
      name: (identifier) @function.method)

; imports/exports
((import_declaration
  path: (identifier) @type) (#match? @type "^[A-Z]"))

(import_declaration
  path: (identifier) @namespace)

((stable_identifier (identifier) @type) (#match? @type "^[A-Z]"))

((stable_identifier (identifier) @namespace))

(export_declaration
  path: (identifier) @namespace)
((stable_identifier (identifier) @namespace))

((export_declaration
  path: (identifier) @type) (#match? @type "^[A-Z]"))
((stable_identifier (identifier) @type) (#match? @type "^[A-Z]"))

((namespace_selectors (identifier) @type) (#match? @type "^[A-Z]"))

; method invocation

(call_expression
  function: (identifier) @function)

(call_expression
  function: (operator_identifier) @function)

(call_expression
  function: (field_expression
    field: (identifier) @function.method))

((call_expression
   function: (identifier) @constructor)
 (#match? @constructor "^[A-Z]"))

(generic_function
  function: (identifier) @function)

(interpolated_string_expression
  interpolator: (identifier) @function)

; function definitions

(function_definition
  name: (identifier) @function)

(parameter
  name: (identifier) @parameter)

(binding
  name: (identifier) @parameter)

; method definition

(function_declaration
      name: (identifier) @function)

(function_definition
      name: (identifier) @function)

; expressions

(field_expression field: (identifier) @property)
(field_expression value: (identifier) @type
 (#match? @type "^[A-Z]"))

(infix_expression operator: (identifier) @operator)
(infix_expression operator: (operator_identifier) @operator)
(infix_type operator: (operator_identifier) @operator)
(infix_type operator: (operator_identifier) @operator)

; literals

(boolean_literal) @boolean
(integer_literal) @number
(floating_point_literal) @number

[
  (string)
  (character_literal)
  (interpolated_string_expression)
] @string

(interpolation "$" @punctuation.special)

;; keywords

(opaque_modifier) @keyword.modifier
(infix_modifier) @keyword.modifier
(transparent_modifier) @keyword.modifier
(open_modifier) @keyword.modifier

[
  "case"
  "class"
  "enum"
  "extends"
  "derives"
  "finally"
;; `forSome` existential types not implemented yet
;; `macro` not implemented yet
  "object"
  "override"
  "package"
  "trait"
  "type"
  "val"
  "var"
  "with"
  "given"
  "using"
  "implicit"
  "extension"
  "with"
  "else"
  "if"
  "match"
  "then"
  "do"
  "for"
  "while"
  "yield"
  "try"
  "catch"
  "throw"
] @keyword

[
  "abstract"
  "final"
  "lazy"
  "sealed"
  "private"
  "protected"
] @keyword.modifier

(inline_modifier) @label

(null_literal) @constant

(wildcard) @parameter

(annotation) @attribute

;; special keywords

"new" @operator

[
 "("
 ")"
 "["
 "]"
 "{"
 "}"
]  @punctuation.bracket

[
 "."
 ","
] @punctuation.delimiter

"def" @keyword.function

[
 "=>"
 "<-"
 "@"
] @operator

["import" "export"] @keyword ; @include

"return" @keyword.return

[
  (comment)
  (block_comment)
  "_end_ident"
] @comment

;; `case` is a conditional keyword in case_block

(case_block
  (case_clause ("case") @keyword))
(indented_cases
  (case_clause ("case") @keyword))

(operator_identifier) @operator

((identifier) @type (#match? @type "^[A-Z]"))
((identifier) @variable.special
 (#match? @variable.special "^this$"))

(
  (identifier) @function
  (#match? @function "^super$")
)

;; Scala CLI using directives
(using_directive_key) @parameter
(using_directive_value) @string

;; What the newer grammar reads, which Zed's Scala extension has nothing for.

; `end` and what it ends: the name is then a comment's colour, by the rule above.
(end_marker) @keyword

(tracked_modifier) @keyword.modifier
(into_modifier) @keyword.modifier
(erased_modifier) @keyword.modifier
(update_modifier) @keyword.modifier
(consume_modifier) @keyword.modifier

; `into[T]` is a type of the library's which stands where the modifier cannot.
((generic_type
  type: (type_identifier) @keyword.modifier)
  (#eq? @keyword.modifier "into"))

"uses" @keyword

; Capture checking: `T^`, `T^{a, b}`, `[C^]`, `A -> B`, `A ?-> B`, `{cap}`, `{xs.rd}`.
[
  "^"
  "->"
  "?->"
] @operator

(capture_variable) @operator
(capture_ref "cap" @variable.special)
(capture_ref "rd" @keyword.modifier)
