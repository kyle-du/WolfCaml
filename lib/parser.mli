open Types

exception BadParse of string
(** Exception raised when parsing fails due to a malformed expression *)

exception FnNotExist of string
(** Exception raised when attempting to resolve a function that does not exist
*)

exception
  MalformedFnCall of {
    name : string;
    expected : int;
    actual : int;
  }
(** Exception raised when a resolved function call has too many or too little
    arguments*)

val parse_expression :
  Tokenizer.token list -> unresolved_expr * Tokenizer.token list
(** [parse_expression tokens] is the parsed expression AST consisting of
    some/all of [tokens], along with the leftover unparsed [tokens]. Raises:
    [BadParse] if [tokens] is not a valid expression.*)

val parse_full_expression : Tokenizer.token list -> unresolved_expr
(** [parse_full_expression tokens] is the parsed expression AST consisting of
    some/all of [tokens]. Raises: [BadParse] if [tokens] is invalid, or if there
    are leftover tokens *)

val parse_statement : Tokenizer.token list -> statement
(** [parse_statement tokens] is a parsed statement constructed by all of the
    [tokens] *)

val expression_of_string : string -> unresolved_expr
(** [expression_of_string str] is the parsed expression AST representing [str].
    Raises: [BadParse] if [str] is not a valid expression *)

val statement_of_string : string -> statement
(** [statement_of_string str] is a parsed statement representing [str] *)

val resolve_expression : (float, func) Memory.t -> unresolved_expr -> expr
(** [resolve_expression mem expr] is [expr] with all ambiguities in
    variable/function usage resolved. All function calls are checked as well to
    make sure they adhere to the requirements of said function. Raises:
    [FnNotExist] if a referenced function does not exist, [MalformedFnCall] if a
    function call does not match the specification of the function *)
