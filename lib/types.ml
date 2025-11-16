open Utilities

type unresolved_expr =
  | Literal of float
  | Negate of unresolved_expr
  | Add of unresolved_expr list
  | Subtract of unresolved_expr list
  | Multiply of unresolved_expr list
  | Divide of unresolved_expr list
  | Exponentiate of unresolved_expr list
  | MustBeVars of string * bool * unresolved_expr list
  | VarsOrFn of string * unresolved_expr list * unresolved_expr
  | MustBeFn of string * unresolved_expr list * unresolved_expr list
(* Abstraction function: The enumerated type represents an unresolved
    expression, where none of the variables or function names have been
    recognized. *)
(* Representation invariant: For Add, Subtract, Multiply, Divide,
    Exponentiate, the list must have at least 2 elements. *)

type expr =
  | Literal of float
  | Variable of string
  | Negate of expr
  | Add of expr list
  | Subtract of expr list
  | Multiply of expr list
  | Divide of expr list
  | Exponentiate of expr list
  | FnInvocation of string * expr list
(* Abstraction function: The expression enumerated type represents a
   mathematical expression. *)
(* Representation invariant: For the constructors that accept an expression
   list, said list must have at least 2 elements. *)

type func =
  | Real of string list * unresolved_expr
  | Macro of int option * ((float, func) Memory.t -> expr list -> float)
  | Native of int option * ((float, func) Memory.t -> float list -> float)

type statement =
  | Expression of unresolved_expr
  | FnDefinition of string * func
  | VarDefinition of string * unresolved_expr

(** [repr_unresolved_expr expr] is the debug string representation of [expr]
    (suitable for testing suites) *)
let rec repr_unresolved_expr (expr : unresolved_expr) =
  match expr with
  | Literal n -> "Literal " ^ string_of_float n
  | Negate expr -> "Negate (" ^ repr_unresolved_expr expr ^ ")"
  | Add exprs -> "Add [" ^ join_list repr_unresolved_expr "; " exprs ^ "]"
  | Subtract exprs ->
      "Subtract [" ^ join_list repr_unresolved_expr "; " exprs ^ "]"
  | Multiply exprs ->
      "Multiply [" ^ join_list repr_unresolved_expr "; " exprs ^ "]"
  | Divide exprs -> "Divide [" ^ join_list repr_unresolved_expr "; " exprs ^ "]"
  | Exponentiate exprs ->
      "Exponentiate [" ^ join_list repr_unresolved_expr "; " exprs ^ "]"
  | MustBeVars (s, b, l) ->
      "MustBeVars (\"" ^ s ^ "\", " ^ string_of_bool b ^ ", ["
      ^ join_list repr_unresolved_expr "; " l
      ^ "])"
  | VarsOrFn (s, e, a) ->
      "VarsOrFn (\"" ^ s ^ "\", ["
      ^ join_list repr_unresolved_expr "; " e
      ^ "], " ^ repr_unresolved_expr a ^ ")"
  | MustBeFn (s, e, a) ->
      "MustBeFn (\"" ^ s ^ "\", ["
      ^ join_list repr_unresolved_expr "; " e
      ^ "], ["
      ^ join_list repr_unresolved_expr "; " a
      ^ "])"
[@@coverage off]

(** [repr_expr expr] is the debug string representation of [expr] (suitable for
    testing suites) *)
let rec repr_expr = function
  | Literal n -> "Literal " ^ string_of_float n
  | Negate expr -> "Negate (" ^ repr_expr expr ^ ")"
  | Add exprs -> "Add [" ^ join_list repr_expr "; " exprs ^ "]"
  | Subtract exprs -> "Subtract [" ^ join_list repr_expr "; " exprs ^ "]"
  | Multiply exprs -> "Multiply [" ^ join_list repr_expr "; " exprs ^ "]"
  | Divide exprs -> "Divide [" ^ join_list repr_expr "; " exprs ^ "]"
  | Exponentiate exprs ->
      "Exponentiate [" ^ join_list repr_expr "; " exprs ^ "]"
  | Variable n -> "Variable \"" ^ n ^ "\""
  | FnInvocation (n, args) ->
      "FnInvocation (\"" ^ n ^ "\", [" ^ join_list repr_expr "; " args ^ "])"
[@@coverage off]

(** [repr_func fn] is the debug string representation of [fn] (suitable for
    testing suites) *)
let repr_func = function
  | Macro (args, _) ->
      "Macro (" ^ repr_option string_of_int args ^ ", [function])"
  | Native (args, _) ->
      "Native (" ^ repr_option string_of_int args ^ ", [function])"
  | Real (args, expr) ->
      "Real (["
      ^ join_list (fun x -> "\"" ^ x ^ "\"") "; " args
      ^ "], " ^ repr_unresolved_expr expr ^ ")"
[@@coverage off]

(** [repr_statement stmt] is the debug string representation of [stmt] (suitable
    for testing suites) *)
let repr_statement = function
  | Expression expr -> "Expression (" ^ repr_unresolved_expr expr ^ ")"
  | FnDefinition (n, fn) -> "FnDefinition (\"" ^ n ^ "\", " ^ repr_func fn ^ ")"
  | VarDefinition (n, expr) ->
      "VarDefinition (\"" ^ n ^ "\", " ^ repr_unresolved_expr expr ^ ")"
[@@coverage off]
