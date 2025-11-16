open Types
open Utilities

(** [string_of_add_child x] is the string representation of a direct child of an
    [Add] node *)
let rec string_of_add_child (x : unresolved_expr) =
  match x with
  | Add _ -> "(" ^ string_of_unresolved_expr x ^ ")"
  | _ -> string_of_unresolved_expr x

(** [string_of_subtract_child x] is the string representation of a direct child
    of an [Subtract] node *)
and string_of_subtract_child (x : unresolved_expr) =
  match x with
  | Add _ | Subtract _ -> "(" ^ string_of_unresolved_expr x ^ ")"
  | _ -> string_of_unresolved_expr x

(** [string_of_multiply_child x] is the string representation of a direct child
    of an [Multiply] node *)
and string_of_multiply_child i (x : unresolved_expr) =
  match (x, i) with
  | Literal _, 0 | Negate _, 0 -> string_of_unresolved_expr x
  | Add _, _ | Subtract _, _ | Multiply _, _ ->
      "(" ^ string_of_unresolved_expr x ^ ")"
  | Literal _, _ | Negate _, _ -> "*" ^ string_of_unresolved_expr x
  | _ -> string_of_unresolved_expr x

(** [string_of_divide_child x] is the string representation of a direct child of
    an [Divide] node *)
and string_of_divide_child (x : unresolved_expr) =
  match x with
  | Add _ | Subtract _ | Multiply _ | Divide _ ->
      "(" ^ string_of_unresolved_expr x ^ ")"
  | _ -> string_of_unresolved_expr x

(** [string_of_exponentiation_child x] is the string representation of a direct
    child of an [Exponentiate] node *)
and string_of_exponentiation_child (x : unresolved_expr) =
  match x with
  | Add _ | Subtract _ | Multiply _ | Divide _ | Exponentiate _ ->
      "(" ^ string_of_unresolved_expr x ^ ")"
  | _ -> string_of_unresolved_expr x

and string_of_unresolved_expr (expr : unresolved_expr) =
  match expr with
  (* Simple singular nodes *)
  | Literal x ->
      let s = string_of_float x in
      let slen = String.length s in
      if s.[slen - 1] = '.' then String.sub s 0 (slen - 1) else s
  | Negate inner -> (
      match inner with
      | Literal _ | MustBeVars _ | MustBeFn _ | VarsOrFn _ ->
          "-" ^ string_of_unresolved_expr inner
      | _ -> "-(" ^ string_of_unresolved_expr inner ^ ")")
  (* "Binary" nodes *)
  | Add e -> join_list string_of_add_child "+" e
  | Subtract e -> join_list string_of_subtract_child "-" e
  | Multiply e -> join_listi string_of_multiply_child "" e
  | Divide e -> join_list string_of_divide_child "/" e
  | Exponentiate e -> join_list string_of_exponentiation_child "^" e
  (* Ambiguous nodes *)
  | MustBeVars (name, _, exponents) ->
      if List.is_empty exponents then name
      else name ^ "^" ^ join_list string_of_exponentiation_child "^" exponents
  | MustBeFn (name, exponents, args) ->
      let arg_string =
        "(" ^ join_list string_of_unresolved_expr "," args ^ ")"
      in
      if List.is_empty exponents then name ^ arg_string
      else
        name ^ "^"
        ^ join_list string_of_exponentiation_child "^" exponents
        ^ arg_string
  | VarsOrFn (name, exponents, arg) ->
      let arg_string = "(" ^ string_of_unresolved_expr arg ^ ")" in
      if List.is_empty exponents then name ^ arg_string
      else
        name ^ "^"
        ^ join_list string_of_exponentiation_child "^" exponents
        ^ arg_string
