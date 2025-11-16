open Expressions
open Types
open Utilities

let create_unary_fn f = Native (Some 1, fun _ args -> f (List.hd args))
let create_unary_fn_ctx f = Native (Some 1, fun mem args -> f mem (List.hd args))

let rec gen_variables c n =
  if n = 0 then []
  else String.make 1 c :: gen_variables (if c > 'z' then 'a' else c) (n - 1)

let string_of_native_fn_sig name = function
  | None -> name ^ "(...)"
  | Some n ->
      if n > 26 then
        failwith
          "Not enough variables to represent arguments. Perhaps devs should \
           add subscripts..."
      else name ^ "(" ^ join_list (fun x -> x) "," (gen_variables 'x' n) ^ ")"

let string_of_fn name = function
  | Macro (argc, _) -> string_of_native_fn_sig name argc ^ " = [abstract]"
  | Native (argc, _) -> string_of_native_fn_sig name argc ^ " = [abstract]"
  | Real (args, expr) ->
      name ^ "("
      ^ join_list (fun x -> x) "," args
      ^ ") = "
      ^ string_of_unresolved_expr expr
