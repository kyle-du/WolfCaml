open Types
open Parser

let rec eval_expression mem = function
  | Literal n -> n
  | Variable name -> (
      match Memory.get_variable mem name with
      | None -> 0.
      | Some v -> v)
  | Negate e -> 0. -. eval_expression mem e
  | Add l -> fold_left_expr mem ( +. ) 0.0 l
  | Subtract [] -> failwith "eval_expr: Empty Subtract node" [@coverage off]
  | Subtract (h :: t) -> fold_left_expr mem ( -. ) (eval_expression mem h) t
  | Multiply l -> fold_left_expr mem ( *. ) 1.0 l
  | Divide [] -> failwith "eval_expr: Empty Divide node" [@coverage off]
  | Divide (h :: t) -> fold_left_expr mem ( /. ) (eval_expression mem h) t
  | Exponentiate l -> fold_right_expr mem (fun x y -> Float.pow y x) 1.0 l
  | FnInvocation (name, params) -> (
      match Memory.get_function mem name with
      | None -> failwith "eval_expr: Function does not exist" [@coverage off]
      | Some fn -> invoke_function fn params mem)

and fold_left_expr mem f acc l =
  List.fold_left (fun acc a -> f acc (eval_expression mem a)) acc l

and fold_right_expr mem f acc l =
  List.fold_right (fun a acc -> f acc (eval_expression mem a)) l acc

and invoke_function fn args mem =
  match fn with
  | Macro (_, f) -> f mem args
  | Native (_, f) -> f mem (List.map (eval_expression mem) args)
  | Real (names, expr) ->
      let args = List.map (eval_expression mem) args in
      Memory.push mem (List.combine names args);
      let value = eval_expression mem (resolve_expression mem expr) in
      Memory.pop mem;
      value

let expr_evaluation_of_string mem str =
  eval_expression mem (resolve_expression mem (expression_of_string str))
