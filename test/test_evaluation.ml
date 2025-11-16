open OUnit2
open Wolfcaml
open Evaluation
open Types

let mem : (float, func) Memory.t =
  let m = Memory.new_mem () in
  let _ = Math_functions.lock_all_math m in
  Memory.set_variable m "a" 10.0;
  Memory.set_function m "exp" (Function.create_unary_fn Float.exp);
  Memory.set_function m "f"
    (Real ([ "a" ], MustBeVars ("a", true, [ Literal 2. ])));
  Memory.set_function m "zero" (Macro (Some 1, fun _ _ -> 0.));
  m

let eval expected input =
  "Evaluation of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected
    (expr_evaluation_of_string mem input)
    ~printer:string_of_float

let tests =
  "Evaluation"
  >::: [
         eval 5. "5";
         eval (-0.5) "-0.5";
         eval 10. "1 + 2 + 3 + 4";
         eval 2. "10 - 5 - 3";
         eval 120. "1 * 2 * 3 * 4 * 5";
         eval 0.25 "16 / 2 / 4 / 8";
         eval 512. "2 ^ 3 ^ 2";
         eval 100. "10a";
         eval 0. "10x";
         eval 400. "a*f(2)*a";
         eval 10. "zero(ax + b) + a";
         eval 1. "exp(0)";
       ]
