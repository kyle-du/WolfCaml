open OUnit2
open Wolfcaml
open Parser
open Types

let empty_mem : (float, func) Memory.t = Memory.new_mem ()
let _ = Math_functions.lock_all_math empty_mem

let non_empty_mem : (float, func) Memory.t =
  let m = Memory.new_mem () in
  let _ = Math_functions.lock_all_math m in
  Memory.set_function m "exp" (Function.create_unary_fn Float.exp);
  Memory.set_function m "f" (Real ([ "x"; "y" ], MustBeVars ("xy", true, [])));
  Memory.set_function m "zero" (Macro (Some 1, fun _ _ -> 0.));
  m

let resolve expected input =
  "Expression resolution of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected
    (input |> expression_of_string |> resolve_expression non_empty_mem)
    ~printer:repr_expr

let resolve2 exp1 exp2 input =
  "Expression resolution of \"" ^ input ^ "\"" >:: fun _ ->
  let unresolved = expression_of_string input in
  assert_equal exp1 (resolve_expression empty_mem unresolved) ~printer:repr_expr;
  assert_equal exp2
    (resolve_expression non_empty_mem unresolved)
    ~printer:repr_expr

let resolve_fail input =
  "Expression resolution of \"" ^ input ^ "\"" >:: fun _ ->
  let unresolved = expression_of_string input in
  assert_equal false
    (try
       let _ = resolve_expression non_empty_mem unresolved in
       true
     with
    | FnNotExist _ -> false
    | MalformedFnCall _ -> false)
    ~printer:string_of_bool

let v n = Variable n
let l n = Literal n

let tests =
  "Resolver Tests"
  >::: [
         (* Normal expresssions *)
         resolve (Add [ l 9.; l 10. ]) "9 + 10";
         resolve (Subtract [ l 5.; l 3. ]) "5 - 3";
         resolve (Multiply [ l 10.; l 10. ]) "10 * 10";
         resolve (Divide [ l 63.; l 9. ]) "63 / 9";
         resolve (Negate (l 5.)) "-5";
         resolve (Exponentiate [ l 2.; l 2.; l 2. ]) "2^2^2";
         (* Variables *)
         resolve (Multiply [ l 6.; v "x" ]) "6x";
         resolve (Exponentiate [ v "x"; l 3. ]) "x^3";
         resolve (Multiply [ l 3.; Exponentiate [ v "x"; l 2. ] ]) "3x^2";
         resolve (Multiply [ v "x"; v "y"; v "z" ]) "xyz";
         resolve
           (Multiply [ l 3.; v "x"; Exponentiate [ v "y"; l 2. ] ])
           "3xy^2";
         (* Functions *)
         resolve (FnInvocation ("exp", [ l 10. ])) "exp(10,)";
         resolve (Multiply [ l 3.; FnInvocation ("exp", [ l 1. ]) ]) "3exp(1,)";
         resolve
           (Multiply [ v "x"; FnInvocation ("zero", [ v "x" ]) ])
           "xzero(x,)";
         resolve
           (Exponentiate [ FnInvocation ("f", [ l 1.; l 2. ]); l 3. ])
           "f^3(1,2)";
         resolve_fail "exp(x,y)";
         resolve_fail "poop(3x,)";
         (* Variables or functions (ambiguous) *)
         resolve2
           (Multiply [ v "e"; v "x"; v "p"; l 1. ])
           (FnInvocation ("exp", [ l 1. ]))
           "exp(1)";
         resolve (Multiply [ l 10.; FnInvocation ("exp", [ l 1. ]) ]) "10exp(1)";
         resolve (Multiply [ v "x"; FnInvocation ("exp", [ l 0. ]) ]) "xexp(0)";
         resolve_fail "xf(0)";
       ]
