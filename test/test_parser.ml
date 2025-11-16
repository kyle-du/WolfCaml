open OUnit2
open Wolfcaml
open Parser
open Types

let test_expr expected input =
  "Expression parse of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected
    (expression_of_string input)
    ~printer:repr_unresolved_expr

let test_stmt expected input =
  "Statement parse of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected
    (statement_of_string input)
    ~printer:repr_statement

let test_fail name f input =
  name ^ " parse of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal false
    (try
        let _ = f input in
        true
      with BadParse _ -> false)
    ~printer:string_of_bool

let test_expr_fail = test_fail "Expression" expression_of_string

let test_stmt_fail = test_fail "Statement" statement_of_string

let l f : unresolved_expr = Literal f
let mbv s e = MustBeVars (s, true, e)

let expression_tests = "Expression Parsing" >::: [
  (* Literals *)
  test_expr (l 2.) "2";
  test_expr (l 0.25) "((0.25))";
  (* Basic string of variables *)
  test_expr (mbv "hey" []) "hey";
  test_expr (mbv "what" []) "((what))";
  (* Negation *)
  test_expr (Negate (l 3.)) "-3";
  test_expr (Negate (mbv "x" [])) "-(x)";
  (* Add/subtract *)
  test_expr (Add [ l 1.; l 2. ]) "1 + 2";
  test_expr (Subtract [ l 5.; l 3. ]) "5 - 3";
  test_expr (Add [ l 6.; Subtract [ l 2.; l 4. ] ]) "6 + 2 - 4";
  test_expr (Add [ Subtract [ l 6.; l 4. ]; l 2. ]) "6 - 4 + 2";
  test_expr (Add [ l 10.; Subtract [ l 4.; l 4. ]; l 7. ]) "10 + 4 - 4 + 7";
  test_expr (Add [ Add [ l 1.; l 2. ]; l 3. ]) "(1 + 2) + 3";
  test_expr (Subtract [ l 3.; Subtract [ l 7.; l 4. ] ]) "3 - (7 - 4)";
  (* Multiply/divide *)
  test_expr (Multiply [ l 10.; l 5. ]) "10 * 5";
  test_expr (Multiply [ l 6.; mbv "x" [] ]) "6x";
  test_expr (Multiply [ l 15.; l 3.; l 7. ]) "15(3)(7)";
  test_expr_fail "6 3";
  test_expr_fail "x3";
  test_expr (Divide [ l 40.; l 8. ]) "40 / 8";
  test_expr (Multiply [ l 3.; Divide [ l 63.; l 9. ] ]) "3 * 63 / 9";
  test_expr (Multiply [ Divide [ l 8.; l 2. ]; l 4. ]) "8/2(4)";
  test_expr (Multiply [ Divide [ l 27.; l 9. ]; mbv "a" [] ]) "27/9a";
  test_expr (Multiply [ Divide [ l 18.; l 6. ]; l 5. ]) "18/6*5";
  test_expr (Multiply [ l 2.; Divide [ l 8.; l 3. ]; l 5. ]) "2*8/3*5";
  test_expr (Multiply [ l 2.; Divide [ l 8.; l 3. ]; mbv "x" [] ]) "2*8/3x";
  test_expr (Multiply [ l 2.; Divide [ l 8.; l 3. ]; l 1. ]) "2*8/3(1)";
  test_expr (Add [ Multiply [ l 3.; l 2. ]; l 1. ]) "3*2+1";
  (* Exponentiation *)
  test_expr (Exponentiate [ l 2.; l 4.; l 3. ]) "2 ^ 4 ^ 3";
  test_expr (Subtract [ mbv "sin" [ l 2. ]; l 1. ]) "sin ^ 2 - 1";
  test_expr (Subtract [ Exponentiate [ mbv "sin" []; l 2. ]; l 1. ]) "(sin)^2 - 1";
  (* Function invocation *)
  test_expr (VarsOrFn ("sin", [], mbv "x" [])) "sin(x)";
  test_expr (VarsOrFn ("sin", [ l 2.; l 5. ], mbv "x" [])) "sin^2^5(x)";
  test_expr (MustBeFn ("sin", [], [ mbv "x" [] ])) "sin(x,)";
  test_expr (MustBeFn ( "Cov", [], [ mbv "X" []; mbv "Y" [] ] )) "Cov(X,Y)";
  (* Purely negative cases *)
  test_expr_fail "((()))";
  test_expr_fail "0 = 0";
  test_expr_fail "3x + 1 - ";
  test_expr_fail "9x * ";
  test_expr_fail "+";
  test_expr_fail "2 ^^ 3";
  test_expr_fail "2(3";
  test_expr_fail "6(7=";
  test_expr_fail "sin(3";
  test_expr_fail "sin(22,";
]

let statement_tests = "Statement Tests" >::: [
  (* Expressions *)
  test_stmt (Expression (Subtract [mbv "x" [l 2.]; l 1.])) "x^2 - 1";
  (* Variable definition *)
  test_stmt (VarDefinition ("y", Add [mbv "mx" []; mbv "b" []])) "y = mx + b";
  (* Function definition *)
  test_stmt (FnDefinition ("f", Real (["x"], mbv "x" [l 3.]))) "f(x) = x^3";
  test_stmt (FnDefinition ("func", Real (["x"], l 42.))) "func(x,) = 42";
  test_stmt (FnDefinition ("f", Real (["x"; "y"], mbv "xy" [l 2.]))) "f(x,y) = xy^2";
  (* Negative cases*)
  test_stmt_fail "f(a+2) = a - 1";
  test_stmt_fail "f(x,2y) = xy^2";
  test_stmt_fail "f() = 2x + 1";
  test_stmt_fail "3x = 4";
  test_stmt_fail "9x = ";
  test_stmt_fail "ax <= b"
]

let tests = "Parsing" >::: [expression_tests; statement_tests]
