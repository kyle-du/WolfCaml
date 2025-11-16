open OUnit2
open Wolfcaml
open Expressions
open Utilities

let test_print expected input =
  "Expression parse & print of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected
    (string_of_unresolved_expr (Parser.expression_of_string input))
    ~printer:(fun x -> x)

let test_print_1t1 input = test_print input input

let tests = "Expression Printing" >::: [
  (* Literals *)
  test_print_1t1 "0.25";
  test_print_1t1 "2500";
  (* Function calls & variables *)
  test_print_1t1 "mc^2";
  test_print_1t1 "sin(x)";
  test_print_1t1 "sin^-1(x)";
  test_print_1t1 "max(-1,0,3)";
  test_print_1t1 "min^2(4,6)";
  (* Negation *)
  test_print_1t1 "-x";
  test_print_1t1 "-sqrt(3)";
  test_print_1t1 "-(69*420)";
  (* Addition + Subtraction *)
  test_print_1t1 "1+2";
  test_print_1t1 "(1+2)+3";
  test_print_1t1 "4-3";
  test_print_1t1 "4-(5-3)";
  test_print_1t1 "3-1+2";
  test_print_1t1 "2+3-1";
  test_print "3+2-1" "3+(2-1)";
  test_print_1t1 "3-(1+1)";
  (* Multiplication + Division *)
  test_print_1t1 "10*10";
  test_print_1t1 "(5*4)*11";
  test_print_1t1 "3(5*4)";
  test_print_1t1 "9x";
  test_print_1t1 "4x(x+1)(x+2)";
  test_print_1t1 "3x*-4y";
  test_print_1t1 "8(5-4)";
  test_print_1t1 "-54x";
  test_print_1t1 "54/6";
  test_print_1t1 "(5+9)/(11-4)";
  test_print_1t1 "(54*4)/(12/3)";
  (* Exponentiation *)
  test_print_1t1 "2^3";
  test_print_1t1 "(1+1)^(5-2)";
  test_print_1t1 "(12/3)^(9*10)";
  test_print_1t1 "1^2^3^(4^5)^6";
]