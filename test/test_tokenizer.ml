open OUnit2
open Wolfcaml
open Tokenizer
open Utilities

let test_tokenize expected input =
  "Tokenization of \"" ^ input ^ "\"" >:: fun _ ->
  assert_equal expected (tokenize input) ~printer:(fun x ->
    "[" ^ join_list repr_token "; " x ^ "]")

let test_tokenize_fail input =
  "Tokenization of \"" ^ input ^ "\"" >:: fun _ ->
  let success =
    try
      let _ = tokenize input in
      true
    with Failure _ -> false
  in
  if success then
    assert_failure ("Expected \"" ^ input ^ "\" to fail to tokenize")

let tests = "Tokenizer" >::: [
  (* Whitespace *)
  test_tokenize [] "";
  test_tokenize [] "  \t\n";
  (* Simple symbols *)
  test_tokenize [ Plus; Minus; Asterisk; LSlash; Caret ] "+-*/^";
  test_tokenize [ LParen; Equal; Comma; Equal; RParen ] "(=,=)";
  test_tokenize [ LessThan; GreaterThanEqual; Exclamation ] "<>=!";
  test_tokenize [ LessThanEqual; NotEqual; GreaterThan ] "<=!=>";
  (* Function names *)
  test_tokenize [ Word "sqrt" ] "sqrt";
  test_tokenize [ Number 2.0; Word "sqrt"; Equal ] "2sqrt=";
  test_tokenize [ Word "SUPERLONGWORD" ] "SUPERLONGWORD";
  (* Numbers *)
  test_tokenize [ Number 1.5 ] "1.50";
  test_tokenize [ Number 0.5; Word "x" ] ".5x";
  test_tokenize [ Number 50.; Minus ] "\n50  \t-";
  test_tokenize_fail "1.5.2";
  (* Invalid characters *)
  test_tokenize_fail "??????";
]