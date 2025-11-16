open OUnit2
open Wolfcaml
open Tokenizer
open Point_generator

let test_generate_quad expected input =
  "Should Generate of \"" ^ input ^ "\"" >:: fun _ ->
  begin
    assert_equal expected (tokenize input)
  end

let unordered_list_equal_test a b =
  let h = List.sort compare a in
  let g = List.sort compare b in
  let rec aux a b =
    match (a, b) with
    | [], [] -> true
    | x :: xs, y :: ys ->
        if x = y || (List.mem y xs && List.mem x ys) then aux xs ys else false
    | _ -> false
  in
  aux h g

let test_poly_lin =
  "Linear poly generation test" >:: fun _ ->
  begin
    let f_1 = fun x -> x in
    let f_1_o = make_poly [ 0; 1 ] 0 in
    for i = 0 to 100 do
      assert_equal (f_1 (float_of_int i)) (f_1_o (float_of_int i))
    done
  end

let test_poly_quad =
  "Quad poly generation test" >:: fun _ ->
  begin
    let f_1 = fun x -> x *. x in
    let f_1_o = make_poly [ 0; 0; 1 ] 0 in
    for i = 0 to 100 do
      assert_equal (f_1 (float_of_int i)) (f_1_o (float_of_int i))
    done
  end

let point_gen_test =
  "Point_generation test" >:: fun _ ->
  begin
    let points = generate_points 1. 11. 10 [ 0; 0; 1 ] in
    let expected =
      [|
        (1., 1.);
        (2., 4.);
        (3., 9.);
        (4., 16.);
        (5., 25.);
        (6., 36.);
        (7., 49.);
        (8., 64.);
        (9., 81.);
        (10., 100.);
      |]
    in
    assert_equal expected points
  end

let x_intercept_test_1 =
  "X_intercept single" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-10.) 11. 0.1 [ 0; 0; 1 ] in
    let expected = Array.to_list [| (0., 0.) |] in
    let input = x_intercept_from_points points 0.001 in
    assert_bool "fail"
      (fst (List.hd expected)
       -. fst (List.hd input)
       +. snd (List.hd expected)
       -. snd (List.hd input)
      < 0.1)
  end

let x_intercept_test_2 =
  "X_intercept 2" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-10.) 11. 0.5 [ 0; 2; 3; 1 ] in
    let expected = Array.to_list [| (-2., 0.); (0., 0.); (-1., 0.) |] in
    let input = x_intercept_from_points points 0.001 in
    assert_bool "List not equal" (unordered_list_equal_test input expected)
  end

let x_intercept_test_fail_3 =
  "X_intercept fail" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-10.) 11. 0.5 [ 0; 2; 3; 1 ] in
    let expected = Array.to_list [| (-2., 3.); (4., 0.); (-1., 0.) |] in
    let input = x_intercept_from_points points 0.001 in
    assert_bool "List should not be equal"
      (not (unordered_list_equal_test input expected))
  end

let x_intercept_test_fail_4 =
  "X_intercept Empty" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-10.) 11. 0.5 [ 0; 2; 3; 1 ] in
    let expected = Array.to_list [||] in
    let input = x_intercept_from_points points 0.001 in
    assert_bool "List not equal"
      (not (unordered_list_equal_test input expected))
  end

let y_intercept_test_1 =
  "y_intercept 1" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-10.) 11. 0.5 [ 0; 2; 3; 1 ] in
    let expected = (0., 0.) in
    let input = y_intercept_from_points points 0.1 in
    assert_equal expected (List.hd input)
  end

let y_intercept_test_2 =
  "y_intercept 2" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (-50.) 40. 0.1 [ 0; 2; 3; 1 ] in
    let expected = (0., 1.) in
    
    let input = y_intercept_from_points points 0.1 in
    assert_bool "should Not equal" (not (List.mem expected input))
  end

let y_intercept_test_3 =
  "y_intercept 3" >:: fun _ ->
  begin
    let points = gen_points_precision_poly (10.) 11. 0.5 [ 0; 2; 3; 1 ] in
    let input = y_intercept_from_points points 0.1 in
    assert_bool "should Not equal" (List.is_empty input)
  end

let y_intercept_test_4 =
  "y_intercept 4" >:: fun _ ->
  begin
    let f = "x^2 + 10" in
    let input = y_intercept f (Memory.new_mem ()) in
    assert_equal (0., 10.) input;
    assert_bool "should Not equal" (input <> (0., 11.));
    assert_bool "should Not equal" (input <> (11., 11.))
  end

let point_tests = [ test_poly_lin; test_poly_quad; point_gen_test ]

let x_intercept_tests =
  [
    x_intercept_test_1;
    x_intercept_test_2;
    x_intercept_test_fail_3;
    x_intercept_test_fail_4;
  ]

let y_intercept_tests =
  [
    y_intercept_test_1;
    y_intercept_test_2;
    y_intercept_test_3;
    y_intercept_test_4;
  ]

let slope_test = 
  "Slope test" >:: fun _ ->
  begin
    let input = tangent_line_at_point "x+x^2" (Memory.new_mem()) 5. in
    
    assert_bool "should be equal" (float_abs((11.) -. (fst input)) < 0.1);
    assert_bool "should be equal" (float_abs((-25.) -. (snd input)) < 0.1);
  end

let derivative_tests = 
  "Derivative tests" >:: fun _ ->
  begin
    let points = gen_points_precision_poly 0. 11. 1. [ 0; 1 ]  in
    let input = derivative_from_points (Array.to_list points) in
    let is_all_one = List.fold_left (fun acc x -> acc && (snd x = 1.)) true input in
    assert_bool "should be true" is_all_one;
    let points = gen_points_precision_poly 0. 11. 1. [ 0; 2; 3; 1 ] in
    let input = derivative_from_points (Array.to_list points) in
    let is_all_positive = List.fold_left (fun acc x -> acc && (snd x >= 0.)) true input in
    assert_bool "should be positive" is_all_positive;
  end

let integral_tests = 
  "Integral tests" >:: fun _ ->
  begin
    let points = gen_points_precision_poly 0. 11. 0.3 [ 0; 1 ]  in
    let input = riemman_integrated_points (Array.to_list points) in
    let is_valid_sum = List.fold_left (fun acc x -> acc && (snd x >= (fst x)*.(fst x) /. 2.)) true input in
    assert_bool "should be truee" is_valid_sum;
    let points = gen_points_precision_poly 0. 11. 0.1 [ 0; 2; 3; 1 ] in
    let input = riemman_integrated_points (Array.to_list points) in
    let is_all_positive = List.fold_left (fun acc x -> acc && (snd x >= 0.)) true input in
    assert_bool "should be positive" is_all_positive;
    let input = riemman_integral_from_points (Array.to_list points) in
    assert_bool "should be greater than or equal to 50" (input >= 50.);
  end 

let tests = "Tests" >::: point_tests @ x_intercept_tests @ [slope_test] @ y_intercept_tests @ [derivative_tests] @ [integral_tests]
