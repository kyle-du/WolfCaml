open OUnit2
open Wolfcaml
open Memory
open Math_functions

let test_locked_constants ctx =
  let mem = new_mem () in
  lock_all_math mem;

  (*Check if constants exist and are locked*)
  assert_bool "pi exists" (is_variable mem "π");
  assert_bool "pi is locked" (is_locked mem "π");

  (*Can't modify locked value*)
  assert_raises (LockedValue "π") (fun () -> set_variable mem "π" 6.9)

let test_trig_degrees ctx =
  let mem = new_mem () in
  lock_all_math mem;
  set_angle_toggle mem Degrees;
  assert_equal
    (sin (Float.pi /. 2.))
    (Evaluation.expr_evaluation_of_string mem "sin(90)");
  assert_equal (sin 0.0) (Evaluation.expr_evaluation_of_string mem "sin(0)");
  assert_equal
    (tan (Float.pi /. 4.0))
    (Evaluation.expr_evaluation_of_string mem "tan(45)")

let test_trig_radians ctx =
  let mem = new_mem () in
  lock_all_math mem;
  (**Test default angle is radians*)
  (**Test radian calculation correctness*)
  assert_equal (sin 1.0) (Evaluation.expr_evaluation_of_string mem "sin(1)");
  
  assert_equal (tan 1.0) (Evaluation.expr_evaluation_of_string mem "tan(1)");
  
  assert_equal (cos 1.0) (Evaluation.expr_evaluation_of_string mem "cos(1)")

let test_function_locking ctx = 
  let mem = new_mem () in 
    lock_all_math mem;
  assert_bool "sin is locked" (is_locked mem "sin");
  assert_raises (LockedValue "sin") (fun () -> set_function mem "sin" (Function.create_unary_fn cos))


let test_angle_toggle ctx = 
  let mem = new_mem () in 
  lock_all_math mem;

  (**Radians is the default mode*)
  set_angle_toggle mem Radians;
  assert_equal (sin 2.0) (Evaluation.expr_evaluation_of_string mem "sin(2.0)");

  (**Switch to degrees*)
  set_angle_toggle mem Degrees;
  assert_equal (sin 20.0 *. 180.0 /. Float.pi) (Evaluation.expr_evaluation_of_string mem "sin(20.0)") 

let test_exponential_functions ctx =
  let mem = new_mem () in
  lock_all_math mem;

  assert_equal 1.0 (Evaluation.expr_evaluation_of_string mem "ln(e)");
  assert_equal 1.0 (Evaluation.expr_evaluation_of_string mem "log(10)")
let tests =
  "Locked"
  >::: [
        "Constants" >:: test_locked_constants;
        "Degrees" >:: test_trig_degrees;
        "Radians" >:: test_trig_radians;
        "Function_Locking" >:: test_function_locking;
        "Exponential" >:: test_exponential_functions

       ]
