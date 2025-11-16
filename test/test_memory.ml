open OUnit2
open Wolfcaml
open Function
open Types

let string_of_option f = function
  | Some v -> "Some (" ^ f v ^ ")"
  | None -> "None"

let string_of_float_option = string_of_float |> string_of_option
let square_root = create_unary_fn Float.sqrt
let cube_root = create_unary_fn Float.cbrt
let floor = create_unary_fn Float.floor

let setup_memory () =
  let m = Memory.new_mem () in
  let _ = Math_functions.lock_all_math m in
  Memory.set_variable m "x" 0.0;
  Memory.set_variable m "c" 20.0;
  Memory.set_function m "sqrt" square_root;
  Memory.lock m "c";
  Memory.lock m "sqrt";
  m

let setup_memory_v2 () =
  let m = Memory.new_mem () in
  let _ = Math_functions.lock_all_math m in
  Memory.set_variable m "x" 0.0;
  Memory.set_variable m "x" 69.0;
  Memory.set_variable m "c" 20.0;
  Memory.set_function m "sqrt" square_root;
  Memory.set_function m "cbrt" cube_root;
  Memory.set_function m "cbrt" floor;
  Memory.lock m "c";
  Memory.lock m "sqrt";
  m

let shallow_compare_fn_option a b =
  match (a, b) with
  | Some (Macro _), Some (Macro _) -> failwith "Not implemented"
  | Some (Native (None, f1)), Some (Native (None, f2)) ->
      failwith "Not implemented"
  | Some (Native (Some c1, f1)), Some (Native (Some c2, f2)) ->
      if c1 <> c2 then false
      else if c1 <> 1 then failwith "Not implemented"
      else
        let mem = Memory.new_mem () in
        let _ = Math_functions.lock_all_math mem in
        f1 mem [ 100.0 ] = f2 mem [ 100.0 ]
        && f1 mem [ 283.5 ] = f2 mem [ 283.5 ]
  | Some (Real _), Some (Real _) -> failwith "Not implemented"
  | None, None -> true
  | _ -> false

let test_get_value ?(cmp = ( = )) expected f name =
  "Current value of \"" ^ name ^ "\"" >:: fun _ ->
  assert_equal ~cmp expected (f (setup_memory_v2 ()) name)

let test_is_locked locked name =
  "Lock state of \"" ^ name ^ "\"" >:: fun _ ->
  assert_equal locked
    (Memory.is_locked (setup_memory ()) name)
    ~printer:string_of_bool

let test_is_something state f name =
  "Type state of \"" ^ name ^ "\"" >:: fun _ ->
  assert_equal state (f (setup_memory ()) name) ~printer:string_of_bool

let test_set_success success f n v =
  "Success/failure of changing \"" ^ n ^ "\"" >:: fun _ ->
  assert_equal success
    (try
       let _ = f (setup_memory ()) n v in
       true
     with Memory.LockedValue _ -> false)
    ~printer:string_of_bool

let test_unlock_success f n v =
  "Success/failure of changing \"" ^ n ^ "\" after unlocking" >:: fun _ ->
  assert_equal true
    (try
       let mem = setup_memory () in
       Memory.unlock mem n;
       let _ = f mem n v in
       true
     with Memory.LockedValue _ -> false)
    ~printer:string_of_bool

let test_push_values =
  "Push Values" >:: fun _ ->
  begin
    let mem = Memory.new_mem () in
    let _ = Math_functions.lock_all_math mem in
    Memory.set_variable mem "a" 1.0;
    Memory.lock mem "a";
    Memory.push mem [ ("a", 2.0); ("b", 3.0) ];
    assert_equal (Some 2.0)
      (Memory.get_variable mem "a")
      ~printer:string_of_float_option;
    assert_equal (Some 3.0)
      (Memory.get_variable mem "b")
      ~printer:string_of_float_option
  end

let test_push_lock =
  "Push Lock" >:: fun _ ->
  begin
    let mem = Memory.new_mem () in
    let _ = Math_functions.lock_all_math mem in
    Memory.set_variable mem "a" 1.0;
    Memory.push mem [ ("a", 2.0) ];
    assert_equal true (Memory.is_locked mem "a") ~printer:string_of_bool
  end

let test_pop_values =
  "Pop Values" >:: fun _ ->
  begin
    let mem = Memory.new_mem () in
    let _ = Math_functions.lock_all_math mem in
    Memory.set_variable mem "a" 1.0;
    Memory.push mem [ ("a", 2.0); ("b", 3.0) ];
    Memory.pop mem;
    assert_equal (Some 1.0)
      (Memory.get_variable mem "a")
      ~printer:string_of_float_option;
    assert_equal None
      (Memory.get_variable mem "b")
      ~printer:string_of_float_option
  end

let test_pop_lock =
  "Pop Lock" >:: fun _ ->
  begin
    let mem = Memory.new_mem () in
    let _ = Math_functions.lock_all_math mem in
    Memory.set_variable mem "a" 1.0;
    Memory.push mem [ ("a", 2.0); ("b", 3.0) ];
    Memory.pop mem;
    assert_equal false (Memory.is_locked mem "a") ~printer:string_of_bool;
    assert_equal false (Memory.is_locked mem "b") ~printer:string_of_bool
  end

let test_pop_no_push =
  "Pop w/o Push" >:: fun _ ->
  begin
    let mem = Memory.new_mem () in
    let _ = Math_functions.lock_all_math mem in
    Memory.set_variable mem "a" 1.0;
    Memory.set_function mem "f" floor;
    Memory.pop mem;
    assert_equal (Some 1.0)
      (Memory.get_variable mem "a")
      ~printer:string_of_float_option;
    assert_equal (Some floor)
      (Memory.get_function mem "f")
      ~cmp:shallow_compare_fn_option
  end

let tests =
  "Memory"
  >::: [
         (* is_locked *)
         test_is_locked false "x";
         test_is_locked true "sqrt";
         test_is_locked false "I DON'T EXIST";
         (* is_function *)
         test_is_something true Memory.is_function "sqrt";
         test_is_something false Memory.is_function "x";
         test_is_something false Memory.is_function "I CAN'T EXIST";
         (* is_function *)
         test_is_something true Memory.is_variable "x";
         test_is_something false Memory.is_variable "sqrt";
         test_is_something false Memory.is_variable "I CAN'T EXIST";
         (* set_function *)
         test_set_success true Memory.set_function "cbrt" cube_root;
         test_set_success true Memory.set_function "cbrt" floor;
         test_set_success false Memory.set_function "sqrt" cube_root;
         (* set_variable *)
         test_set_success true Memory.set_variable "x" 1.0;
         test_set_success true Memory.set_variable "x" 69.0;
         test_set_success false Memory.set_variable "c" 420.0;
         (* get_variable *)
         test_get_value (Some 69.0) Memory.get_variable "x";
         test_get_value (Some 20.0) Memory.get_variable "c";
         test_get_value None Memory.get_variable "cbrt";
         test_get_value None Memory.get_variable "RAAAH I CAN'T EXIST";
         (* get_function *)
         test_get_value (Some floor) Memory.get_function "cbrt"
           ~cmp:shallow_compare_fn_option;
         test_get_value (Some square_root) Memory.get_function "sqrt"
           ~cmp:shallow_compare_fn_option;
         test_get_value None Memory.get_function "c"
           ~cmp:shallow_compare_fn_option;
         test_get_value None Memory.get_function "RAAAH I CAN'T EXIST"
           ~cmp:shallow_compare_fn_option;
         (* locking non-existant value *)
         ( "Lock non-existant value" >:: fun _ ->
           let mem = Memory.new_mem () in
           let _ = Math_functions.lock_all_math mem in
           Memory.lock mem "x";
           Memory.set_variable mem "x" 0.0 );
         (* unlock *)
         test_unlock_success Memory.set_variable "c" 420.0;
         test_unlock_success Memory.set_variable "y" 0.0;
         test_unlock_success Memory.set_function "sqrt" cube_root;
         test_unlock_success Memory.set_function "cbrt" cube_root;
         (* push/pop *)
         test_push_values;
         test_push_lock;
         test_pop_values;
         test_pop_lock;
         test_pop_no_push;
       ]
