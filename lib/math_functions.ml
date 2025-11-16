open Types

(**[angle_toggle_fn native_fn] applies [native_fn] after switching the mode
   between Degrees or Radians*)
let angle_toggle_fn (native_fn : float -> float) =
  Function.create_unary_fn_ctx (fun mem (thetha : float) ->
      match Memory.(get_angle_toggle mem) with
      | Degrees -> native_fn (thetha *. Float.pi /. 180.0)
      | Radians -> native_fn thetha)

let trig_functions =
  [
    ("sin", angle_toggle_fn sin);
    ("cos", angle_toggle_fn cos);
    ("tan", angle_toggle_fn tan);
    ("asin", angle_toggle_fn asin);
    ("acos", angle_toggle_fn acos);
    ("atan", angle_toggle_fn atan);
  ]

let hyperbolic_trig_functions =
  [
    ("sinh", angle_toggle_fn sinh);
    ("cosh", angle_toggle_fn cosh);
    ("tanh", angle_toggle_fn tanh);
  ]

let exponential_functions =
  [
    ("ln", Function.create_unary_fn log); ("log", Function.create_unary_fn log10);
  ]

let constants =
  [
    ("π", Float.pi);
    ("e", 2.718281828459045);
    ("τ", 2.0 *. Float.pi);
    ("ϕ", 1.618033988749895);
  ]

let combined_functions =
  trig_functions @ hyperbolic_trig_functions @ exponential_functions

(**[lock_math_functions mem] locks all functions in math_functions in [mem]'s memory *)
let lock_math_functions mem =
  List.iter
    (fun (name, fn) ->
      Memory.set_function mem name fn;
      Memory.lock mem name)
    combined_functions

    
(**[lock_math_constants mem] locks all constants in math_functions in [mem]'s memory *)
let lock_math_constants mem =
  List.iter
    (fun (name, v) ->
      Memory.set_variable mem name v;
      Memory.lock mem name)
    constants
(**[lock_all_math mem] locks all math functions and constants that are in
   math_functions in [mem]'s memory*)
let lock_all_math mem =
  lock_math_functions mem;
  lock_math_constants mem
