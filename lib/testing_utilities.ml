open Point_generator

(** helper for [print_points] that prints a float prettified *)
let pretty_string_of_float f =
  let s = string_of_float f in
  if s.[String.length s - 1] = '.' then String.sub s 0 (String.length s - 1)
  else s

(**Prints a list of (x, y) points onto the terminal
   @param points Array of tuples of (x,y) floats*)
let print_points points =
  Array.iter
    (fun ((x : float), (y : float)) ->
      Printf.printf "x = %s, y = %s\n" (pretty_string_of_float x)
        (pretty_string_of_float y))
    points

(**Parses a polynomial and prints out (x,y) points of that function onto the terminal
@param args List of strings that represent a float
- args[0] is the lower-bound
- args[1] is the upper-bound
- args[2] is the number of points generated
- args[3...n] represents coefficients of the polynomial where args[3]...args[n] is the coefficient for x^0...x^n
@example
polynomial_args ["0", "1", "5", "3", "2", "1"]
(*Prints out 5 points for the polynomial 3 + 2x + x^2 evenly spaced between 0<=x<=1*)*)
let polynomial_args args =
  try
    match args with
    | a :: b :: c :: coefficients ->
        let c = int_of_float c in
        let coefficients = List.map int_of_float coefficients in
        let points = generate_points a b c coefficients in
        (* print_points points *)
        Array.to_list points
    | _ ->
        print_endline "Invalid args";
        []
  with _ ->
    print_endline "Invalid args";
    []
