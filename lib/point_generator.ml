open Expressions

(** [float_abs] is a function that takes a float and returns its absolute value
*)
let float_abs x = if x < 0. then -.x else x

(** [make_poly] is a function that returns the value of a polynomial at a given
    point [x] The polynomial is represented by a list of coefficients [c] and an
    exponent [e] The coefficients are in increasing order of exponent, so [c] =
    [1; 2; 3] represents the polynomial 1 + 2x + 3x^2 The exponent starts at [e]
    and is incremented for each coefficient in [c] The function returns the
    value of the polynomial at [x] *)
let rec make_poly (c : 'a list) (e : int) (x : float) =
  match c with
  | [] -> 0.
  | h :: t ->
      (Float.pow x (float_of_int e) *. float_of_int h) +. make_poly t (e + 1) x

(** [gen_points_func] generates a list of [n] tuples (x, f(x)) representing the
    points for the function [f] over the interval [a, b] *)
let gen_points_func f a b n =
  let interval = (b -. a) /. float_of_int n in
  let points = ref [] in
  for i = 0 to n - 1 do
    let x = (float_of_int i *. interval) +. a in
    try
      let y = f x in
      if y > -1e+12 && y < 1e+12 && not (Float.is_nan y) then
        points := (x, y) :: !points
    with _ -> ()
  done;
  Array.of_list (List.rev !points)

(** [gen_points] generates a list of points for the given function [f] over the
    interval [a, b]. same as [gen_points_func] but clients enter a precision [p]
    instead of number of points *)
let gen_points_precision_func f a b p =
  let n = int_of_float ((b -. a) /. p) in
  gen_points_func f a b n

(** [gen_points_expression_string] generates a list of points for the given
    expression string [expr] The expression is parsed and evaluated at each
    point in the interval [a, b] using [mem]. The function returns a list of
    points (x, f(x)) for the function [f] over the interval [a, b] *)
let gen_points_expression_string expr mem =
  gen_points_func (fun a ->
      let temp = Memory.get_variable mem "x" in
      Memory.set_variable mem "x" a;
      let result = Evaluation.expr_evaluation_of_string mem expr in
      (match temp with
      | None -> ()
      | Some num -> Memory.set_variable mem "x" num);
      result)

(** [generate_points a b n c] takes a start point [a], an end point [b], and the
    number of points [n] as well as a list of coefficeints [c] and returns the
    list of [n] points on a polynomial with coefficients [c] on interval [a, b]
    as a tuple *)
let generate_points (a : float) (b : float) (n : int) (c : 'a list) =
  let f = make_poly c 0 in
  gen_points_func f a b n

(** [gen_points_precision_poly a b n c] takes a start point [a], an end point
    [b], and the number of points [n] as well as a list of coefficeints [c] and
    returns the list of points made by the polynomial. same as [generate_points]
    but clients enter a precision [p] instead of number of points *)
let gen_points_precision_poly (a : float) (b : float) (p : float) (c : 'a list)
    =
  let n = int_of_float ((b -. a) /. p) in
  generate_points a b n c
(** The function takes a function [f], the number of points [n], and procuces a
    string representing the inverse of the graph.*)

let print_func (f : float -> float) (n : int) =
  let _ = generate_points 1. 1. 10 [ 1; 1 ] in
  let list =
    List.init n (fun i ->
        let x = float_of_int i in
        let y = int_of_float (f x) in
        let pad = String.make y '-' in
        pad ^ "*")
  in
  list |> List.rev |> String.concat "\n"

(** [x_intercept_from_points threshold] returns all points where [f x] is less
    than or equal to [threshold]. Set threshold as close as wanted depending on
    how precise the x-intercept to be**)
let x_intercept_from_points points (threshold : float) =
  let rec find points acc =
    match points with
    | [] -> acc
    | (x, y) :: t ->
        if float_abs y <= threshold then find t ((x, y) :: acc) else find t acc
  in
  find (Array.to_list points) []

(** [y_intercept f mem] returns the y-intercept of the function [f] by
    evaluating the function at 0 using [mem]. *)
let y_intercept f mem =
  let temp = Memory.get_variable mem "x" in
  let _ = Memory.set_variable mem "x" 0. in
  let result = (0., Evaluation.expr_evaluation_of_string mem f) in
  (match temp with
  | None -> ()
  | Some num -> Memory.set_variable mem "x" num);
  result

(** [y_intercept_from_points points threshold] returns the y-intercept of the
    function represented by the points in [points] by finding the point where x
    is 0. The function uses a threshold to determine if a point is close enough
    to 0 as provided by the client *)
let y_intercept_from_points points (threshold : float) =
  let rec find points acc =
    match points with
    | [] -> acc
    | (x, y) :: t ->
        if float_abs x <= threshold then find t ((x, y) :: acc) else find t acc
  in
  let final = find (Array.to_list points) [] in
  List.sort compare final

(** [derivative_at_point f mem x] returns the derivative of the function [f] at
    the point [x] using the definition of the derivative and values in [mem].
    The function uses a small value [h] to approximate the derivative. *)
let derivative_at_point f mem x =
  let h = 1e-5 in
  let temp = Memory.get_variable mem "x" in
  let _ = Memory.set_variable mem "x" (x +. h) in
  let v1 = Evaluation.expr_evaluation_of_string mem f in
  let _ = Memory.set_variable mem "x" x in
  let v2 = Evaluation.expr_evaluation_of_string mem f in
  let result = (v1 -. v2) /. h in
  (match temp with
  | None -> ()
  | Some num -> Memory.set_variable mem "x" num);
  result

(** [derivative_from_points points] takes a list of points and returns a list of
    points representing the derivative of the function represented by the
    points. The function uses the slope of the difference between adjacent
    points to get the derivative. The function returns a list of points (x,
    f'(x)) for the function represented by the points. *)
let derivative_from_points points =
  let rec aux points prev acc =
    match points with
    | [] -> acc
    | (x, y) :: t ->
        let p_x, p_y = (fst prev, snd prev) in
        let dx = x -. (p_x +. 0.00000001) in
        (* Avoid division by zero *)
        let dy = y -. (p_y +. 0.00000001) in
        let slope = dy /. dx in
        aux t (x, y) ((x, slope) :: acc)
  in
  aux points (fst (List.hd points), 0.) []

(** [riemman_integral_from_points points] takes a list of points and returns the
    Riemann integral of the function represented by the points. *)
let riemman_integral_from_points points =
  let rec aux points prev acc =
    match points with
    | [] -> acc
    | (x, y) :: t ->
        let dx = x -. prev in
        let area = dx *. y in
        aux t x (area +. acc)
  in
  aux points (fst (List.hd points)) 0.

(** [riemman_integrated_points points] takes a list of points and returns the
    Riemann integral per point of the function represented by the points. *)
let riemman_integrated_points points =
  let rec aux points prev acc =
    match points with
    | [] -> []
    | (x, y) :: t ->
        let dx = x -. prev in
        let area = dx *. y in
        let new_acc = area +. acc in
        (x, new_acc) :: aux t x new_acc
  in
  aux points (fst (List.hd points)) 0.

(** [tangent_line_at_point f mem x] returns the slope and y-intercept of the
    tangent line to the function [f] at the point [x]. The function uses the
    derivative of [f] at [x] using [mem] to find the slope of the tangent line
    and the y-intercept to find the equation of the tangent line. The function
    returns a pair that with first element slope second element y-intercept. *)
let tangent_line_at_point f mem (x : float) =
  let slope = derivative_at_point f mem x in

  let temp = Memory.get_variable mem "x" in
  let _ = Memory.set_variable mem "x" x in
  let result = Evaluation.expr_evaluation_of_string mem f in
  (match temp with
  | None -> ()
  | Some num -> Memory.set_variable mem "x" num);
  let y_intercept = result -. (slope *. x) in
  (slope, y_intercept)

let print_list lst =
  let rec aux lst =
    match lst with
    | [] -> ()
    | h :: t ->
        Printf.printf "(%f, %f)\n" (fst h) (snd h);
        aux t
  in
  let _ = print_endline (string_of_int (List.length lst)) in
  aux lst
