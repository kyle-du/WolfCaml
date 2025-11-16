open Wolfcaml
open Expressions
open Point_generator
open Utilities

let (_locale : string) = GMain.init ()
let graphing_points : (float * float) array ref = ref (Array.make 0 (0., 0.))

(* Graphing Window *)
let graphing_window_width = 600
let graphing_window_height = 600
let num_points_graphed = 1000
let x_limit = ref 0.
let y_limit = ref 0.
let curr_polynomial = ref ""
let mouse_position = ref (0., 0.)
let pointer_memory = Memory.new_mem ()
let calculator_memory = Memory.new_mem ()
let function_strings = ref []
let var_strings = ref []
let var_string_counter = ref 0
let _ = Math_functions.lock_all_math calculator_memory
let _ = Math_functions.lock_all_math pointer_memory

let find_limit_x () =
  for i = 0 to Array.length !graphing_points - 1 do
    if abs_float (fst !graphing_points.(i)) > !x_limit then
      x_limit := abs_float (fst !graphing_points.(i))
  done

let find_limit_y () =
  for i = 0 to Array.length !graphing_points - 1 do
    if abs_float (snd !graphing_points.(i)) > !y_limit then
      y_limit := abs_float (snd !graphing_points.(i))
  done

let normalize_point (x, y) =
  ( (x /. !x_limit *. 0.9 *. (float_of_int graphing_window_width /. 2.))
    +. (float_of_int graphing_window_width /. 2.),
    -.(y /. !y_limit *. 0.9 *. (float_of_int graphing_window_height /. 2.))
    +. (float_of_int graphing_window_height /. 2.) )

let denormalize_point (x', y') =
  let w2 = float_of_int graphing_window_width /. 2. in
  let h2 = float_of_int graphing_window_height /. 2. in
  let x = (x' -. w2) /. (0.9 *. w2) *. !x_limit in
  let y = -.((y' -. h2) /. (0.9 *. h2)) *. !y_limit in
  (x, y)

let extract_rhs s =
  match String.split_on_char '=' s with
  | [ _; rhs ] -> String.trim rhs
  | _ -> failwith "Invalid format: expected 'lhs = rhs'"

let w2 =
  GWindow.window ~title:"Graph" ~width:graphing_window_width
    ~height:graphing_window_height ()

let graph_vbox = GPack.vbox ~packing:w2#add ()
let area = GMisc.drawing_area ~packing:graph_vbox#add ()

let _ =
  area#misc#set_size_request ~width:graphing_window_width
    ~height:graphing_window_height ()

let graph_hbox =
  GPack.hbox ~spacing:5 ~border_width:10 ~packing:graph_vbox#add ()

let point_label = GMisc.label ~text:"Hovered Point: " ~packing:graph_hbox#add ()

let intercepts_hbox =
  GPack.hbox ~spacing:5 ~border_width:10 ~packing:graph_vbox#add ()

let x_intercept_label =
  GMisc.label ~text:"x-intercept:" ~packing:intercepts_hbox#add ()

let y_intercept_label =
  GMisc.label ~text:"y-intercept:" ~packing:intercepts_hbox#add ()

let calculus_hbox =
  GPack.hbox ~spacing:10 ~border_width:10 ~packing:graph_vbox#add ()

let derivative_vbox =
  GPack.vbox ~spacing:5 ~border_width:10 ~packing:calculus_hbox#add ()

let derivative_label =
  GMisc.label ~text:"Derivative at: " ~packing:derivative_vbox#add ()

let derivative_input = GText.view ~editable:true ~packing:derivative_vbox#add ()
let _ = derivative_input#buffer#set_text ""

let derivative_output =
  GMisc.label ~packing:(derivative_vbox#pack ~padding:4) ()

let derivative_button =
  GButton.button ~label:"Calculate"
    ~packing:(derivative_vbox#pack ~padding:4)
    ()

let _ =
  derivative_button#connect#clicked ~callback:(function () ->
      (let a = derivative_input#buffer#get_text () in
       try
         let va = float_of_string a in
         let result =
           derivative_at_point !curr_polynomial calculator_memory va
         in
         derivative_output#set_text (string_of_float result)
       with Failure _ ->
         derivative_output#set_text "Please enter valid numbers."))

let integral_vbox =
  GPack.vbox ~spacing:5 ~border_width:10 ~packing:calculus_hbox#add ()

let integral_label =
  GMisc.label ~text:"Integral from: " ~packing:integral_vbox#add ()

let integral_inputs = GPack.hbox ~spacing:5 ~packing:integral_vbox#add ()
let integral_input_a = GText.view ~editable:true ~packing:integral_inputs#add ()
let _ = integral_input_a#buffer#set_text ""
let integral_input_b = GText.view ~editable:true ~packing:integral_inputs#add ()
let _ = integral_input_b#buffer#set_text ""
let integral_output = GMisc.label ~packing:(integral_vbox#pack ~padding:4) ()

let integral_button =
  GButton.button ~label:"Calculate" ~packing:(integral_vbox#pack ~padding:4) ()

let _ =
  integral_button#connect#clicked ~callback:(function () ->
      (let a = integral_input_a#buffer#get_text () in
       let b = integral_input_b#buffer#get_text () in
       try
         let va = float_of_string a in
         let vb = float_of_string b in
         let result =
           riemman_integral_from_points
             (Array.to_list
                (gen_points_expression_string !curr_polynomial calculator_memory
                   va vb 1000))
         in
         integral_output#set_text (string_of_float result)
       with Failure _ ->
         integral_output#set_text "Please enter valid numbers."))

let tangent_hbox =
  GPack.hbox ~spacing:5 ~border_width:10 ~packing:graph_vbox#add ()

let tangent_label =
  GMisc.label ~text:"Tangent line at:" ~packing:tangent_hbox#add ()

let tangent_input = GText.view ~editable:true ~packing:tangent_hbox#add ()
let _ = tangent_input#buffer#set_text ""
let tangent_output = GMisc.label ~text:"" ~packing:tangent_hbox#add ()

let tangent_button =
  GButton.button ~label:"Calculate" ~packing:(tangent_hbox#pack ~padding:4) ()

let _ =
  tangent_button#connect#clicked ~callback:(fun () ->
      let a = tangent_input#buffer#get_text () in
      try
        let va = float_of_string a in
        let result =
          tangent_line_at_point !curr_polynomial calculator_memory va
        in
        tangent_output#set_text
          (let m, b = result in
           Printf.sprintf "y = %.3fx + %.3f" m b)
      with Failure _ ->
        derivative_output#set_text "Please enter valid numbers.")

let _ =
  area#event#add [ `POINTER_MOTION ];

  area#event#connect#motion_notify ~callback:(fun ev ->
      let x = ref (GdkEvent.Motion.x ev) in
      let y = ref (GdkEvent.Motion.y ev) in
      let threshold = 0.1 *. float_of_int graphing_window_width /. 2. in
      if !x -. threshold < 0. then x := threshold;
      if !x +. threshold > float_of_int graphing_window_width then
        x := float_of_int graphing_window_width -. threshold;
      mouse_position := (!x, !y);
      area#misc#queue_draw ();
      let x_actual, _ = denormalize_point (!x, !y) in
      point_label#set_text
        (if not (!curr_polynomial = "") then (
           Memory.set_variable pointer_memory "x" x_actual;
           Printf.sprintf "Hovered Point: (%.3f, %.3f)%!" x_actual
             (Evaluation.expr_evaluation_of_string pointer_memory
                !curr_polynomial))
         else "Nothing entered.");
      false)
  |> ignore;

  area#misc#connect#draw ~callback:(fun cr ->
      Cairo.set_source_rgb cr 0.0 0.0 0.0;

      Cairo.set_line_width cr 1.0;

      Cairo.move_to cr (float_of_int graphing_window_width /. 2.) 0.;
      Cairo.line_to cr
        (float_of_int graphing_window_width /. 2.)
        (float_of_int graphing_window_height);

      Cairo.move_to cr 0. (float_of_int graphing_window_height /. 2.);
      Cairo.line_to cr
        (float_of_int graphing_window_width)
        (float_of_int graphing_window_height /. 2.);

      Cairo.stroke cr;

      if Array.length !graphing_points > 0 then (
        let first = normalize_point !graphing_points.(0) in
        Cairo.move_to cr (fst first) (snd first);

        Array.iter
          (fun point ->
            let normalized = normalize_point point in
            Cairo.line_to cr (fst normalized) (snd normalized))
          !graphing_points;
        Cairo.stroke cr);

      if !curr_polynomial <> "" then begin
        let _, y_of_point =
          normalize_point
            ( 0.,
              Evaluation.expr_evaluation_of_string pointer_memory
                !curr_polynomial )
        in
        Cairo.move_to cr (fst !mouse_position) y_of_point;
        Cairo.set_source_rgb cr 1.0 0. 0.;
        Cairo.arc cr (fst !mouse_position) y_of_point ~r:2. ~a1:0.
          ~a2:(2. *. Float.pi);
        Cairo.fill cr
      end;

      (* print_endline (tuple_list_to_string (Array.to_list
         !graphing_points)); *)
      false)
  |> ignore

(** Main Window *)
let w =
  GWindow.window ~title:"OCaml Graphing Calculator" ~width:400 ~height:300 ()

let vbox = GPack.vbox ~spacing:5 ~packing:w#add ()

(* numerical calculator hbox *)
let hbox = GPack.hbox ~spacing:5 ~border_width:10 ~packing:vbox#add ()
let label = GMisc.label ~text:"Enter an expression: " ~packing:hbox#add ()
let textView = GText.view ~editable:true ~packing:hbox#add ()
let _ = textView#buffer#set_text ""
let label = GMisc.label ~packing:(vbox#pack ~padding:4) ()

let button =
  GButton.button ~label:"Calculate" ~packing:(vbox#pack ~padding:4) ()

let _ =
  button#connect#clicked ~callback:(function () ->
      let text = textView#buffer#get_text () in
      label#set_text
        (string_of_float
           (Evaluation.expr_evaluation_of_string calculator_memory text)))
(* end numerical calculator *)

(* assignment hbox *)
let hbox_asn = GPack.hbox ~spacing:5 ~border_width:10 ~packing:vbox#add ()
let label_asn = GMisc.label ~text:"Assignment: " ~packing:hbox_asn#add ()
let textView_asn = GText.view ~editable:true ~packing:hbox_asn#add ()
let _ = textView_asn#buffer#set_text ""
let label_asn = GMisc.label ~packing:(vbox#pack ~padding:4) ()
let button = GButton.button ~label:"Enter" ~packing:(vbox#pack ~padding:4) ()
(* end assignment *)

(* horizontal box for function *)
let hbox2 = GPack.hbox ~spacing:5 ~packing:vbox#pack ()
let current_combo = ref None
let current_combo_box = ref None

let recreate_combo_box
    (container : < add : GObj.widget -> unit ; remove : GObj.widget -> unit >) =
  (match !current_combo with
  | Some widget -> container#remove widget
  | None -> ());

  let combo, _ =
    GEdit.combo_box_text ~strings:!function_strings ~active:0
      ~packing:container#add ()
  in
  current_combo := Some (combo :> GObj.widget);
  current_combo_box := Some combo;
  combo

let get_combo_box_text () =
  match !current_combo_box with
  | Some combo -> List.nth !function_strings combo#active
  | None ->
      print_endline "Combo box not created yet";
      ""

let label_poly = GMisc.label ~text:"Enter function: " ~packing:hbox2#add ()

let hbox2_wrapper =
  object
    method add (w : GObj.widget) = hbox2#add w
    method remove (w : GObj.widget) = hbox2#remove w
  end

(* Create initial combo box in hbox2 *)
let _ = recreate_combo_box hbox2_wrapper

(* Button to add a new function and re-render the combo box *)
let add_function_option () = ignore (recreate_combo_box hbox2_wrapper)

(* horizontal box for starting range: a *)
let hbox3 = GPack.hbox ~spacing:5 ~packing:vbox#add ()
let label_polya = GMisc.label ~text:"Enter range start: " ~packing:hbox3#add ()
let textView_polya = GText.view ~editable:true ~packing:hbox3#add ()
let _ = textView_polya#buffer#set_text ""
let _ = textView_polya#misc#set_size_request ~width:40 ()

(* horizontal box for ending range: b *)
let hbox4 = GPack.hbox ~spacing:5 ~packing:vbox#add ()
let label_polyb = GMisc.label ~text:"Enter range end: " ~packing:hbox4#add ()
let textView_polyb = GText.view ~editable:true ~packing:hbox4#add ()
let _ = textView_polyb#buffer#set_text ""
let _ = textView_polyb#misc#set_size_request ~width:35 ()
let label_poly_output = GMisc.label ~text:"" ~packing:vbox#add ()

let button_poly =
  GButton.button ~label:"Graph" ~packing:(vbox#pack ~padding:4) ()

(* graphing button *)
let _ =
  button_poly#connect#clicked ~callback:(function () ->
      graphing_points := Array.make 0 (0., 0.);
      x_limit := 0.;
      y_limit := 0.;
      let selected_function = get_combo_box_text () in
      curr_polynomial := extract_rhs selected_function;
      let a = float_of_string (textView_polya#buffer#get_text ()) in
      let b = float_of_string (textView_polyb#buffer#get_text ()) in
      let n = num_points_graphed in
      let point_list =
        gen_points_expression_string !curr_polynomial calculator_memory a b n
      in
      graphing_points :=
        Array.append point_list
          (gen_points_expression_string !curr_polynomial calculator_memory b b 1);
      find_limit_x ();
      find_limit_y ();
      area#misc#queue_draw ();
      let x_intercepts =
        x_intercept_from_points
          (gen_points_expression_string !curr_polynomial calculator_memory
             (-1000.) 1000. 10000)
          0.000001
      in
      x_intercept_label#set_text
        ("x-intercept(s) (approx): "
        ^
        if List.length x_intercepts > 15 then "too many x-intercepts"
        else if List.length x_intercepts = 0 then "no x-intercepts"
        else tuple_list_to_string x_intercepts);
      y_intercept_label#set_text
        ("y-intercept: "
        ^ tuple_to_string (y_intercept !curr_polynomial calculator_memory)))

(* stored variables location *)
let hbox5 = GPack.hbox ~spacing:5 ~packing:vbox#add ()
let wrapper = GPack.vbox ~spacing:10 ~packing:hbox5#add ()

let label_var =
  GMisc.label ~text:"Current variable assignments:" ~packing:wrapper#add ()

let label_var_fields =
  GMisc.label ~text:"" ~packing:(wrapper#pack ~padding:10) ()

(** button callback for assignment. located here because it needs to access
    fields defined lower *)
let _ =
  button#connect#clicked ~callback:(function () ->
      let output = ref "" in
      (let text = textView_asn#buffer#get_text () in
       match Parser.statement_of_string text with
       | Types.FnDefinition (s, f) ->
           Memory.set_function calculator_memory s f;
           function_strings := Function.string_of_fn s f :: !function_strings;
           add_function_option ();
           output := s ^ " is now bound"
       | Types.Expression _ -> output := "Not an assignment"
       | Types.VarDefinition (s, v) ->
           Memory.set_variable calculator_memory s
             (Evaluation.eval_expression calculator_memory
                (Parser.resolve_expression calculator_memory v));
           var_string_counter := !var_string_counter + 1;
           var_strings :=
             ((s ^ " = " ^ Expressions.string_of_unresolved_expr v)
             ^
             if !var_string_counter > 5 then (
               var_string_counter := 0;
               "\n")
             else "\t")
             :: !var_strings;
           label_var_fields#set_text (String.concat "" !var_strings);
           output := s ^ " is now bound");
      label_asn#set_text !output)

let () =
  ignore @@ w#connect#destroy ~callback:GMain.quit;
  ignore @@ w2#connect#destroy ~callback:GMain.quit;
  w2#show ();
  w#show ();
  GMain.main ()
