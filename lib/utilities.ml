(** [join_list fn delim lst] is a string with the elements of [lst] stringified
    by [fn] and joined by [delim] *)
let rec join_list fn delim lst = String.concat delim (List.map fn lst)

(** [join_listi fn delim lst] is a string with the elements of [lst] stringified
    by [fn] and joined by [delim]. [fn] accepts the index of the element as a
    parameter. *)
let rec join_listi fn delim lst = String.concat delim (List.mapi fn lst)

let tuple_list_to_string =
  join_list (fun (x, y) -> Printf.sprintf "(%.3f, %.3f)" x y) "; "

(** [explode_string str] is a list of the characters of a string as strings *)
let explode_string str =
  let buffer = Buffer.create 4 in
  let strlen = String.length str in
  let rec driver i acc =
    if i >= strlen then List.rev acc
    else
      let decode = String.get_utf_8_uchar str i in
      let c = Uchar.utf_decode_uchar decode in
      Buffer.clear buffer;
      Buffer.add_utf_8_uchar buffer c;
      driver (i + Uchar.utf_8_byte_length c) (Buffer.contents buffer :: acc)
  in
  driver 0 []

let repr_option f = function
  | Some v -> "Some (" ^ f v ^ ")"
  | None -> "None"
[@@coverage off]

(** [tuple_to_string (x, y)] returns the string form of the tuple [(x, y)] *)
let tuple_to_string (x, y) = Printf.sprintf "(%.2f, %.2f)" x y
