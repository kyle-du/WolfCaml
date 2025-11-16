type angle_toggle =
  | Radians
  | Degrees

type ('v, 'fn) entry =
  | Var of 'v
  | Fn of 'fn

type ('v, 'fn) t = {
  values : (string, bool ref * ('v, 'fn) entry) Hashtbl.t;
  stack : string list list ref;
  angle_toggle : angle_toggle ref;
}

exception LockedValue of string

let new_mem () =
  { values = Hashtbl.create 10; stack = ref []; angle_toggle = ref Radians }

let get_function (mem : ('v, 'fn) t) name =
  match Hashtbl.find_opt mem.values name with
  | None -> None
  | Some (_, v) -> (
      match v with
      | Var _ -> None
      | Fn f -> Some f)

let get_variable (mem : ('v, 'fn) t) name =
  match Hashtbl.find_opt mem.values name with
  | None -> None
  | Some (_, v) -> (
      match v with
      | Fn _ -> None
      | Var v -> Some v)

let is_function mem name =
  match get_function mem name with
  | Some _ -> true
  | None -> false

let is_variable mem name =
  match get_variable mem name with
  | Some _ -> true
  | None -> false

let lock (mem : ('v, 'fn) t) name =
  match Hashtbl.find_opt mem.values name with
  | None -> ()
  | Some (l, _) -> l := true

let unlock (mem : ('v, 'fn) t) name =
  match Hashtbl.find_opt mem.values name with
  | None -> ()
  | Some (l, _) -> l := false

let is_locked mem name =
  match Hashtbl.find_opt mem.values name with
  | None -> false
  | Some (l, _) -> !l

let push mem vars =
  let rec push_values vars =
    match vars with
    | [] -> []
    | (n, v) :: t ->
        Hashtbl.add mem.values n (ref true, Var v);
        n :: push_values t
  in
  mem.stack := push_values vars :: !(mem.stack)

let pop mem =
  match !(mem.stack) with
  | [] -> ()
  | cur :: rest ->
      List.iter (Hashtbl.remove mem.values) cur;
      mem.stack := rest

let set_function mem name value =
  match Hashtbl.find_opt mem.values name with
  | None -> Hashtbl.add mem.values name (ref false, Fn value)
  | Some (l, _) ->
      if !l = true then raise (LockedValue name)
      else Hashtbl.replace mem.values name (ref false, Fn value)

let set_variable mem name value =
  match Hashtbl.find_opt mem.values name with
  | None -> Hashtbl.add mem.values name (ref false, Var value)
  | Some (l, _) ->
      if !l = true then raise (LockedValue name)
      else Hashtbl.replace mem.values name (ref false, Var value)

let set_angle_toggle mem toggle = mem.angle_toggle := toggle
let get_angle_toggle mem = !(mem.angle_toggle)
