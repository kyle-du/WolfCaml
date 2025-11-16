type ('v, 'fn) t
(**The abstract type of the memory.
AF: A stack based memory that represents names as variables or functions.
    Each layer can be pushed or popped
RI: 
    1. Each name in the stack must exist in its values.
    2. Names that are locked cannot be modified.*)
type angle_toggle =
  | Radians
  | Degrees

exception LockedValue of string

val new_mem : unit -> ('v, 'fn) t
(** [new_mem ()] is a new memory store *)

val get_function : ('v, 'fn) t -> string -> 'fn option
(** [get_function mem name] is the function with the given name, or [None] if
    there is no function *)

val get_variable : ('v, 'fn) t -> string -> 'v option
(** [get_variable mem name] is the variable with the given name, or [None] if
    there is no variable *)

val is_function : ('v, 'fn) t -> string -> bool
(** [is_function mem name] returns [true] if a function exists with that name,
    or [false] otherwise *)

val is_locked : ('v, 'fn) t -> string -> bool
(** [is_locked mem name] is the lock state of the function/variable named
    [name]. If [name] is not bound, this is [false] *)

val is_variable : ('v, 'fn) t -> string -> bool
(** [is_variable mem name] returns [true] if a variable exists with that name,
    or [false] otherwise *)

val lock : ('v, 'fn) t -> string -> unit
(** [lock mem name] locks the value stored as [name] in [mem]. If there is no
    value or if the value is already locked, this does nothing. *)

val unlock : ('v, 'fn) t -> string -> unit
(** [unlock mem name] unlocks the value stored as [name] in [mem]. If there is
    no value or if the value is already unlocked, this does nothing *)

val push : ('v, 'fn) t -> (string * 'v) list -> unit
(** [push mem vars] pushes [vars] into [mem]. All values pushed are locked by
    default. *)

val pop : ('v, 'fn) t -> unit
(** [pop mem] removes the last variables pushed onto [mem]. If no values have
    been pushed, this does nothing *)

val set_function : ('v, 'fn) t -> string -> 'fn -> unit
(** [set_function mem name value] binds [value] to [name] in [mem] *)

val set_variable : ('v, 'fn) t -> string -> 'v -> unit
(** [set_variable mem name value] binds [value] to [name] in [mem] *)

val get_angle_toggle : ('v, 'fn) t -> angle_toggle
(** [get_angle_toggle mem] gets [angle_toggle] state of [mem]*)

val set_angle_toggle : ('v, 'fn) t -> angle_toggle -> unit
(** [set_angle_toggle mem toggle] sets [mem] angle to [toggle]*)
