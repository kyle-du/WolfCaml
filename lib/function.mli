open Types

val create_unary_fn : (float -> float) -> func
(** [create_unary_fn f] is a native function with the handler [fn] *)

val create_unary_fn_ctx : ((float, func) Memory.t -> float -> float) -> func
(** [create_unary_fn_ctx name f] is an abstract function with the handler [fn].
    [fn] is provided the memory as context.*)

val string_of_fn : string -> func -> string
(** [string_of_fn name func] is the pretty-print of [func]. If [func] is a macro or
    native function, its body will be represented by "[abstract]" *)
