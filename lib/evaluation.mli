open Types

val eval_expression : (float, func) Memory.t -> expr -> float
(** [eval_expression mem expr] evaluates [expr] with the values and functions
    stored in [mem] *)

val expr_evaluation_of_string : (float, func) Memory.t -> string -> float
(** [expr_evaluation_of_string mem expr] parses the string [expr] into an
    expression and evaluates it with the values and functions in [mem] *)

val invoke_function : func -> expr list -> (float, func) Memory.t -> float
(** [invoke fn args mem] is the result of evaluating the function with the given
    [args] and [mem] *)