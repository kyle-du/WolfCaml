open Types
open Memory

val lock_all_math : (float, Types.func) t -> unit
(**[lock_all_math mem] locks all math functions and constants that are in
   math_functions*)
