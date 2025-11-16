type token =
  | Number of float
  | Word of string
  | Plus
  | Minus
  | Asterisk
  | LSlash
  | Caret
  | LParen
  | RParen
  | Comma
  | Exclamation
  | Equal
  | NotEqual
  | LessThan
  | LessThanEqual
  | GreaterThan
  | GreaterThanEqual
      (**Abstract type of token from input strings. AF: Each token represents an
         abstract logical unit representing the input language:
         - [Number x] abstracts a float like 3.14
         - [Word s] abstracts a string like sin, cos, or tan

         RI:
         - [Number] must be a valid float
         - [Word] is a string representing a function or variable *)

val tokenize : string -> token list
(** [tokenize str] is a list of tokens made by separating [str] *)

val repr_token : token -> string
(** [repr_token token] is a prettified string representation of [token] *)
