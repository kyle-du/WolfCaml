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

let repr_token = function
  | Number n -> "Number " ^ string_of_float n
  | Word s -> "Word \"" ^ s ^ "\""
  | Plus -> "Plus"
  | Minus -> "Minus"
  | Asterisk -> "Asterisk"
  | LSlash -> "LSlash"
  | Caret -> "Caret"
  | LParen -> "LParen"
  | RParen -> "RParen"
  | Comma -> "Comma"
  | Exclamation -> "Exclamation"
  | Equal -> "Equal"
  | NotEqual -> "NotEqual"
  | LessThan -> "LessThan"
  | LessThanEqual -> "LessThanEqual"
  | GreaterThan -> "GreaterThan"
  | GreaterThanEqual -> "GreaterThanEqual"
[@@coverage off]

(** [is_whitespace chr] is whether or not [chr] is a whitespace character *)
let is_whitespace chr = chr = ' ' || chr = '\n' || chr = '\t'

(** [is_numeric chr] is whether or not [chr] can be part of a number *)
let is_numeric chr = (chr >= '0' && chr <= '9') || chr = '.'

(** [is_alphabetic chr] is whether or not [chr] represents a character in the
    alphabet *)
let is_alphabetic chr = (chr >= 'a' && chr <= 'z') || (chr >= 'A' && chr <= 'Z')

let is_special_symbol_start chr = chr = '\xCF'

let is_special_symbol c1 c2 =
  c1 = '\xCF' && (c2 = '\x80' || c2 = '\x84' || c2 = '\x95')

(** [lex_number str i] is a tuple containing the parsed number in [str] at [i]
    as a token and the position in [str] immediately after the number *)
let lex_number str i =
  let rec find_end_of_number i =
    if i >= String.length str then i
    else if is_numeric str.[i] then find_end_of_number (i + 1)
    else i
  in
  let rest = find_end_of_number i in
  let num_string = String.sub str i (rest - i) in
  match float_of_string_opt num_string with
  | Some value -> (Number value, rest)
  | None -> failwith ("Invalid number: " ^ num_string)

(** [lex_word str i] is a tuple containing a string of characters, along with
    the position in [str] immediately after *)
let lex_word str i =
  (* [find_end_of_word i] is the position of the end of a string of possible
     variable names *)
  let rec find_end_of_word i =
    if
      i >= String.length str
      || (not (is_alphabetic str.[i]))
         && (not (is_special_symbol_start str.[i]))
         && not (is_special_symbol '\xCF' str.[i])
    then i
    else find_end_of_word (i + 1)
  in
  let end_of_word = find_end_of_word i in
  (Word (String.sub str i (end_of_word - i)), end_of_word)

(** [tokenize_raw i str] is a list of tokens representing [str] starting at [i]
*)
let rec tokenize_raw i str =
  let strlen = String.length str in
  if i >= strlen then []
  else
    match str.[i] with
    | '+' -> Plus :: tokenize_raw (i + 1) str
    | '-' -> Minus :: tokenize_raw (i + 1) str
    | '*' -> Asterisk :: tokenize_raw (i + 1) str
    | '/' -> LSlash :: tokenize_raw (i + 1) str
    | '^' -> Caret :: tokenize_raw (i + 1) str
    | '(' -> LParen :: tokenize_raw (i + 1) str
    | ')' -> RParen :: tokenize_raw (i + 1) str
    | ',' -> Comma :: tokenize_raw (i + 1) str
    | '=' -> Equal :: tokenize_raw (i + 1) str
    | '!' when i < strlen - 1 && str.[i + 1] = '=' ->
        NotEqual :: tokenize_raw (i + 2) str
    | '<' when i < strlen - 1 && str.[i + 1] = '=' ->
        LessThanEqual :: tokenize_raw (i + 2) str
    | '>' when i < strlen - 1 && str.[i + 1] = '=' ->
        GreaterThanEqual :: tokenize_raw (i + 2) str
    | '!' -> Exclamation :: tokenize_raw (i + 1) str
    | '<' -> LessThan :: tokenize_raw (i + 1) str
    | '>' -> GreaterThan :: tokenize_raw (i + 1) str
    | c when is_alphabetic c ->
        let tokens, rest = lex_word str i in
        tokens :: tokenize_raw rest str
    | c
      when is_special_symbol_start c
           && i + 1 < strlen
           && is_special_symbol c str.[i + 1] ->
        let tokens, rest = lex_word str i in
        tokens :: tokenize_raw rest str
    | c when is_numeric c ->
        let token, rest = lex_number str i in
        token :: tokenize_raw rest str
    | c when is_whitespace c -> tokenize_raw (i + 1) str
    | c -> failwith ("Invalid character: " ^ String.make 1 c)

let tokenize str = tokenize_raw 0 str
