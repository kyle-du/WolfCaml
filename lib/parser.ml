open Tokenizer
open Types
open Utilities

exception BadParse of string
exception FnNotExist of string

exception
  MalformedFnCall of {
    name : string;
    expected : int;
    actual : int;
  }

(* Used internally for [parse_mult_div] and [parse_add_sub] *)
type parser_op_type =
  | Assoc
  | NonAssoc
  | NonAssocInner

(** [parse_value tokens] is the AST produced by parsing [tokens] as a single
    value or parenthesized expression, along with the remaining tokens.
    Requires: [tokens] is not empty and represents a value *)
let rec parse_value tokens : unresolved_expr * token list =
  match tokens with
  (* -value *)
  | Minus :: t ->
      let inside, rest = parse_value t in
      (Negate inside, rest)
  (* {literal} *)
  | Number n :: t -> (Literal n, t)
  (* {variable} *)
  | Word s :: t -> (MustBeVars (s, false, []), t)
  (* (expr) ... *)
  | LParen :: t -> parse_expr true t
  (* unknown token *)
  | token :: _ -> raise (BadParse ("Unexpected token: " ^ repr_token token))
  (* end of input *)
  | [] -> raise (BadParse "Unexpected end of input")

(** [parse_pow tokens] is the AST produced by parsing [tokens] as a chain of
    exponentiation, along with the remaining tokens. *)
and parse_pow tokens =
  (* [pow_chain tokens acc] is an [Exponentiate] expression with the accumulated
     elements of the exponentiation chain in [tokens] (built up in [acc])*)
  let rec pow_chain tokens acc =
    match tokens with
    (* value ^ value *)
    | Caret :: t ->
        let right, rest = parse_value t in
        pow_chain rest (right :: acc)
    (* anything else *)
    | _ -> (List.rev acc, tokens)
  in
  (* Parse the left side, and check if exponentiation is happening *)
  let left, rest = parse_value tokens in
  match (left, rest) with
  (* If a probable chain of variables is on the left, add these exponenets to
     it. The resolver will put them exponents in the right place *)
  | MustBeVars (s, false, _), Caret :: _ ->
      let l, rest = pow_chain rest [] in
      (MustBeVars (s, true, l), rest)
  (* Start the chain *)
  | _, Caret :: _ ->
      let l, rest = pow_chain rest [ left ] in
      (Exponentiate l, rest)
  (* Return the left side on its own. We don't want redundant nodes *)
  | MustBeVars (s, false, _), _ -> (MustBeVars (s, true, []), rest)
  | _ -> (left, rest)

(** [parse_fn name exponents tokens] is an AST representing [tokens] as a
    probable function invocation. *)
and parse_fn name exponents tokens =
  (* [collect_args tokens] is a list of arguments, along with whether or not
     commas are present, and the rest of the unparsed tokens *)
  let rec collect_args tokens =
    let arg, rest = parse_expr false tokens in
    match rest with
    (* Allow ending function invocation with comma and parentheses *)
    | Comma :: RParen :: t -> ([ arg ], true, t)
    (* There's another argument *)
    | Comma :: t ->
        let args, _, t = collect_args t in
        (arg :: args, true, t)
    (* There's no more arguments *)
    | RParen :: t -> ([ arg ], false, t)
    (* Anything else is invalid *)
    | _ -> raise (BadParse "Unexpected end of function invocation")
  in
  (* If a comma was included (due to requiring multiple arguments), then this
     must be a function. If not, it still could be a variable *)
  let args, multi, rest = collect_args tokens in
  if multi then (MustBeFn (name, exponents, args), rest)
  else (VarsOrFn (name, exponents, List.hd args), rest)

(** [parse_mult_div tokens] is the AST produced by parsing [tokens] as a chain
    of multiplication and division, along with the remaining tokens. *)
and parse_mult_div tokens =
  (* [mult_div_chain tokens acc op] is a [Multiply] or [Divide] expression
     (depending on [op]) with the accumulated elements of the
     multiplication/division chain in [tokens] (built up in [acc])*)
  let rec mult_div_chain tokens acc op : unresolved_expr * token list =
    let hd = List.hd acc in
    match (hd, tokens) with
    (* function call *)
    | MustBeVars (str, _, exps), LParen :: t ->
        let fn_vars, rest = parse_fn str exps t in
        mult_div_chain rest (fn_vars :: List.tl acc) op
    | Negate (MustBeVars (str, _, exps)), LParen :: t ->
        let fn_vars, rest = parse_fn str exps t in
        mult_div_chain rest (Negate (fn_vars) :: List.tl acc) op
    (* same operand: multiplication (explicit) *)
    | _, Asterisk :: t when op = Assoc ->
        let right, rest = parse_pow t in
        mult_div_chain rest (right :: acc) op
    (* same operand: multiplication (implicit) *)
    | _, (Word _ :: _ | LParen :: _) when op = Assoc ->
        let right, rest = parse_pow tokens in
        mult_div_chain rest (right :: acc) op
    (* same operand: division *)
    | _, LSlash :: t when op <> Assoc ->
        let right, rest = parse_pow t in
        mult_div_chain rest (right :: acc) op
    (* different operand: multiplication after division *)
    | _, (Asterisk :: _ | Word _ :: _ | LParen :: _) when op = NonAssocInner ->
        (Divide (List.rev acc), tokens)
    | _, (Asterisk :: _ | Word _ :: _ | LParen :: _) when op = NonAssoc ->
        mult_div_chain tokens [ Divide (List.rev acc) ] Assoc
    (* different operand: division after multiplication *)
    | _, LSlash :: t when op = Assoc ->
        let right, rest = mult_div_chain tokens [ List.hd acc ] NonAssocInner in
        mult_div_chain rest (right :: List.tl acc) Assoc
    (* anything else *)
    | _ ->
        if List.is_empty (List.tl acc) then (List.hd acc, tokens)
        else if op = Assoc then (Multiply (List.rev acc), tokens)
        else (Divide (List.rev acc), tokens)
  in
  (* Parse the left side and figure out if multiplication or division is
     happening *)
  let left, rest = parse_pow tokens in
  match rest with
  (* Start chains *)
  | Asterisk :: _ | LParen :: _ | Word _ :: _ ->
      mult_div_chain rest [ left ] Assoc
  | LSlash :: _ -> mult_div_chain rest [ left ] NonAssoc
  (* Return the left side on its own. We don't want redundant nodes *)
  | _ -> (left, rest)

(** [parse_add_sub tokens] is the AST produced by parsing [tokens] as a chain of
    addition and subtraction, along with the remaining tokens. *)
and parse_add_sub tokens =
  (* [add_sub_chain tokens acc op] is a [Add] or [Subtraact] expression
     (depending on [op]) with the accumulated elements of the
     addition/subtraction chain in [tokens] (built up in [acc])*)
  let rec add_sub_chain tokens acc op : unresolved_expr * token list =
    match tokens with
    (* same operand: addition *)
    | Plus :: t when op = Assoc ->
        let right, rest = parse_mult_div t in
        add_sub_chain rest (right :: acc) op
    (* same operand: subtraction *)
    | Minus :: t when op <> Assoc ->
        let right, rest = parse_mult_div t in
        add_sub_chain rest (right :: acc) op
    (* different operand: addition after subtraction *)
    | Plus :: t when op = NonAssocInner -> (Subtract (List.rev acc), tokens)
    | Plus :: t when op = NonAssoc ->
        add_sub_chain tokens [ Subtract (List.rev acc) ] Assoc
    (* different operand: subtraction after addition *)
    | Minus :: t when op = Assoc ->
        let right, rest = add_sub_chain tokens [ List.hd acc ] NonAssocInner in
        add_sub_chain rest (right :: List.tl acc) Assoc
    (* anything else *)
    | _ ->
        if op = Assoc then (Add (List.rev acc), tokens)
        else (Subtract (List.rev acc), tokens)
  in
  (* Parse the left side and figure out if addition or subtraction is
     happening *)
  let left, rest = parse_mult_div tokens in
  match rest with
  | Plus :: _ -> add_sub_chain rest [ left ] Assoc
  | Minus :: _ -> add_sub_chain rest [ left ] NonAssoc
  | _ -> (left, rest)

(** [parse_expr parenthesis tokens] is the AST produced by parsing [tokens] as
    an expression (parenthesized or not depending on [parentheses]), along with
    the remaining tokens. *)
and parse_expr parentheses tokens =
  let value, rest = parse_add_sub tokens in
  (* Set the finished boolean of MustBeVars *)
  match rest with
  (* If the expression is parenthesized, make sure there is a ")" *)
  | RParen :: t when parentheses -> (value, t)
  | c :: _ when parentheses ->
      raise (BadParse ("Unexpected token: " ^ repr_token c))
  | [] when parentheses ->
      raise (BadParse "Unexpected end of input. Expected RParen")
  (* For non-parenthesized, it doesn't matter what's after *)
  | _ -> (value, rest)

let parse_expression = parse_expr false

let parse_full_expression tokens =
  let expr, rest = parse_expression tokens in
  match rest with
  | [] -> expr
  | t :: _ -> raise (BadParse ("Unexpected token: " ^ repr_token t))

let expression_of_string str = tokenize str |> parse_full_expression

(** [get_variable_name expr] is the name of [expr], if it is a single variable
*)
let get_variable_name = function
  | MustBeVars (s, _, []) when String.length s = 1 -> Some s
  | _ -> None

(** [is_function_header expr] is true if the expression can represent a function
    header *)
let parse_function_header (expr : unresolved_expr) =
  (* [param_is_single_var expr] is true if an expression represents a single
     variable *)
  let param_is_single_var = function
    | MustBeVars (x, _, []) -> String.length x = 1
    | _ -> false
  in
  (* [param_to_string expr] is the string representation of the variable node
     [expr] *)
  let param_to_string = function
    | MustBeVars (x, _, []) -> x
    | _ -> (
        failwith "parse_function_header -> param_to_string" [@coverage off])
  in
  match expr with
  | VarsOrFn (s, [], MustBeVars (x, _, [])) when String.length x = 1 ->
      Some (s, [ x ])
  | MustBeFn (s, [], args) when List.for_all param_is_single_var args ->
      Some (s, List.map param_to_string args)
  | _ -> None

let parse_statement tokens =
  let left, rest = parse_expression tokens in
  match rest with
  | [] -> Expression left
  | Equal :: rest -> (
      let right, rest = parse_expression rest in
      match (get_variable_name left, parse_function_header left, rest) with
      | Some n, None, [] -> VarDefinition (n, right)
      | None, Some (n, args), [] -> FnDefinition (n, Real (args, right))
      | _ -> raise (BadParse "Not a valid function/variable definition"))
  | h :: _ -> raise (BadParse ("Unexpected token: " ^ repr_token h))

let statement_of_string str = tokenize str |> parse_statement

let rec resolve_expression mem (expr : unresolved_expr) : expr =
  match expr with
  | Literal n -> Literal n
  | Negate expr -> Negate (resolve_expression mem expr)
  | Add exprs -> Add (List.map (resolve_expression mem) exprs)
  | Subtract exprs -> Subtract (List.map (resolve_expression mem) exprs)
  | Multiply exprs -> Multiply (resolve_mulitiply_children mem exprs)
  | Divide exprs -> Divide (List.map (resolve_expression mem) exprs)
  | Exponentiate exprs -> Exponentiate (List.map (resolve_expression mem) exprs)
  | MustBeVars (str, _, exponents) -> (
      match resolve_must_be_vars mem str exponents with
      | [ expr ] -> expr
      | children -> Multiply children)
  | MustBeFn (str, exponents, args) -> (
      match resolve_must_be_fn mem str exponents args with
      | [ expr ] -> expr
      | children -> Multiply children)
  | VarsOrFn (str, exponents, arg) -> (
      match resolve_vars_or_fn mem str exponents arg with
      | [ expr ] -> expr
      | children -> Multiply children)

(** [resolve_must_be_vars mem str exponents] is a list of expressions
    representing a resolved string of variables. This would make up part of a
    Multiply node *)
and resolve_must_be_vars mem str exponents =
  (* If there are no exponents, this is simple *)
  if List.is_empty exponents then
    List.map (fun s -> Variable s) (explode_string str)
  (* If there are, this is more complex *)
    else
    let chars = explode_string str in
    let strlen = List.length chars in
    (* Exponents are only applied to the last variable *)
    (* Example: For ax^2, only x gets squared, not a*x *)
    let transform_to_node i s =
      if i < strlen - 1 then Variable s
      else
        Exponentiate (Variable s :: List.map (resolve_expression mem) exponents)
    in
    List.mapi transform_to_node chars

(** [resolve_must_be_fn mem str exponents args] is a list of expressions
    representing a resolved function call and preceding variables if they exist.
    Raises: [FnNotExist] if the function does not exist, [MalformedFnCall] if
    the number of arguments does not match the function definition *)
and resolve_must_be_fn mem str exponents args =
  (* [get_function str i] might be the function referenced at the end of the
     string. *)
  let rec get_function str i =
    (* Terminate *)
    if i = String.length str then None
    else
      (* Look for a function definition, shifting the name's index every time *)
      let n = String.sub str i (String.length str - i) in
      match Memory.get_function mem n with
      | None -> get_function str (i + 1)
      | Some f -> Some (n, f, String.sub str 0 i)
  in
  (* [get_function_arg_count fn] may be the number of arguments the function
     requires *)
  let get_function_arg_count = function
    | Macro (n, _) -> n
    | Native (n, _) -> n
    | Real (l, _) -> Some (List.length l)
  in
  (* Do the thing *)
  match get_function str 0 with
  | None -> raise (FnNotExist str)
  | Some (name, fn, remainder) -> (
      match get_function_arg_count fn with
      (* Validate argument counts *)
      | Some n when n <> List.length args ->
          raise
            (MalformedFnCall { name; expected = n; actual = List.length args })
      (* All good!!!!! *)
      | _ ->
          let node =
            FnInvocation (name, List.map (resolve_expression mem) args)
          in
          let exponents = List.map (resolve_expression mem) exponents in
          let node =
            if List.is_empty exponents then node
            else Exponentiate (node :: exponents)
          in
          resolve_must_be_vars mem remainder [] @ [ node ])

(** [resolve_vars_or_fn mem str exponents arg] is a list of expressions
    representing a resolved function call or sequence of variables. Raises:
    [MalformedFnCall] if the number of arguments does not match the function
    definition *)
and resolve_vars_or_fn mem str exponents arg =
  try resolve_must_be_fn mem str exponents [ arg ] with
  | MalformedFnCall call -> raise (MalformedFnCall call)
  | FnNotExist _ ->
      resolve_must_be_vars mem str exponents @ [ resolve_expression mem arg ]

(** [resolve_multiply_children mem exprs] is a list of expressions representing
    [exprs] resolved. *)
and resolve_mulitiply_children mem exprs =
  match exprs with
  (* For a string known to be a list of variables *)
  | MustBeVars (str, _, exponents) :: t ->
      resolve_must_be_vars mem str exponents @ resolve_mulitiply_children mem t
  (* For a string known to end with a function*)
  | MustBeFn (str, exponents, args) :: t ->
      resolve_must_be_fn mem str exponents args
      @ resolve_mulitiply_children mem t
  (* For a string that could be variables or a function *)
  | VarsOrFn (str, exponents, arg) :: t ->
      resolve_vars_or_fn mem str exponents arg
      @ resolve_mulitiply_children mem t
  (* For everything else *)
  | expr :: t -> resolve_expression mem expr :: resolve_mulitiply_children mem t
  | [] -> []
