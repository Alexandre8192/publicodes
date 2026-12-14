open Sedlexing
open Base
open Tokens
open Utils
open Utils.Output

type lexing_context = Reference | Expression [@@deriving show]

let code_buffer : Buffer.t option ref = ref None
(*
let start_pos : (Lexing.position * Lexing.position) ref =
  ref (Lexing.dummy_pos, Lexing.dummy_pos) *)

(* Spaces *)
let space_plus = [%sedlex.regexp? Plus white_space]

let eol = [%sedlex.regexp? Opt '\r', '\n']

let hspace = [%sedlex.regexp? Sub (white_space, Chars "\n\r")]

(* Chars *)
let digit = [%sedlex.regexp? '0' .. '9']

let letter = [%sedlex.regexp? 'a' .. 'z' | 'A' .. 'Z' | 0x00C0 .. 0x017F]

(* a ,°$%²_\ *)

let symbol = [%sedlex.regexp? Utf8 (Chars ",°$%²_\"«»'" | Chars "€")]

let char = [%sedlex.regexp? letter | symbol | digit]

let any_char = [%sedlex.regexp? Utf8 (char | Chars "+-#.,")]

(* Number *)
let mantissa =
  [%sedlex.regexp? Plus digit, Star ('_', Plus digit), Opt ('.', Plus digit)]

let scientific =
  [%sedlex.regexp? mantissa, Chars "eE", Opt (Chars "+-"), Plus digit]

let number = [%sedlex.regexp? mantissa | scientific]

let unit_symbol =
  [%sedlex.regexp? Utf8 ('$' | sc (* Currencies *) | Chars "°%")]

let unit_identifier =
  [%sedlex.regexp? letter, Star any_char, Star (hspace, char, Star any_char)]

let unit_expr =
  [%sedlex.regexp?
    ( (unit_symbol | '/', unit_identifier | unit_identifier)
    , Star (Opt hspace, Chars "./", unit_identifier) )]

(* RuleName *)
let rule_name =
  [%sedlex.regexp? letter, Star any_char, Star (hspace, char, Star any_char)]

let string = [%sedlex.regexp? '"', Star any, '"']

let symbol = [%sedlex.regexp? '\'', Star any, '\'']

let date =
  [%sedlex.regexp?
    Opt (Rep (digit, 2), '/'), Rep (digit, 2), '/', Rep (digit, 4)]

exception Invalid_token of Err.t

(* The grammar restricts underscores before Float.of_string_opt ignores them.
   A zero result is valid only if the mantissa itself was zero. *)
let number_value literal =
  let rec zero_mantissa i =
    i = String.length literal
    ||
    match literal.[i] with
    | 'e' | 'E' ->
        true
    | '0' | '.' | '_' ->
        zero_mantissa (i + 1)
    | _ ->
        false
  in
  match Float.of_string_opt literal with
  | Some n
    when Float.is_finite n && ((not (Float.equal n 0.)) || zero_mantissa 0) ->
      n
  | _ ->
      raise (Invalid_token Err.expr_lex_number_out_of_range)

(* An identifier can consume the whole exponent and its suffix, even a
   second number as in "5e10 2". Split with the same grammar on a local
   buffer to preserve the original token's span. *)
let number_with_unit lexbuf =
  let parts = from_uchar_array (lexeme lexbuf) in
  let has_exponent =
    match%sedlex parts with
    | scientific ->
        true
    | mantissa ->
        false
    | _ ->
        assert false
  in
  let literal = Utf8.lexeme parts in
  let prefix_len = lexeme_length parts in
  ( if has_exponent then
      match%sedlex parts with
      | hspace, unit_expr, eof ->
          ()
      | hspace ->
          raise (Invalid_token Err.expr_lex_invalid_expression)
      | _ ->
          raise (Invalid_token Err.expr_lex_ambiguous_suffix) ) ;
  let start =
    if Uchar.equal (lexeme_char lexbuf prefix_len) (Uchar.of_char ' ') then
      prefix_len + 1
    else prefix_len
  in
  let unit = Utf8.sub_lexeme lexbuf start (lexeme_length lexbuf - start) in
  NUMBER (number_value literal, Some unit)

let update_acc (lexbuf : lexbuf) : unit =
  let _ = Utf8.lexeme lexbuf in
  ()

(* match !code_buffer with
  | None -> failwith "Lexer update outside of a lexing context"
  | Some buf -> Buffer.add_string buf (Utf8.lexeme lexbuf) *)

(** [lex_one lexbuf] tokenizes the input [lexbuf] and returns the next token.
    This function recursively processes the input stream, skipping whitespace
    and recognizing patterns for numbers, strings, operators, keywords, dates,
    and rule names.

    @param lexbuf The lexing buffer to tokenize
    @return The next token in the input stream
    @raise Invalid_token if an unrecognized or malformed token is encountered *)
let rec lex_one (lexbuf : lexbuf) : Tokens.t Mark.pos =
  let with_pos token =
    let start_pos, end_pos = Sedlexing.lexing_positions lexbuf in
    (* Asserts it has a valid filename. *)
    let file = File.of_string_exn start_pos.pos_fname in
    let pos =
      Pos.
        { file
        ; start_pos= Pos.Point.of_position start_pos
        ; end_pos= Pos.Point.of_position end_pos }
    in
    Mark.mk_pos ~pos token
  in
  match%sedlex lexbuf with
  | space_plus ->
      update_acc lexbuf ; lex_one lexbuf
  | "+" ->
      update_acc lexbuf ; with_pos ADD
  | "-" ->
      update_acc lexbuf ; with_pos SUB
  | "*" ->
      update_acc lexbuf ; with_pos MUL
  | "/" ->
      update_acc lexbuf ; with_pos DIV
  | "//" ->
      update_acc lexbuf ; with_pos FLOORDIV
  | "/%" ->
      update_acc lexbuf ; with_pos MOD
  | "**" ->
      update_acc lexbuf ; with_pos POW
  | ">" ->
      update_acc lexbuf ; with_pos GT
  | "<" ->
      update_acc lexbuf ; with_pos LT
  | ">=" ->
      update_acc lexbuf ; with_pos GTE
  | "<=" ->
      update_acc lexbuf ; with_pos LTE
  | "=" ->
      update_acc lexbuf ; with_pos EQ
  | "!=" ->
      update_acc lexbuf ; with_pos NEQ
  | "(" ->
      update_acc lexbuf ; with_pos LPAREN
  | ")" ->
      update_acc lexbuf ; with_pos RPAREN
  | " . " ->
      update_acc lexbuf ; with_pos DOT
  | "oui" ->
      update_acc lexbuf ; with_pos (BOOLEAN true)
  | "non" ->
      update_acc lexbuf ; with_pos (BOOLEAN false)
  | date -> (
      update_acc lexbuf ;
      lexbuf |> Utf8.lexeme |> String.split ~on:'/'
      |> function
      | [mm; yyyy] ->
          with_pos (DATE_LITERAL (`Month (Int.of_string mm, Int.of_string yyyy)))
      | [dd; mm; yyyy] ->
          with_pos
            (DATE_LITERAL
               (`Day (Int.of_string dd, Int.of_string mm, Int.of_string yyyy))
            )
      | _ ->
          raise (Invalid_token Err.expr_lex_invalid_expression) )
  (* On equal-length matches, prefer the complete number to a unit like e10. *)
  | number ->
      with_pos (NUMBER (number_value (Utf8.lexeme lexbuf), None))
  | number, Opt hspace, unit_expr ->
      with_pos (number_with_unit lexbuf)
  | string ->
      update_acc lexbuf ;
      let str =
        String.drop_suffix (String.drop_prefix (Utf8.lexeme lexbuf) 1) 1
      in
      with_pos (STRING str)
  | symbol ->
      update_acc lexbuf ;
      let str =
        String.drop_suffix (String.drop_prefix (Utf8.lexeme lexbuf) 1) 1
      in
      with_pos (SYMBOL str)
  | rule_name ->
      update_acc lexbuf ;
      with_pos (RULE_NAME (Utf8.lexeme lexbuf))
  | eof ->
      update_acc lexbuf ; with_pos EOF
  | _ ->
      raise (Invalid_token Err.expr_lex_invalid_expression)

let lex (source : string Mark.pos) : Tokens.t Mark.pos list Output.t =
  let publicodes = Mark.remove source in
  let pos = Mark.pos source in
  let lexbuf = Utf8.from_string publicodes in
  let point = Pos.Point.to_position ~file:pos.file pos.start_pos in
  Sedlexing.set_position lexbuf point ;
  Sedlexing.set_filename lexbuf point.pos_fname ;
  let rec lex_loop acc =
    try
      let token = lex_one lexbuf in
      match Mark.remove token with
      | EOF ->
          return (List.rev (token :: acc))
      | _ ->
          lex_loop (token :: acc)
    with Invalid_token (code, message) ->
      let token_pos =
        let start_pos, end_pos = Sedlexing.lexing_positions lexbuf in
        Pos.
          { file= pos.file
          ; start_pos= Pos.Point.of_position start_pos
          ; end_pos= Pos.Point.of_position end_pos }
      in
      fatal_error ~pos:token_pos ~kind:`Lex ~code message
  in
  lex_loop []
