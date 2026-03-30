open Types

let string_of_bigint (sign, digits) =
let num = String.concat "" (List.map string_of_int digits) in
match sign with
| Neg -> "Neg(" ^ num ^ ")"
| NonNeg -> "NonNeg(" ^ num ^ ")"

let string_of_atom = function
| Num b -> "Num(" ^ string_of_bigint b ^ ")"
| Iden s -> "Iden(\"" ^ s ^ "\")"
| Symb (s, arity) ->
"Symb(\"" ^ s ^ "\", " ^ string_of_int arity ^ ")"

let rec string_of_exp = function
| A a -> "A(" ^ string_of_atom a ^ ")"
| L lst ->
"L([" ^ String.concat "; " (List.map string_of_exp lst) ^ "])"

let () =
let lexbuf = Lexing.from_channel stdin in
try
let result = Parser.program Lexer.token lexbuf in
print_endline (string_of_exp result)
with
| Parsing.Parse_error ->
let pos = lexbuf.lex_curr_p in
Printf.eprintf "Parse error at line %d, column %d\n"
pos.pos_lnum (pos.pos_cnum - pos.pos_bol)
