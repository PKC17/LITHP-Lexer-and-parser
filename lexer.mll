	{
	open Types
	open Parser
    exception Bigint_invariant_violated
    let rec digit_invariant x = match x with
        [] -> true
        |dig::x'->if (dig<0 || dig>9) then false
                    else (digit_invariant x')
    let rec normalize x = match x with 
        [0]->[0]
        |0::x' -> (normalize x')
        |x' -> if (digit_invariant x') then x'
                else raise Bigint_invariant_violated  
    let string_to_int_list s = List.map (fun x-> Char.code x - Char.code '0') (List.of_seq (String.to_seq s))

    let string_to_bigint x = 
    	if (x.[0] = '-') then 
    		let magnitude_list = normalize (string_to_int_list (String.sub x 1 ((String.length x) -1)))
    			in
    		if (magnitude_list = [0]) then (NonNeg, [0])
    		else
    			(Neg, magnitude_list)
    	else (NonNeg, normalize (string_to_int_list x))   
}

let whitespace = [' ' '\t']+
let newline = '\n' | '\r' '\n'
let digit = ['0'-'9']
let integer = '-' digit+ | digit+
let alphanum = ['a'-'z' 'A'-'Z' '0'-'9'] 
let identifier = (alphanum+ '.' | alphanum+)

rule token = parse	
	   whitespace     {token lexbuf}
	| newline        {token lexbuf}
	| ';' [^ '\n']*  {token lexbuf}
	| "()" {NULL}
	| "(" {LEFTPAREN}
	| ')' {RIGHTPAREN}
	| '\'' {SINGLEQUOTE}
	| integer {NUMERAL (string_to_bigint (Lexing.lexeme lexbuf))}
	| "t" {TRUE}
	| '+' {PLUS}
	| '*' {TIMES}
	| '-' {MINUS}
	| "div" {DIVISION}
	| "mod" {MODULUS}
	| "=/=" {UNEQUAL}
	| '=' {EQUAL}
	| "<=" {LESSOREQUAL}
	| '<' {LESSTHAN}
	| ">=" {GREATEROREQUAL}
	| '>' {GREATERTHAN}
	| "quote" {QUOTE}
	| "atom" {ATOM_KW}
	| "eq" {EQ}
	| 'c' ['a' 'd']+ 'r' {CXR (Lexing.lexeme lexbuf)}
	| "cons" {CONS}
	| "cond" {COND}
	| "lambda" {LAMBDA}
	| "label" {LABEL}
	| "defun" {DEFUN}
	| identifier {IDENTIFIER (Lexing.lexeme lexbuf) }
	| eof {EOF}
	| _ {failwith ("Unknown character" ^ Lexing.lexeme lexbuf)}