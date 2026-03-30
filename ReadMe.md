## **LITHP Lexer \& Parser (OCaml)**

**Introduction**

This project implements a parser for the LITHP language using OCaml-Yacc and a lexer using Ocamllex. The parser takes tokens from the lexer and builds an Abstract Syntax Tree (AST) representing LITHP expressions.



**Code Structure**

types.ml → defines bigint, atom, and exp (AST)

\*\*i have included bignum module for reference 

lexer.mll → converts input into tokens

parser.mly → grammar rules and AST construction

main.ml → runs parser and prints AST



**Assumptions**

Input is valid LITHP code

Identifiers are alphanumeric (and may start with a digit but cannot be digits alone and not ending with a dot (for example, '1a' and '12.' are valid identifiers but '1234' is a number)) and may end with a dot

Comments starting with ; are ignored

Whitespace is ignored

' is treated as a symbol



**Design Decisions**

Used AST instead of parse tree for simplicity

Operators stored as Symb(name, arity)

Recursive list structure used for nested expressions

Types defined in types.ml to ensure consistency



**How to Run**

first make sure you are in the same directory as the files.

Generate files

&#x09;ocamlyacc parser.mly

&#x09;ocamllex lexer.mll

Compile

&#x09;ocamlc -c types.ml

&#x09;ocamlc -c parser.mli

&#x09;ocamlc -c parser.ml

&#x09;ocamlc -c lexer.ml

&#x09;ocamlc -c main.ml

Build and run

&#x09;ocamlc -o parser.exe types.cmo parser.cmo lexer.cmo main.cmo

&#x09;.\\parser.exe

Enter input then press Enter and press Ctrl + Z followed by Enter again.

Example

Input:

(+ 1 2)

Output:

L(\[A(Symb("+", 2)); A(Num(NonNeg(1))); A(Num(NonNeg(2)))])

To the run the test from the testcases.txt just copy it and paste it on the terminal at the enter the input stage.

