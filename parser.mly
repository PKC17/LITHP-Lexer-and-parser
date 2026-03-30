%{
    open Types
%}

%token LEFTPAREN
%token RIGHTPAREN
%token SINGLEQUOTE
%token EOF

%token TRUE
%token NULL

%token <Types.bigint> NUMERAL
%token <string> CXR
%token <string> IDENTIFIER

%token PLUS
%token TIMES
%token MINUS
%token DIVISION
%token MODULUS

%token EQUAL
%token LESSTHAN
%token GREATERTHAN
%token LESSOREQUAL
%token GREATEROREQUAL
%token UNEQUAL

%token QUOTE
%token ATOM_KW
%token EQ
%token CONS
%token COND

%token LAMBDA
%token LABEL
%token DEFUN

%start program
%type <Types.exp> program
%type <Types.exp> expression
%type <Types.exp list> exprlist
%type <Types.atom> atom

%%

program:
    | expression EOF    { $1 }
;

expression:
    | atom                              { A $1 }
    | LEFTPAREN exprlist RIGHTPAREN     { L $2 }
    | NULL                              { L [] }
;

atom:
    | NUMERAL           { Num $1 }
    | TRUE              { Iden "t" }
    | IDENTIFIER        { Iden $1 }
    | SINGLEQUOTE       { Symb ("'", 1) }
    | CXR               { Symb ($1, 1) }
    | PLUS              { Symb ("+",   2) }
    | TIMES             { Symb ("*",   2) }
    | MINUS             { Symb ("-",   2) }
    | DIVISION          { Symb ("div", 2) }
    | MODULUS           { Symb ("mod", 2) }
    | EQUAL             { Symb ("=",   2) }
    | LESSTHAN          { Symb ("<",   2) }
    | GREATERTHAN       { Symb (">",   2) }
    | LESSOREQUAL       { Symb ("<=",  2) }
    | GREATEROREQUAL    { Symb (">=",  2) }
    | UNEQUAL           { Symb ("=/=", 2) }
    | QUOTE             { Symb ("quote", 1) }
    | ATOM_KW           { Symb ("atom",  1) }
    | EQ                { Symb ("eq",    2) }
    | CONS              { Symb ("cons",  2) }
    | COND              { Symb ("cond",  0) }
    | LAMBDA            { Symb ("lambda", 0) }
    | LABEL             { Symb ("label",  0) }
    | DEFUN             { Symb ("defun",  0) }
;

exprlist:
    |                           { [] }
    | exprlist expression       { $1 @ [$2] }
;

%%