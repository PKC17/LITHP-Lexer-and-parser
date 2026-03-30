type sign = Neg | NonNeg
type bigint = sign * int list

type atom =
| Num  of bigint
| Symb of string * int
| Iden of string

type exp =
| A of atom
| L of exp list
