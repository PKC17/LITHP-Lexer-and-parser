open List;;
module Bignum  : sig 
    type sign 
    type bigint 
    type myBool
    val unary_negation : bigint->bigint
    val abs_value : bigint->bigint

    val equal : bigint->bigint->myBool
    val greater_than : bigint->bigint->myBool
    val less_than : bigint->bigint->myBool
    val greater_or_equal : bigint->bigint->myBool 
    val less_or_equal : bigint->bigint->myBool
     
    val pretty_print : bigint->string 
    val convert_to_bigint : int->bigint 

    val addition : bigint->bigint->bigint
    val multiplication : bigint->bigint->bigint
    val subtraction : bigint->bigint->bigint
    val remainder : bigint->bigint->bigint
    val quotient : bigint->bigint->bigint
    
end = struct

    type sign = Neg | NonNeg 
    (* Representation Invariant:
      bigint is represented as sign * int list
    - digits are 0–9
    - most significant digit first
    - no leading zeros
    - zero is (NonNeg, [0])
    - (Neg, [0]) not allowed
    *)
    type bigint = sign * int list
    type myBool = T | F
    (* exception to raise if there is a digit which is not between 0 and 9 *)
    exception Bigint_invariant_violated
    (* takes in an int list of a bigint and returns true if every digit is between 0 and 9 otherwise returns false *)
    let rec digit_invariant x = match x with
        [] -> true
        |dig::x'->if (dig<0 || dig>9) then false
                    else (digit_invariant x')
    (* takes in the int list of a bigint and removes any leading zeroes. If the reamining part is a valid bigint representation 
    then it returns the modified list else rasies exception *)
    let rec normalize x = match x with 
        [0]->[0]
        |0::x' -> (normalize x')
        |x' -> if (digit_invariant x') then x'
                else raise Bigint_invariant_violated
    (* takes in a bigint and returns  *)
    let unary_negation x = if (normalize (snd x) = [0]) then (NonNeg, [0]) 
        else
            let opposite_sign = if (fst x = Neg) then NonNeg else Neg
                in
            (opposite_sign, (normalize (snd x)))
    
    (* the magnitude of the bigint remains the same therefore the int list remains the same, just the sign changes to (or remains) NonNeg *)
    let abs_value x = (NonNeg, normalize (snd x))
    
    
    let to_myBool x = if (x = true) then T
                      else F

    (* takes in two bigint, compares their signs, if equal then compares both their int lists. if the lists are also equal only then return true otherwise returns false *)
    let equal x y = to_myBool (((fst x) = (fst y)) && ((normalize (snd x)) = (normalize (snd y))))
    (* takes in two bigint and returns true if x' is greater than y' *)
    let greater_than x' y' = match (fst x'), (fst y') with
        Neg, NonNeg -> F (* any negative number is always smaller than any non-negative number *)
        |NonNeg, Neg -> T (* any non-negative number is always greater than any negative number *)
        | _, _ ->  let (x, y) = (((fst x'), normalize (snd x')), ((fst y'), normalize (snd y'))) 
                        in
                    if ((List.length (snd x)) != (List.length (snd y)))
                        then
                            if ((fst x) = NonNeg)
                                then  to_myBool((List.length (snd x)) > (List.length (snd y)))
                            else 
                                to_myBool((List.length (snd x)) < (List.length (snd y)))
                    else if ((snd x) = (snd y)) 
                        then 
                            F
                    else 
                        let rec digit_comparision x y = match x,y with
                            [], []->false 
                            |(x1::x'), (y1::y') -> if (x1>y1) 
                                                    then 
                                                        true
                                                    else if (x1 < y1) then false
                                                    else (digit_comparision x' y' )
                            (* x and y must be of same length hence no need of other cases to match with*)
                            in
                        let comparision = digit_comparision (snd x) (snd y)
                            in
                        if ((fst x) = NonNeg) 
                            then to_myBool(comparision)
                        else to_myBool(not comparision)
    
    (* takes in two bigint, calls greater_than and equal and returns whether x>=y *)
    let greater_or_equal x y = match ((equal x y) , (greater_than x y)) with (*equal and greater_than themselves implement normalization*)
        (F, mybool) ->mybool
        |_ -> T

    (* takes in two bigint, calls greater_than and returns whether x<y *)
    let less_than x y = greater_than y x (*greater_than itself implements normalization*)

    (* takes in two bigint, calls greater_or_equal and returns whether x<=y *)
    let less_or_equal x y = greater_or_equal y x (*greater_or_equal itself implements normalization*)

    let pretty_print x = 
        let magnitude_string = fold_left (^) "" (map Int.to_string (normalize (snd x))) (*covers the case for 0 also *)
            in 
        if (fst x = Neg) 
            then ("-" ^ magnitude_string)
        else magnitude_string

    let convert_to_bigint x = 
        if (x = 0) then (NonNeg, [0])
        else
            let rec magnitude_list_builder list partial_x =  
                if (partial_x>0) 
                    then magnitude_list_builder ((partial_x mod 10) :: list) (partial_x/10)
                else (normalize list)  
            in 
                if (x>=0) then (NonNeg, (magnitude_list_builder [] x))
                else (Neg, (magnitude_list_builder [] (-x)))    
    
    (* adds two bigint with same sign and return the magnituge (that is just the int list and not the sign ) *)
    let addition_same_sign_only x_list y_list = 
        let rec helper_addition x y carry answer = match x,y with 
            [], [] -> if (carry>0) then (carry::answer) 
                        else answer
            |[], (y1::y') -> helper_addition [] y' ((carry+y1)/10) (((carry+y1) mod 10)::answer) 
            |(x1::x'), [] -> helper_addition  x' [] ((carry+x1)/10) (((carry+x1) mod 10)::answer) 
            |(x1::x'), (y1::y') -> helper_addition x' y' ((carry+x1+y1)/10) ( ((carry+x1+y1) mod 10)::answer) 
            in
        helper_addition (rev (normalize x_list)) (rev (normalize y_list)) 0 []
    
    (* it is called such that actual x (not reversed) >= actual y (not reversed) is always true *)
    (* takes in reversed lists and returns correct subtracted list *)
    let rec helper_subtraction x_list y_list borrow answer = 
            match x_list, y_list with 
            [], [] -> if (borrow>0) then x_list (*this case may occur when quotient function calls it*)
                    else (normalize answer)
            |(x1::x'_list), [] -> helper_subtraction x'_list [] ((9 + borrow - x1) /10) (((10 + x1 -borrow) mod 10) :: answer) 
            |[], y1::y'-> failwith  "Subtraction invariant violated: larger number being subtracted from smaller number" 
            |(x1::x'_list), (y1::y'_list) -> helper_subtraction x'_list y'_list ((9 + borrow + y1 - x1 )/ 10) (((10 + x1 - y1 - borrow) mod 10) :: answer)

    (*val subtraction_same_only_sign : bigint -> bigint -> bigint. x and y both must be positive *)
    (* takes in two bigint returns subtracted bigint. calls helper_subtraction. *)
    let rec subtraction_same_sign_only x y = 
        let (sign, x', y') = if ((greater_or_equal x y) = T) then (NonNeg, (rev (normalize (snd x))), (rev (normalize (snd y))))
        else
            (Neg , (rev  (normalize (snd y))), (rev (normalize (snd x))))
        in
        (sign, (normalize (helper_subtraction x' y' 0 [])))

    (* takes in bigint and returns added bigint *)
    let addition x y = match (fst x), (fst y) with (*normalization is done in addition_same_sign_only and subtraction_same_sign_only*)
        sign_x , sign_y when sign_x = sign_y -> (sign_x, (addition_same_sign_only (snd x) (snd y)))
        |Neg, NonNeg ->  (subtraction_same_sign_only y (NonNeg, (snd x)))
        |NonNeg, Neg ->  (subtraction_same_sign_only x (NonNeg, (snd y)))

    (* takes in two bigint and returns subtracted bigint *)
    let subtraction x y = match (fst x), (fst y) with (*normalization is done in addition_same_sign_only and subtraction_same_sign_only*)
        NonNeg, Neg -> (NonNeg, (addition_same_sign_only (snd x) (snd y)))
        |Neg, NonNeg -> (Neg, (addition_same_sign_only (snd x) (snd y)))
        |NonNeg, NonNeg -> (subtraction_same_sign_only x y)
        |Neg ,Neg -> (subtraction_same_sign_only ( NonNeg, (snd y)) ( NonNeg, (snd x)))   (* = (-y)-(-x) = x-y *)

    (* takes in a reversed list and a digit to be multiplid with, and returns the correct answer list *)
    let one_digit_multiplication x_list digit = 
        let rec helper_one_digit_multiplication x_list carry answer_list = match x_list with
        []-> if (carry > 0) 
            then 
                (carry::answer_list)
            else
                answer_list
        |x1::x'_list -> helper_one_digit_multiplication x'_list ((carry + (x1 * digit)) /10) (((carry + (x1 * digit)) mod 10) :: answer_list)  
            in
        helper_one_digit_multiplication x_list 0 []

    (* takes in two bigint and returns the multiplied bigint *)
    let multiplication x y = 
        if (((normalize (snd  x) ) = [0]) || ((normalize (snd y)) = [0])) 
            then (NonNeg, [0])
        else
            let (x', y') = ((rev (normalize (snd x))), (rev (normalize (snd y)))) 
                in
            let rec helper_multiplication x_multiplier y answer = match y with
                []->answer
                |y1::y' -> helper_multiplication (0::x_multiplier) y' (addition_same_sign_only (one_digit_multiplication x_multiplier y1) (answer)) 
            in
            let magnitude = helper_multiplication x' y' []
            in
            if ((fst x) = (fst y)) 
                then (NonNeg, magnitude)
            else 
                (Neg, magnitude)

    exception Zero_division_error

    (* takes in two reversed lists and output the correct answer list *)
    let subtraction_for_quotient x_list_reversed y_list_reversed = (normalize (helper_subtraction x_list_reversed y_list_reversed 0 []))

    (* takes in two bigint and returns the quotient bigint. it uses normalization and calls subtraction_for_quotient which in turn calls helper_subtraction  *)
    let quotient x y = 
        let (nx, ny) =((normalize (snd x)), (normalize (snd y)))
        in
        if (ny = [0]) (*normalized version ensures no leading zeroes*)
            then raise Zero_division_error
        else if ((less_than (NonNeg, nx) (NonNeg, ny)) = T) 
            then 
                (NonNeg, [0])
        else 
            let difference_in_length = ((List.length nx) - (List.length ny))
            in
            let (x', y', y_org_rev) =   
                if (difference_in_length > 0)
                    then
                        ((rev nx), (rev (ny @ (List.init difference_in_length (fun z -> 0)))), (rev ny))
                    else    
                        ((rev nx), (rev ny), (rev ny))
            in 
            (* takes in reversed lists x' and y' and subtracts y' from x' (by calling subtraction_for_quotient which actually returns normalized version of (reverse of x - reverse of y)) 
            till more cannot be subtracted such that x' remains non-negative and returns (reverse of what remains of x', the number of times y' can be subtracted from x') *)
            let rec subtraction_repeated x_rev y_rev count = 
                if ((less_than (NonNeg, (rev x_rev)) (NonNeg, (rev y_rev))) = T) then (x_rev, count)
                else
                    subtraction_repeated (rev (subtraction_for_quotient x_rev y_rev)) y_rev (count+1) 
            in
            (* returns the reversed quotient *)
            let rec helper_quotient x y answer_list y_org_rev = 
                match y with
                    y' when y'= y_org_rev -> let (rem, quot) = (subtraction_repeated x y 0) 
                                                in (quot::answer_list)
                    |_::y' -> let (rem, quot) = (subtraction_repeated x y 0)
                        in
                        helper_quotient rem y' (quot::answer_list) y_org_rev
                    (* helper quotient is never called for y=[] so no need for an empty match case *)
            in
            let quotient_list = helper_quotient x' y' [] y_org_rev (*this quotient needs to be reversed*)
            in
            let q = normalize (rev quotient_list) 
            in
            if (q = [0]) then (NonNeg, [0])
            else if ((fst x) = (fst y)) then (NonNeg, q)
            else (Neg, q)
                
    (* takes in two bigint and returns the remainder bigint *)
    let remainder x y = subtraction x (multiplication y (quotient x y)) (* = (x - (y * (x/y))) *)
end
