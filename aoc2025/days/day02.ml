open Utils

let parse lst =
  List.concat_map (String.split_on_char ',') lst
  |> List.filter (fun s -> String.trim s <> "")
  |> List.map (fun str -> Scanf.sscanf str " %d-%d" (fun first last -> first, last))
;;

let rec pow10 = function
  | 0 -> 1
  | n -> 10 * pow10 (n - 1)
;;

let num_digits n =
  let rec aux acc n = if n < 10 then acc else aux (acc + 1) (n / 10) in
  aux 1 n
;;

(* Sum of all L-digit numbers in [lo, hi] made of a block of [period] digits
   repeated L/period times. Such numbers are p * r with p a [period]-digit
   number and r = (10^L - 1) / (10^period - 1), so the sum is r times an
   arithmetic series over p. *)
let sum_periodic len period lo hi =
  let r = (pow10 len - 1) / (pow10 period - 1) in
  let p_lo = max (pow10 (period - 1)) ((lo + r - 1) / r) in
  let p_hi = min (pow10 period - 1) (hi / r) in
  if p_lo > p_hi then 0 else r * ((p_lo + p_hi) * (p_hi - p_lo + 1) / 2)
;;

let prime_factors n =
  let rec aux acc d n =
    if n = 1
    then List.rev acc
    else if d * d > n
    then List.rev (n :: acc)
    else if n mod d = 0
    then (
      let rec strip n = if n mod d = 0 then strip (n / d) else n in
      aux (d :: acc) (d + 1) (strip n))
    else aux acc (d + 1) n
  in
  aux [] 2 n
;;

(* Part two: numbers that are some block repeated at least twice. A number
   of length L qualifies iff it has period L/p for some prime p | L; the
   intersection over a set S of primes is period L/prod(S), so combine with
   inclusion-exclusion. *)
let sum_any_repeat len lo hi =
  let rec subsets sign prod = function
    | [] -> if prod = 1 then 0 else sign * sum_periodic len (len / prod) lo hi
    | p :: rest -> subsets sign prod rest + subsets (-sign) (prod * p) rest
  in
  subsets (-1) 1 (prime_factors len)
;;

let sum_half_repeat len lo hi =
  if len mod 2 = 0 then sum_periodic len (len / 2) lo hi else 0
;;

(* Split [first, last] by digit count and apply [f len lo hi] to each piece. *)
let sum_range f (first, last) =
  let rec aux acc len =
    let lo = max first (pow10 (len - 1)) in
    let hi = min last (pow10 len - 1) in
    if lo > last then acc else aux (acc + if lo <= hi then f len lo hi else 0) (len + 1)
  in
  aux 0 (num_digits first)
;;

let solve path =
  let ranges = path |> Io.read_file_lines |> parse in
  ranges
  |> List.fold_left (fun acc range -> acc + sum_range sum_half_repeat range) 0
  |> Printf.printf "Part One: %d\n";
  ranges
  |> List.fold_left (fun acc range -> acc + sum_range sum_any_repeat range) 0
  |> Printf.printf "Part Two: %d\n"
;;
