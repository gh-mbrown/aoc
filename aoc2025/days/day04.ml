open Utils

module M = Map.Make (struct
    type t = int * int

    let compare = compare
  end)

let positions = [ -1, -1; -1, 0; -1, 1; 0, -1; 0, 1; 1, -1; 1, 0; 1, 1 ]

let parse_bails i line =
  let rec aux lst j =
    if j >= String.length line
    then lst
    else if line.[j] = '@'
    then aux (((i, j), ()) :: lst) (j + 1)
    else aux lst (j + 1)
  in
  aux [] 0
;;

let part_one bails =
  M.partition
    (fun (row, col) _ ->
       List.filter (fun (i, j) -> M.mem (row + i, col + j) bails) positions
       |> List.length
       |> ( > ) 4)
    bails
;;

let part_two bails =
  let rec aux n m =
    let t, f = part_one m in
    let len = M.cardinal t in
    if len = 0 then n else aux (n + len) f
  in
  aux 0 bails
;;

let solve path =
  let bails =
    Io.read_file_lines path |> List.mapi parse_bails |> List.flatten |> M.of_list
  in
  let t, f = part_one bails in
  let len = M.cardinal t in
  Printf.printf "Part One: %d\n" len;
  part_two f |> ( + ) len |> Printf.printf "Part Two: %d\n"
;;
