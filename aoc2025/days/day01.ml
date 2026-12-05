open Utils

let parse_rotation str =
  Scanf.sscanf str "%c%d" (fun dir n ->
    match dir with
    | 'L' -> -n
    | 'R' -> n
    | _ -> failwith "Not a valid direction")
;;

let modulo a b = ((a mod b) + b) mod b

(* number of times the dial points at 0 while moving [delta] clicks from [pos] *)
let zero_passes pos delta =
  if delta >= 0 then (pos + delta) / 100 else (modulo (-pos) 100 - delta) / 100
;;

let part_one (pos, count) delta =
  let pos = modulo (pos + delta) 100 in
  pos, if pos = 0 then count + 1 else count
;;

let part_two (pos, count) delta = modulo (pos + delta) 100, count + zero_passes pos delta

let solve path =
  let rotations = path |> Io.read_file_lines |> List.map parse_rotation in
  rotations |> List.fold_left part_one (50, 0) |> snd |> Printf.printf "Part One: %d\n";
  rotations |> List.fold_left part_two (50, 0) |> snd |> Printf.printf "Part Two: %d\n"
;;
