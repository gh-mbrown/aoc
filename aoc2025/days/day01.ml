open Utils

type direction =
  | Left
  | Right

let string_of_direction = function
  | Left -> "Left"
  | Right -> "Right"
;;

let direction_of_char = function
  | 'L' | 'l' -> Left
  | 'R' | 'r' -> Right
  | _ -> failwith "Not a valid direction"
;;

type record =
  { dir : direction
  ; hund : int
  ; dec : int
  }

let parse line =
  line
  |> String.length
  |> function
  | len when len > 3 ->
    { dir = String.get line 0 |> direction_of_char
    ; hund = String.sub line 1 (len - 1 - 2) |> int_of_string
    ; dec = String.sub line (len - 2) 2 |> int_of_string
    }
  | len when len <= 3 ->
    { dir = String.get line 0 |> direction_of_char
    ; hund = 0
    ; dec = String.sub line 1 (len - 1) |> int_of_string
    }
  | _ -> failwith "unreachable"
;;

let part_one (acc, count) record =
  record.dir
  |> (function
   | Left -> acc - record.dec
   | Right -> acc + record.dec)
  |> function
  | i when i > 100 -> i - 100, count
  | i when i < 0 -> i + 100, count
  | i when i = 0 || i = 100 -> i, count + 1
  | i -> i, count
;;

let part_two (acc, count) record =
  record.dir
  |> (function
   | Left -> acc - record.dec
   | Right -> acc + record.dec)
  |> function
  | i when i > 99 -> i - 100, count + record.hund + 1
  | i when i < 0 -> i + 100, count + record.hund + 1
  | i -> i, count + record.hund
;;

let solve path =
  path
  |> Io.read_file_lines
  |> List.map parse
  |> fun x ->
  x |> List.fold_left part_one (50, 0) |> snd |> Printf.printf "Part One: %d\n";
  x |> List.fold_left part_two (50, 0) |> snd |> Printf.printf "Part Two: %d\n"
;;
