open Utils

let get_largest size line =
  let lst = String.to_seq line |> List.of_seq in
  let len = List.length lst in
  let stack = Bytes.create len in
  let top = ref 0
  and drop = ref (len - size) in
  List.iter
    (fun c ->
       while !drop > 0 && !top > 0 && Bytes.get stack (!top - 1) < c do
         decr top;
         decr drop
       done;
       Bytes.set stack !top c;
       incr top)
    lst;
  let final = Bytes.sub_string stack 0 size in
  int_of_string_opt final
  |> function
  | Some i -> i
  | None -> failwith (Printf.sprintf "Failed to parse %s to a int" final)
;;

let solve path =
  let input = Io.read_file_lines path in
  List.map (get_largest 2) input
  |> List.fold_left ( + ) 0
  |> Printf.printf "Part One: %d\n";
  List.map (get_largest 12) input
  |> List.fold_left ( + ) 0
  |> Printf.printf "Part Two: %d\n"
;;
