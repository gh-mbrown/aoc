open Days
module M = Map.Make (Int)

exception NotImplemented of string

let usage = "input day to run"
let day = ref 1
let speclist = [ "--day", Arg.Set_int day, "Select day to run" ]

let days_funcs =
  [ 1, Day01.solve; 2, Day02.solve; 3, Day03.solve; 4, Day04.solve; 5, Day05.solve ]
  |> M.of_list
;;

let () =
  Arg.parse speclist ignore usage;
  Printf.sprintf "%s/input/day%02d.txt" (Sys.getcwd ()) !day |> M.find !day days_funcs
;;
