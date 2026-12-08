open Days

let usage = "input day to run"
let day = ref 1
let speclist = [ "--day", Arg.Set_int day, "Select day to run" ]

exception NotImplemented of string

let format_path_get_answer func num =
  func
    (String.concat "" [ Sys.getcwd (); "/input/day"; Printf.sprintf "%02d" num; ".txt" ])
;;

let () =
  Arg.parse speclist (fun x -> ()) usage;
  !day
  |> function
  | day when day = 1 -> format_path_get_answer Day01.solve day
  | day when day = 2 -> format_path_get_answer Day02.solve day
  | day when day = 3 -> format_path_get_answer Day03.solve day
  | day when day = 4 -> format_path_get_answer Day04.solve day
  | day -> raise (NotImplemented (Printf.sprintf "The day %d is not implemented yet" day))
;;
