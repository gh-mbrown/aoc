open Days

let usage = "input day to run"
let day = ref 1
let speclist = [ "--day", Arg.Set_int day, "Select day to run" ]

exception NotImplemented

let format_path_get_answer func num =
  [ Sys.getcwd (); "/input/day"; Printf.sprintf "%02d" num; ".txt" ]
  |> String.concat ""
  |> func
;;

let () =
  Arg.parse speclist (fun x -> ()) usage;
  !day
  |> function
  | day when day = 1 -> day |> format_path_get_answer Day01.solve
  | _ -> raise NotImplemented
;;
