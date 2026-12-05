let solve : (int * int -> int * int -> int) -> int =
  fun cmp ->
    let counter = Hashtbl.create 32 in

    let rec loop () =
      match In_channel.input_line In_channel.stdin with
      | Some line ->
          let _ = match int_of_string_opt (String.trim line) with
          | Some num ->
              Hashtbl.find_and_remove counter num
              |> Option.map ((+) 1)
              |> Option.value ~default:1
              |> Hashtbl.add counter num
          | None -> ()
          in
          loop ()
      | None -> ()
    in
    loop ();

    Hashtbl.to_seq counter
    |> List.of_seq
    |> List.sort cmp
    |> List.take 3
    |> List.map fst
    |> List.fold_left Int.mul 1
  ;;
;;


let () =
  let part_1 (_, u) (_, v) = v - u in
  let part_2 (_, u) (_, v) = u - v in

  let is_part_1 = match Array.length Sys.argv with
  | 2 -> 1 == int_of_string Sys.argv.(1)
  | _ -> true
  in

  (if is_part_1 then solve part_1 else solve part_2)
  |> Int.to_string
  |> print_endline
;;
