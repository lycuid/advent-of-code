let waypoints = "roygbv"

let part_1: string -> int =
  fun input ->
    let count = ref 0 in
    let stream = waypoints |> String.to_seq |> Seq.cycle |> ref in

    input
    |> String.to_seq
    |> Seq.iter (fun x ->
        stream := Seq.drop 1 !stream;
        let n =
          Seq.take_while (fun y -> incr count; x != y) !stream
          |> Seq.length
        in
        stream := Seq.drop n !stream);

    !count
;;

let part_2: string -> int =
  fun input ->
    let count = ref 0 in
    let freq = Array.make 26 0 in
    let n = String.length waypoints in

    let stream =
      waypoints
      (* get a reversed seq of the string. *)
      |> String.to_seq |> List.of_seq |> List.rev |> List.to_seq
      (* rotate left by 1. *)
      |> Seq.cycle |> Seq.drop (n-1) |> Seq.take n
    in

    input
    |> String.iter
        (fun ch ->
          let index = (Char.code ch) - (Char.code 'a') in
          freq.(index) <- freq.(index) + 1);

    let dist = ref 0 in
    stream
    |> Seq.iter
        (fun ch -> begin
          let index = ch |> Char.code |> Fun.flip Int.sub (Char.code 'a') in

          let f = freq.(index) in
          if f > 0 then begin
            count := (!count + (n - !dist)) +  (n * (f - 1));
            dist := 1;
          end else incr dist

        end);

    !count
;;

let () =
  let is_part_1 =
    match Array.length Sys.argv with
    | 2 -> int_of_string Sys.argv.(1) == 1
    | _ -> true
  in

  let input = In_channel.input_all In_channel.stdin |> String.trim in

  (if is_part_1 then part_1 input else part_2 input)
  |> Int.to_string
  |> print_endline
;;
