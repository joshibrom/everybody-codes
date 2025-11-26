open OCaml.Ec_lib

let day = 2

let to_parts (s : string) : (string list * string) =
  match Str.split (Str.regexp "\n\n") s with
  | [ws; ins] -> (List.nth (String.split_on_char ':' ws) 1 |> String.split_on_char ',', ins)
  | _ -> failwith "Bad input"

let do_p1 (s : string) : int =
  let (ws, ins) = to_parts s in
  String.split_on_char ' ' ins
  |> List.map (fun wrd -> List.map (fun w ->
      try Some (Str.search_forward (Str.regexp w) wrd 0)
      with Not_found -> None
    ) ws)
  |> List.flatten
  |> List.map Option.is_some
  |> List.map Bool.to_int
  |> List.fold_left (+) 0

let () =
  Printf.printf "\n------ Day %02d ------\n" day;
  let input = read_input_to_string day 1 in
  Printf.printf "Part 1: %d\n" (do_p1 input);
