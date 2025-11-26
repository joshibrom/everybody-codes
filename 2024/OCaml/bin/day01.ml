open OCaml.Ec_lib

let day = 1

let potionValue (c : char) : int =
  match c with
  | 'A' -> 0
  | 'B' -> 1
  | 'C' -> 3
  | 'D' -> 5
  | _ -> 0

let modifier2 (tup : (char * char)) : int =
  match tup with
  | ('x', a) | (a, 'x') -> potionValue a
  | (a, b) -> ((potionValue a) + 1) + ((potionValue b) + 1)

let modifier3 (tup : (char * char * char)) : int =
  match tup with
  | ('x', a, b) | (a, 'x', b) | (a, b, 'x') -> (match a = b with
    | true -> modifier2 (a, b)
    | false -> (potionValue a) + (potionValue b))
  | (a, b, c) -> ((potionValue a) + 2) + ((potionValue b) + 2) + ((potionValue c) + 2)

let rec toPairs (lst : char list) : (char * char) list =
  match lst with
  | a :: b :: rst -> (a, b) :: toPairs rst
  | _ -> []

let rec toTrios (lst : char list) : (char * char * char) list =
  match lst with
  | a :: b :: c :: rst -> (a, b, c) :: toTrios rst
  | _ -> []

let solve_p1 (s : string) : int =
  List.init (String.length s) (String.get s)
  |> List.map potionValue
  |> List.fold_left (+) 0

let solve_p2 (s : string) : int =
  List.init (String.length s) (String.get s)
  |> toPairs
  |> List.map modifier2
  |> List.fold_left (+) 0

  (*FOO*)
let solve_p3 (s : string) : int =
  List.init (String.length s) (String.get s)
  |> toTrios
  |> List.map modifier3
  |> List.fold_left (+) 0

let () =
  Printf.printf "\n------ Day %02d ------\n" day;
  let input = read_input_to_string day 1 in
  Printf.printf "Part 1: %d\n" (solve_p1 input);
  let input = read_input_to_string day 2 in
  Printf.printf "Part 2: %d\n" (solve_p2 input);
  let input = read_input_to_string day 3 in
  Printf.printf "Part 3: %d\n" (solve_p3 input);
