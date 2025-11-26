open OCaml

let day = 1

let () =
  Printf.printf "------ Day %02d ------\n" day;
  let input = Ec_lib.read_input_to_string day in
  Printf.printf "%s\n" input
