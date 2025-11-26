let input_dir = "input"


(** Reads the input file for a given challenge day to a string. *)
let read_input_to_string (day : int) (part : int) : string =
  let ch = open_in (Printf.sprintf "%s/day%02dp%02d.txt" input_dir day part) in
  let s = really_input_string ch (in_channel_length ch) in
  close_in ch;
  s


(** Helper function to drop the last line of a string list (such as from a
  list of lines in a file) if that last line is empty. *)
let drop_last_if_empty (lst : string list) : string list =
  let last_index = (List.length lst) - 1 in
  List.filteri (fun i s -> s <> "" && i <> last_index) lst


(** Reads the input file for a given challenge day to a string list of the
  lines in that input file. *)
let read_input_to_lines (day : int) (part : int) : string list =
  read_input_to_string day part
  |> String.split_on_char '\n'
  |> drop_last_if_empty
