let file = "problem7.txt"

let read_input : string list =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  file_text |> String.trim |> String.split_on_char '\n'

type instruction =
  | Point of (int * int)
  | Relative of (int * int * char)
  | Between of (char * char)
