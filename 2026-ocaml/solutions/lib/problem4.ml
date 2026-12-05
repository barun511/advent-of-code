let file = "problem4.txt"

let read_input : char array array =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  file_text
  |> String.trim
  |> String.split_on_char '\n'
  |> Array.of_list
  |> Array.map (fun s -> Array.of_seq @@ String.to_seq s)

module CharSet = Set.Make (Char)

let rec get_set barcode ?(index = 0) l =
  if index >= Array.length barcode then CharSet.empty
  else CharSet.add barcode.(index) @@ get_set barcode ~index:(index + l) l

let print_set s =
  List.iter
    (fun x ->
      print_char x;
      print_newline ())
    (CharSet.elements s)

let is_length_valid barcode length =
  let violating_element =
    List.find_opt
      (fun l ->
        let s = get_set barcode length ~index:l in
        let has_two_elements = s |> CharSet.elements |> List.length == 2 in
        let has_one_element = s |> CharSet.elements |> List.length == 1 in
        let has_question_mark = s |> CharSet.mem '?' in
        not (has_one_element || (has_two_elements && has_question_mark)))
      (List.init length Fun.id)
  in
  Option.is_none violating_element

let rec get_smallest_valid_length ?(length = 1) barcode =
  if length > Array.length barcode then -1000000000
  else
    match is_length_valid barcode length with
    | false -> get_smallest_valid_length ~length:(length + 1) barcode
    | true -> length

let solve =
  let barcodes = read_input in
  let barcode = Array.concat (List.of_seq @@ Array.to_seq barcodes) in
  (* I operated on all barcodes for part 1 *)
  let answers =
    Array.map (fun barcode -> get_smallest_valid_length barcode)
    @@ Array.of_list [ barcode ]
  in
  let sum = Array.fold_left (fun x v -> x + v) 0 answers in
  print_int sum;
  print_newline ()
