let file = "problem2.txt"

let read_input : string =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  String.trim file_text

module CharMap = Map.Make (Char)

let rainbow_map =
  let m : int CharMap.t =
    CharMap.(
      empty
      |> add 'r' 6
      |> add 'o' 1
      |> add 'y' 2
      |> add 'g' 3
      |> add 'b' 4
      |> add 'v' 5)
  in
  m

let value_of c = CharMap.find c rainbow_map

let calculate_distance c1 c2 =
  let i1 = value_of c1 in
  let i2 = value_of c2 in
  if i1 < i2 then i2 - i1 else 6 - i1 + i2

let rec calculate_value program answer =
  match program with
  | [] -> raise @@ invalid_arg "Can't have empty list"
  | [ a ] -> answer
  | a :: b :: rest ->
      calculate_value (b :: rest) (answer + calculate_distance a b)

let print_char_list c_list =
  List.iter
    (fun c ->
      print_char c;
      print_char ' ')
    c_list;
  print_newline ()

let reorder_program program =
  List.sort (fun a b -> value_of b - value_of a) program

let solve =
  let input_list =
    'r' :: (read_input |> String.to_seq |> List.of_seq |> reorder_program)
  in
  let answer = calculate_value input_list 0 in
  print_int answer;
  print_newline ()
