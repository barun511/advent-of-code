let file = "problem3.txt"

let read_input : char array array =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  file_text
  |> String.trim
  |> String.split_on_char '\n'
  |> Array.of_list
  |> Array.map (fun s -> Array.of_seq @@ String.to_seq s)

let get_points x y s d =
  [ (x, y); (x + d, y + s - d); (x + s, y + s - (2 * d)); (x + s - d, y - d) ]

let is_valid_point input x y =
  x >= 0 && y >= 0 && x < Array.length input && y < Array.length input.(0)

let print_pair_int_list list =
  List.iter
    (fun (x, y) ->
      print_char '(';
      print_int x;
      print_char ',';
      print_int y;
      print_char ')';
      print_newline ())
    list;
  print_newline ()

let does_rectangle_exist_at_point input x y s d =
  let points = get_points x y s d in
  let exists =
    List.for_all
      (fun (i, j) -> is_valid_point input i j && input.(i).(j) == '#')
      points
  in
  exists

let get_rectangle_count input x y side =
  let diff = List.of_seq @@ Seq.init side (fun i -> i) in
  let points =
    List.fold_left
      (fun a d ->
        if does_rectangle_exist_at_point input x y side d then a + 1 else a)
      0 diff
  in
  points

let rec calculate_rectangles input ?(side = 1) x y =
  match (x, y) with
  | _ when side > Array.length input -> 0
  | _ when input.(x).(y) != '#' -> 0
  | _ ->
      get_rectangle_count input x y side
      + calculate_rectangles input ~side:(side + 1) x y

let rec rectangle_iterate input =
  let rectangles = ref 0 in
  Array.iteri
    (fun i row ->
      Array.iteri
        (fun j cell ->
          rectangles := !rectangles + calculate_rectangles input i j)
        row)
    input;
  !rectangles

let solve =
  let input = read_input in
  let answer = rectangle_iterate input in
  print_int answer;
  print_newline ()
