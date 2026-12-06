let file = "problem5.txt"

let read_input : string list =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  file_text |> String.trim |> String.split_on_char ' '

type instruction =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of (int * int)
  | Octal
  | Backspace

let get_int_of_string s pos =
  (int_of_char @@ String.get s pos) - int_of_char '0'

let parse_instruction (instruction : string) : instruction =
  let bare_instruction =
    Stringext.replace_all_assoc instruction [ ("[", ""); ("]", "") ]
  in
  match bare_instruction with
  | _ when bare_instruction |> int_of_string_opt |> Option.is_some ->
      Append (int_of_string bare_instruction)
  | _ when String.starts_with ~prefix:"*" bare_instruction ->
      Multiply (get_int_of_string bare_instruction 1)
  | _ when String.starts_with ~prefix:"/" bare_instruction ->
      Divide (get_int_of_string bare_instruction 1)
  | _ when String.contains bare_instruction '-' ->
      Replace
        ( get_int_of_string bare_instruction 0,
          get_int_of_string bare_instruction 3 )
  | "oct" -> Octal
  | "bksp" -> Backspace
  | _ -> raise @@ invalid_arg "Bad instruction"

let process_instruction instruction number =
  match instruction with
  | Append a -> int_of_string @@ string_of_int number ^ string_of_int a
  | Multiply m -> number * m
  | Divide m -> number / m
  | Replace (a, b) ->
      int_of_string
      @@ Stringext.replace_all ~pattern:(string_of_int a)
           ~with_:(string_of_int b) (string_of_int number)
  | Octal -> int_of_string @@ Printf.sprintf "%o" number
  | Backspace ->
      if number <= 9 then 0
      else
        int_of_string
        @@ String.sub (string_of_int number) 0
             (String.length (string_of_int number) - 1)

module IntSet = Set.Make (Int)

let print_set s =
  print_string "PRINTING SET";
  print_newline ();
  IntSet.iter
    (fun i ->
      print_int i;
      print_newline ())
    s;
  print_string "Finished printing set";
  print_newline ()

let print_instruction instruction =
  match instruction with
  | Append x -> print_string @@ "Append" ^ string_of_int x
  | Multiply x -> print_string @@ "Multiply" ^ string_of_int x
  | Divide x -> print_string @@ "Divide" ^ string_of_int x
  | Replace (a, b) ->
      print_string @@ "Replace" ^ string_of_int a ^ ":" ^ string_of_int b
  | Octal -> print_string @@ "Oct"
  | Backspace -> print_string @@ "BKSP"

let print_instructions instructions =
  List.iter
    (fun instruction ->
      print_instruction instruction;
      print_newline ())
    instructions

let apply_instructions_to_number instructions number =
  IntSet.of_list
  @@ List.map
       (fun instruction ->
         let new_number = process_instruction instruction number in
         if String.length @@ string_of_int new_number > 4 then number
         else new_number)
       instructions

let rec get_possible_numbers ?(depth = 0) instructions numbers =
  let next_numbers =
    IntSet.fold
      (fun number set ->
        IntSet.union set @@ apply_instructions_to_number instructions number)
      numbers IntSet.empty
  in
  if
    List.length @@ IntSet.elements next_numbers
    == List.length @@ IntSet.elements numbers
  then next_numbers
  else get_possible_numbers ~depth:(depth + 1) instructions next_numbers

let solve =
  let initial_numbers = IntSet.(empty |> add 0) in
  let parsed_instructions =
    List.map (fun s -> parse_instruction s) read_input
  in
  print_instructions parsed_instructions;
  let possible_numbers =
    get_possible_numbers parsed_instructions initial_numbers
  in
  let answer =
    IntSet.fold (fun number acc -> number + acc) possible_numbers 0
  in
  print_int answer;
  print_newline ()
