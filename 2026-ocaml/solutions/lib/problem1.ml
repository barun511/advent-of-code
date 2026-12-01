let file = "problem1.txt"

let get_numbers : int list =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  let lines = String.split_on_char '\n' file_text in
  let integers =
    List.filter_map
      (fun s ->
        match s with
        | "" -> None
        | other -> Some (int_of_string other))
      lines
  in
  integers

module IntMap = Map.Make (Int)

let solve : unit =
  let freq_map : (int, int) Hashtbl.t = Hashtbl.create 1000 in
  let numbers = get_numbers in
  List.iter
    (fun (x : int) ->
      match Hashtbl.find_opt freq_map x with
      | None -> Hashtbl.replace freq_map x 1
      | Some v -> Hashtbl.replace freq_map x (v + 1))
    numbers;
  let sorted_frequencies =
    List.map (fun (k1, v1) -> k1)
    (* We changed v2 v1 to v1 v2, as part 2 was just reverse of part 1 *)
    @@ List.sort (fun (k1, v1) (k2, v2) -> Int.compare v1 v2)
    @@ List.of_seq @@ Hashtbl.to_seq freq_map
  in
  let answer =
    List.nth sorted_frequencies 0
    * List.nth sorted_frequencies 1
    * List.nth sorted_frequencies 2
  in
  print_int answer
