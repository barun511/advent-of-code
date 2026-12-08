let file = "problem6.txt"

let read_input : string list =
  let file_text = In_channel.with_open_text file In_channel.input_all in
  file_text |> String.trim |> String.split_on_char '\n'

module IntMap = Map.Make (Int)
module IntSet = Set.Make (Int)

let add_edge_to_graph x y graph =
  match Hashtbl.find_opt graph x with
  | None -> Hashtbl.add graph x (ref [ y ])
  | Some l -> l := !l @ [ y ]

let build_graph_from_line line graph =
  let edge = String.split_on_char '-' line in
  match edge with
  | [ source; target_string ] ->
      let targets = String.split_on_char ',' target_string in
      List.iter
        (fun target ->
          add_edge_to_graph (int_of_string source) (int_of_string target) graph;
          add_edge_to_graph (int_of_string target) (int_of_string source) graph)
        targets
  | _ -> raise @@ invalid_arg "Impossible case"

let get_border_nodes ~graph =
  Hashtbl.to_seq graph
  |> Seq.filter (fun (k, v) -> List.length !v <= 3)
  |> Seq.map (fun (k, v) -> k)
  |> IntSet.of_seq

let print_int_list list =
  List.iter
    (fun l ->
      print_int l;
      print_newline ())
    list

let rec get_distance ~visited ~dist ~graph source target = 5

let rec bfs ~nodes ~visited ~graph ~depth =
  IntSet.iter (fun node -> Hashtbl.add visited node true) nodes;
  let next_nodes =
    IntSet.fold
      (fun node next_set ->
        let targets = Hashtbl.find graph node in
        IntSet.union next_set
        @@ IntSet.of_list
        @@ List.filter
             (fun target -> not @@ Hashtbl.mem visited target)
             !targets)
      nodes IntSet.empty
  in
  if List.length @@ IntSet.elements next_nodes == 1 then
    (List.hd @@ IntSet.elements next_nodes, depth)
  else bfs ~nodes:next_nodes ~visited ~graph ~depth:(depth + 1)

let rec count_paths_bfs ~nodes ~visited ~graph ~dp ~target =
  IntSet.iter (fun node -> Hashtbl.add visited node true) nodes;
  let next_nodes =
    IntSet.fold
      (fun node next_set ->
        let targets = !(Hashtbl.find graph node) in
        List.iter
          (fun target ->
            match Hashtbl.find_opt dp target with
            | None -> Hashtbl.add dp target (Hashtbl.find dp node)
            | Some v -> Hashtbl.replace dp target (Hashtbl.find dp node + v))
          targets;
        IntSet.union next_set
        @@ IntSet.of_list
        @@ List.filter (fun target -> not @@ Hashtbl.mem visited target) targets)
      nodes IntSet.empty
  in
  if IntSet.mem target next_nodes then ()
  else count_paths_bfs ~nodes:next_nodes ~visited ~graph ~target ~dp

let adhocbfs ~graph =
  let visited = Hashtbl.create 100 in
  let node = IntSet.of_list [ 2026 ] in
  let dp = Hashtbl.create 100 in
  Hashtbl.add dp 2026 1;
  count_paths_bfs ~nodes:node ~visited ~graph ~dp ~target:3;
  print_int @@ Hashtbl.find dp 3;
  ()

let solve =
  let input = read_input in
  let graph = Hashtbl.create 1000 in
  List.iter (fun line -> build_graph_from_line line graph) input;
  let border_nodes = get_border_nodes ~graph in
  let visited = Hashtbl.create 100 in
  let answer, depth = bfs ~nodes:border_nodes ~visited ~graph ~depth:0 in
  print_newline ();
  adhocbfs ~graph;
  print_newline ();
  print_int answer;
  print_newline ()
