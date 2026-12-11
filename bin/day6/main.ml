let file = Sys.argv.(1)

(*hashtbl (num: list conn*)
(*find k wiht len v = 2*)
(*tbl with visited*)
(*at every level, 
get neghbour of current tbl -> check if visited+pop all visited, append in order*)
(*terminate once size of hashtbl starts dec -> more than half of square*)

let populate (acc : (string, string list) Hashtbl.t) (x : string) =
  let k = String.split_on_char '-' x |> List.hd in
  let v =
    String.split_on_char '-' x |> List.tl |> List.hd |> String.split_on_char ','
  in
  if Hashtbl.mem acc k then begin
    let old_value = Hashtbl.find acc k in
    Hashtbl.replace acc k (List.sort_uniq compare (v @ old_value))
  end
  else Hashtbl.add acc k v;
  v
  |> List.iter (fun x ->
      if Hashtbl.mem acc x then begin
        let old_value = Hashtbl.find acc x in
        Hashtbl.replace acc x (List.sort_uniq compare (v @ old_value))
      end
      else Hashtbl.add acc x [ k ]);

  acc
  |> Hashtbl.iter (fun (x, y) ->
      print_endline x;
      List.iter (fun a -> print_string a));
  acc

let gen_new_visited n =
  let visited =
    List.fold_left
      (fun acc x ->
        Hashtbl.add acc x ();
        acc)
      (Hashtbl.create 1000) n
  in
  visited

let dedup list =
  let visited = Hashtbl.create (List.length list) in
  list
  |> List.filter (fun x ->
      if Hashtbl.mem visited x then false
      else begin
        Hashtbl.add visited x ();
        true
      end)

let gen_new_neighbours tbl visited n =
  let new_neighbours =
    n
    |> List.fold_left
         (fun acc x ->
           let new_list = Hashtbl.find tbl x :: acc in
           new_list)
         []
    |> List.concat
    |> List.filter (fun x -> not (Hashtbl.mem visited x))
    |> dedup
  in
  new_neighbours

let rec bfs tbl (neighbours : string list) (visited : (string, _) Hashtbl.t) =
  let new_visited = gen_new_visited neighbours in
  let new_neighbours = gen_new_neighbours tbl new_visited neighbours in
  if List.length new_neighbours < List.length neighbours then neighbours
  else bfs tbl new_neighbours new_visited

let () =
  let input = Utils.read_whole_file file in
  let rows = String.split_on_char '\n' (String.trim input) in
  let tbl =
    rows |> List.fold_left (fun acc x -> populate acc x) (Hashtbl.create 10000)
  in
  let corners =
    tbl |> Hashtbl.to_seq
    |> Seq.filter (fun (k, v) -> List.length v = 2)
    |> List.of_seq
  in
  let diagonals =
    corners
    |> List.map (fun (corner, n) ->
        bfs tbl [ corner ] (Hashtbl.create (Hashtbl.length tbl)))
  in
  diagonals |> List.concat
  |> List.fold_left
       (fun acc x ->
         let new_tbl = Utils.inc_hashtbl acc x 1 in
         new_tbl)
       (Hashtbl.create 1000)
  |> Hashtbl.to_seq
  |> Seq.iter (fun (k, v) -> print_endline k)
(*
  |> Seq.filter (fun (k, v) -> v = 4)
  |> Seq.uncons |> print_endline
  *)
