(* Inverted index module for perdoc - OCaml version *)

type language = French | English

(* Word stemming - simplified version *)
let next_word text =
  let rec find_word start i =
    if i >= String.length text then
      ("", i)
    else
      match text.[i] with
      | 'a'..'z' | 'A'..'Z' -> find_word start (i+1)
      | _ ->
          if i > start then
            (String.sub text start (i - start), i)
          else
            find_word (i+1) (i+1)
  in
  find_word 0 0

let stem_text text language =
  let rec process_text text pos words =
    if pos >= String.length text then
      List.rev words
    else
      let word, new_pos = next_word (String.sub text pos (String.length text - pos)) in
      if word = "" then
        List.rev words
      else
        (* Simple stemming - would use snowball algorithm in real implementation *)
        let stemmed = match language with
          | French -> word (* French stemming *)
          | English -> word (* English stemming *)
        in
        process_text text new_pos (stemmed :: words)
  in
  
  let words = process_text text 0 [] in
  
  (* Create word positions map *)
  let word_positions = Hashtbl.create (List.length words) in
  let _ = List.iteri (fun i word ->
    if String.length word > 1 then
      if Hashtbl.mem word_positions word then
        let positions = Hashtbl.find word_positions word in
        Hashtbl.replace word_positions word (i :: positions)
      else
        Hashtbl.add word_positions word [i]
  ) words
  in
  (* Convert to list of (word, positions) pairs *)
  Hashtbl.fold (fun word positions acc -> (word, positions) :: acc) word_positions []

let search_inverted_index _ _ =
  (* Simplified search - would need proper implementation *)
  []
