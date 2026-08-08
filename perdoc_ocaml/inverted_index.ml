(* Inverted index module for perdoc - OCaml version *)

type language = French | English

external stemmer_new : string -> 'a = "caml_stemmer_new"
external stemmer_stem : 'a -> string -> string = "caml_stemmer_stem"

let make_stemmer = function
  | French  -> stemmer_new "french"
  | English -> stemmer_new "english"

(* UTF-8 aware word iterator: yields lowercase ASCII words, skipping non-letter bytes *)
let next_word_pos text start =
  let len = String.length text in
  (* skip non-letter bytes *)
  let rec skip i =
    if i >= len then None
    else
      let c = Char.code text.[i] in
      (* ASCII letter *)
      if (c >= 65 && c <= 90) || (c >= 97 && c <= 122) then Some i
      (* UTF-8 lead byte of a multi-byte sequence: treat as word character *)
      else if c >= 0xC0 then Some i
      (* UTF-8 continuation byte: treat as part of current multi-byte char *)
      else if c >= 0x80 then Some i
      else skip (i + 1)
  in
  (* collect word bytes (ASCII letters + UTF-8 multi-byte sequences) *)
  let rec collect i =
    if i >= len then i
    else
      let c = Char.code text.[i] in
      if (c >= 65 && c <= 90) || (c >= 97 && c <= 122) then collect (i + 1)
      else if c >= 0x80 then collect (i + 1)  (* UTF-8 continuation/lead *)
      else i
  in
  match skip start with
  | None -> None
  | Some word_start ->
    let word_end = collect word_start in
    let raw = String.sub text word_start (word_end - word_start) in
    Some (String.lowercase_ascii raw, word_end)

let is_stop_word language word =
  match language with
  | French  -> Stop_words_fr.mem word
  | English -> Stop_words_en.mem word

let stem_text text language =
  let stemmer = make_stemmer language in
  let word_positions : (string, int list) Hashtbl.t = Hashtbl.create 64 in
  let pos = ref 0 in
  let idx = ref 0 in
  while !pos < String.length text do
    match next_word_pos text !pos with
    | None -> pos := String.length text
    | Some (word, next_pos) ->
      if String.length word > 1 && not (is_stop_word language word) then begin
        let stemmed = stemmer_stem stemmer word in
        let current = try Hashtbl.find word_positions stemmed with Not_found -> [] in
        Hashtbl.replace word_positions stemmed (!idx :: current)
      end;
      incr idx;
      pos := next_pos
  done;
  Hashtbl.fold (fun word positions acc -> (word, positions) :: acc) word_positions []

let search_inverted_index _ _ = []
