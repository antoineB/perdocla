(* Core module for perdoc - OCaml version with stdlib only *)

open Sqlite3

(* Types *)
type document = {
  id : int;
  created_at : string;
  filename : string;
  mimetype : string;
  title : string option;
}

(* A document can be composed of several files (e.g. several scanned
   pages); each one is stored, encrypted, as its own page row. *)
type page = {
  page_id : int;
  document_id : int;
  page_order : int;
  binary : string;
  content_length : int;
  key : string;
}

type language = French | English

(* Database helper functions *)
let db_exec_query (db : db) query params =
  let stmt = prepare db query in
  let _ = bind_values stmt (Array.to_list params) in
  let results = ref [] in
  while step stmt = Sqlite3.Rc.ROW do
    results := row_data stmt :: !results
  done;
  let _ = finalize stmt in
  List.rev !results

let db_exec_update (db : db) query params =
  let stmt = prepare db query in
  let _ = bind_values stmt (Array.to_list params) in
  let _ = step stmt in
  let changes = changes db in
  let _ = finalize stmt in
  changes

(* Database operations *)

(* Where the KDF parameters for a human-typed master key live. Unlike every
   other [setting] row this one is stored in the clear, because it is what
   turns the typed text into the key the others are encrypted with. *)
let kdf_setting_name = "kdf_params"

let read_setting db name =
  match db_exec_query db "SELECT value FROM setting WHERE name = ?" [| Data.TEXT name |] with
  | row :: _ -> row.(0) |> Data.to_string
  | [] -> None

(* Turns the master key typed by a user (see the GUI's [ask_master_key])
   into the actual AES-256 key, stretching it so that guessing it offline
   costs [Crypt.default_kdf_iterations] HMACs per attempt instead of a
   single AES-GCM open.

   Every database goes through the KDF: one with an existing [kdf_params]
   row derives with it, and one without gets a salt generated and stored on
   the spot. There is no fallback to using the typed text as the raw key.

   Key *files* never come through here - they are full-entropy random keys
   already (see [Crypt.read_key_file]) and gain nothing from stretching. *)
let master_key_of_passphrase db passphrase =
  match read_setting db kdf_setting_name with
  | Some params -> (
      match Crypt.kdf_params_of_string params with
      | Ok params -> Ok (Crypt.derive_key params passphrase)
      | Error _ as e -> e)
  | None ->
      if String.length passphrase < 8 then
        Error "The master key must be at least 8 characters long"
      else begin
        let params = Crypt.generate_kdf_params () in
        ignore (db_exec_update db "INSERT INTO setting(name, value) VALUES(?, ?)"
                  [| Data.TEXT kdf_setting_name; Data.TEXT (Crypt.kdf_params_to_string params) |]);
        Ok (Crypt.derive_key params passphrase)
      end

(* A 32-byte secret generated once and stored, wrapped under the master key,
   in [setting(name = setting_name)]. Indirecting through one of these
   (rather than wrapping many things with the master key directly) means a
   master-key change only has to re-wrap this single row: see [index_salt],
   [tag_key], [page_wrap_key] and [change_master_key]. *)
let get_or_create_master_wrapped_key db ~setting_name master_key =
  let result = db_exec_query db "SELECT value FROM setting WHERE name = ?" [| Data.TEXT setting_name |] in
  match result with
  | [] ->
      let _ = Crypt.use_dev_urandom () in
      let key = Mirage_crypto_rng.generate 32 in
      let cipher = Mirage_crypto.AES.GCM.of_secret master_key in
      let nonce = Mirage_crypto_rng.generate 12 in
      let encrypted_key = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce key in
      let encrypted_key_with_nonce = nonce ^ encrypted_key in
      ignore (db_exec_update db "INSERT INTO setting(name, value) VALUES(?, ?)"
                [| Data.TEXT setting_name; Data.TEXT encrypted_key_with_nonce |]);
      key
  | row :: _ ->
    (match row.(0) |> Data.to_string with
     | None -> failwith "Erreur de conversion SQL"
     | Some encrypted_key_with_nonce ->
       let nonce = String.sub encrypted_key_with_nonce 0 12 in
       let encrypted_key = String.sub encrypted_key_with_nonce 12 (String.length encrypted_key_with_nonce - 12) in
       let cipher = Mirage_crypto.AES.GCM.of_secret master_key in
       (match Mirage_crypto.AES.GCM.authenticate_decrypt ~key:cipher ~nonce encrypted_key with
        | Some key -> key
        | None -> failwith "Erreur de déchiffrement"))
  | exception _ -> failwith "Erreur de conversion SQL"

(* Every secret held wrapped under the master key, i.e. exactly the rows
   [change_master_key] has to re-wrap when the master key is rotated. Listed
   once, here, so that adding a secret cannot silently leave it behind on
   rotation - which would make it undecryptable afterwards. *)
let master_wrapped_setting_names = [ "index_salt"; "tag_key"; "page_wrap_key"; "fingerprint_key" ]

let get_or_create_index_salt db master_key =
  get_or_create_master_wrapped_key db ~setting_name:"index_salt" master_key

(* Keys the [page.sha256] de-duplication fingerprint (see
   [content_fingerprint]). Without it that column would be a plain hash of
   the *decrypted* page, letting anyone holding the database file test
   whether a document they already have is stored in it - defeating the
   point of encrypting the pages. *)
let get_or_create_fingerprint_key db master_key =
  get_or_create_master_wrapped_key db ~setting_name:"fingerprint_key" master_key

(* Wraps every page's own AES key (see [insert_document]/[add_page_to_document]),
   instead of the master key wrapping each of them directly. *)
let get_or_create_page_wrap_key db master_key =
  get_or_create_master_wrapped_key db ~setting_name:"page_wrap_key" master_key

(* Tries to find a date mentioned in [text] (typically the OCR output of a
   freshly added document) and returns it as "YYYY-MM-DD". Looks for an ISO
   date, a "DD month YYYY" French date, or a "DD/MM/YYYY"-style numeric date,
   in that order of trust, and returns the earliest match found in the text
   among whichever formats appear. *)
let extract_date_from_text text =
  let days_in_month y m =
    match m with
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | 4 | 6 | 9 | 11 -> 30
    | 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
    | _ -> 0
  in
  let is_valid_date y m d =
    y >= 1900 && y <= 2100 && m >= 1 && m <= 12 && d >= 1 && d <= days_in_month y m
  in
  (* Scans [text] with [re], validating each successive match with
     [extract] until one is accepted; returns its start position so
     candidates from different regexps can be compared by earliest
     occurrence in the text. On a failed validation, resumes past the
     whole rejected match (not just its start) so an invalid date like
     "31 fevrier 2021" isn't re-scanned as the deceptively valid
     "1 fevrier 2021". *)
  let find_first_valid re extract =
    let len = String.length text in
    let rec loop pos =
      if pos > len then None
      else
        match (try Some (Str.search_forward re text pos) with Not_found -> None) with
        | None -> None
        | Some start ->
          let match_end = Str.match_end () in
          (match extract () with
           | Some ymd -> Some (start, ymd)
           | None -> loop (max (start + 1) match_end))
    in
    loop 0
  in
  let re_iso = Str.regexp "\\([0-9][0-9][0-9][0-9]\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)" in
  let iso_match () =
    let y = int_of_string (Str.matched_group 1 text) in
    let m = int_of_string (Str.matched_group 2 text) in
    let d = int_of_string (Str.matched_group 3 text) in
    if is_valid_date y m d then Some (y, m, d) else None
  in
  let months = [
    "janvier", 1; "fevrier", 2; "février", 2; "mars", 3; "avril", 4; "mai", 5;
    "juin", 6; "juillet", 7; "aout", 8; "août", 8; "septembre", 9;
    "octobre", 10; "novembre", 11; "decembre", 12; "décembre", 12;
  ] in
  let months_pattern = String.concat "\\|" (List.map fst months) in
  let re_textual = Str.regexp_case_fold
    (Printf.sprintf "\\([0-9][0-9]?\\)[ \t]+\\(%s\\)[ \t]+\\([0-9][0-9][0-9][0-9]\\)" months_pattern) in
  let textual_match () =
    let d = int_of_string (Str.matched_group 1 text) in
    let month_name = String.lowercase_ascii (Str.matched_group 2 text) in
    let y = int_of_string (Str.matched_group 3 text) in
    match List.assoc_opt month_name months with
    | Some m when is_valid_date y m d -> Some (y, m, d)
    | _ -> None
  in
  (* The year is required to be 4 digits: a 2-digit year would make this
     pattern match plenty of dot/dash-separated numbers that aren't dates,
     e.g. a French phone number written "06.12.99.20.30". *)
  let re_numeric = Str.regexp "\\([0-9][0-9]?\\)\\([/.-]\\)\\([0-9][0-9]?\\)\\([/.-]\\)\\([0-9][0-9][0-9][0-9]\\)" in
  let numeric_match () =
    let d = int_of_string (Str.matched_group 1 text) in
    let sep1 = Str.matched_group 2 text in
    let m = int_of_string (Str.matched_group 3 text) in
    let sep2 = Str.matched_group 4 text in
    let y = int_of_string (Str.matched_group 5 text) in
    if sep1 = sep2 && is_valid_date y m d then Some (y, m, d) else None
  in
  let candidates =
    List.filter_map (fun x -> x)
      [ find_first_valid re_iso iso_match;
        find_first_valid re_textual textual_match;
        find_first_valid re_numeric numeric_match ]
  in
  match candidates with
  | [] -> None
  | first :: rest ->
    let (_, (y, m, d)) = List.fold_left
        (fun (best_pos, best_ymd) (pos, ymd) ->
           if pos < best_pos then (pos, ymd) else (best_pos, best_ymd))
        first rest
    in
    Some (Printf.sprintf "%04d-%02d-%02d" y m d)

(* Fingerprint of a page's plaintext, stored in [page.sha256] and used to
   recognise a file that is already in the database. Must be a collision
   resistant hash: a collision here makes a *different* document look like
   one already stored, so it is silently dropped. The stdlib's [Digest] is
   MD5 - where collisions are cheap to construct - so this goes through
   digestif instead, which is also what the inverted index uses.

   Keyed (see [get_or_create_fingerprint_key]) rather than a bare hash, so
   that the column cannot be used to confirm a guessed document without the
   master key. De-duplication still works: HMAC is deterministic, so the
   same content always yields the same fingerprint for a given database. *)
let content_fingerprint fingerprint_key content =
  Digestif.SHA256.(to_hex (hmac_string ~key:fingerprint_key content))

let insert_document db filename master_key no_index =
  let ic = open_in_bin filename in
  let content =
    let len = in_channel_length ic in
    let buf = Bytes.create len in
    really_input ic buf 0 len;
    close_in ic;
    Bytes.to_string buf
  in

  let sha256 = content_fingerprint (get_or_create_fingerprint_key db master_key) content in

  let existing = db_exec_query db
    "SELECT p.document_id
     FROM page AS p
     JOIN document AS d ON d.id = p.document_id
     WHERE p.sha256 = ?"
    [| Data.TEXT sha256 |]
  in
  match existing with
  | [] ->
      let guess_mime_from_extension filename =
        let ext =
          try
            let dot = String.rindex filename '.' in
            String.sub filename (dot + 1) (String.length filename - dot - 1)
          with Not_found -> ""
        in
        match String.lowercase_ascii ext with
        | "txt"          -> "text/plain"
        | "html"         -> "text/html"
        | "jpg" | "jpeg" -> "image/jpeg"
        | "png"          -> "image/png"
        | "pdf"          -> "application/pdf"
        | "json"         -> "application/json"
        | _              -> "application/octet-stream"
      in
      let mime_via_file filename =
        try
          let cmd = Printf.sprintf "file --brief --mime-type %s" (Filename.quote filename) in
          let ic = Unix.open_process_in cmd in
          let result =
            try
              let line = input_line ic in
              let _ = Unix.close_process_in ic in
              String.trim line
            with End_of_file ->
              let _ = Unix.close_process_in ic in
              ""
          in
          if String.length result > 0 then Some result else None
        with _ -> None
      in
      let file_cmd_available =
        try
          let ic = Unix.open_process_in "command -v file" in
          let line = try input_line ic with End_of_file -> "" in
          let _ = Unix.close_process_in ic in
          String.length (String.trim line) > 0
        with _ -> false
      in
      let mimetype =
        if file_cmd_available then
          match mime_via_file filename with
          | Some m -> m
          | None   -> guess_mime_from_extension filename
        else
          guess_mime_from_extension filename
      in

      let _ = db_exec_update db
        "INSERT INTO document(filename, mime_type) VALUES(?, ?)"
        [| Data.TEXT (Filename.basename filename); Data.TEXT mimetype |]
      in
      let id = last_insert_rowid db |> Int64.to_int in

      let _ = Crypt.use_dev_urandom () in
      let page_key = Mirage_crypto_rng.generate 32 in

      let cipher = Mirage_crypto.AES.GCM.of_secret page_key in
      let nonce = Mirage_crypto_rng.generate 12 in
      let encrypted_binary = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce content in
      let encrypted_content = nonce ^ encrypted_binary in

      let page_wrap_key = get_or_create_page_wrap_key db master_key in
      let wrap_cipher = Mirage_crypto.AES.GCM.of_secret page_wrap_key in
      let wrap_nonce = Mirage_crypto_rng.generate 12 in
      let encrypted_key = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:wrap_cipher ~nonce:wrap_nonce page_key in
      let encrypted_key_with_nonce = wrap_nonce ^ encrypted_key in

      ignore (db_exec_update db
        "INSERT INTO page(document_id, \"order\", binary, content_length, key, sha256)
         VALUES(?, ?, ?, ?, ?, ?)"
        [| Data.INT (Int64.of_int id);
           Data.INT 1L; Data.TEXT encrypted_content;
           Data.INT (Int64.of_int (String.length content)); Data.TEXT encrypted_key_with_nonce;
           Data.TEXT sha256 |]);

      if not no_index then begin
        let index_salt = get_or_create_index_salt db master_key in
        let text = Extract_text.extract_text filename French in
        let words = Inverted_index.stem_text text French in
        List.iter (fun (word, positions) ->
          if String.length word > 1 then
            let hmac_word = Digestif.SHA3_256.(to_raw_string (digest_string (index_salt ^ word))) in
            let positions_json = Yojson.Safe.to_string (`List (List.map (fun p -> `Int p) positions)) in
            ignore (db_exec_update db
              "INSERT INTO document_inverted_index(document_id, word, positions)
               VALUES(?, ?, ?)"
              [| Data.INT (Int64.of_int id); Data.BLOB hmac_word; Data.TEXT positions_json |])
        ) words;
        (match extract_date_from_text text with
         | Some date ->
           ignore (db_exec_update db "UPDATE document SET user_date = ? WHERE id = ?"
             [| Data.TEXT date; Data.INT (Int64.of_int id) |])
         | None -> ())
      end;

      `New id
  | row :: _ ->
      row.(0) |> Data.to_int |> function
      | Some id -> `Existing id
      | None -> failwith "Erreur de conversion SQL"

let get_first_page db document_id : page option =
  let results = db_exec_query db
    "SELECT id, document_id, \"order\", binary, content_length, key
     FROM page WHERE document_id = ? ORDER BY \"order\" ASC LIMIT 1"
    [| Data.INT (Int64.of_int document_id) |]
  in
  match results with
  | [] -> None
  | row :: _ ->
      Some {
        page_id = (match row.(0) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        document_id = (match row.(1) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        page_order = (match row.(2) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        binary = (match row.(3) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        content_length = (match row.(4) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        key = (match row.(5) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      }
  | exception _ -> None

let get_pages db document_id : page list =
  let results = db_exec_query db
    "SELECT id, document_id, \"order\", binary, content_length, key
     FROM page WHERE document_id = ? ORDER BY \"order\" ASC"
    [| Data.INT (Int64.of_int document_id) |]
  in
  List.map (fun row ->
      {
        page_id = (match row.(0) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        document_id = (match row.(1) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        page_order = (match row.(2) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        binary = (match row.(3) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        content_length = (match row.(4) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        key = (match row.(5) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      }
    ) results

let decrypt_page db page master_key =
  match (try Some (get_or_create_page_wrap_key db master_key) with Failure _ -> None) with
  | None -> Result.Error "Erreur de déchiffrement"
  | Some page_wrap_key ->
    let nonce = String.sub page.key 0 12 in
    let encrypted_key = String.sub page.key 12 (String.length page.key - 12) in
    let wrap_cipher = Mirage_crypto.AES.GCM.of_secret page_wrap_key in
    match Mirage_crypto.AES.GCM.authenticate_decrypt ~key:wrap_cipher ~nonce encrypted_key with
    | Some key ->
        let cipher = Mirage_crypto.AES.GCM.of_secret key in
        let nonce = String.sub page.binary 0 12 in
        let encrypted_binary = String.sub page.binary 12 (String.length page.binary - 12) in
        (match Mirage_crypto.AES.GCM.authenticate_decrypt ~key:cipher ~nonce encrypted_binary with
         | Some binary -> Result.Ok binary
         | None -> Result.Error "Erreur de déchiffrement")
    | None -> Result.Error "Erreur de déchiffrement"

(* A document may have several pages; consulting/exporting it always shows
   the first one, ordered by ["order"]. *)
let decrypt_first_page db document_id master_key =
  match get_first_page db document_id with
  | None -> Result.Error "Ce document n'a aucune page"
  | Some page -> decrypt_page db page master_key

let get_or_create_tag_key db master_key =
  get_or_create_master_wrapped_key db ~setting_name:"tag_key" master_key

(* Nonce derived from the tag key and plaintext so that the same tag always
   encrypts to the same ciphertext: needed for exact-match search and for
   [ON CONFLICT] dedup on the [tag.name] column. *)
let tag_nonce tag_key tag =
  String.sub Digestif.SHA256.(to_raw_string (digest_string (tag_key ^ tag))) 0 12

let add_tag db tag master_key =
  let tag_key = get_or_create_tag_key db master_key in
  let cipher = Mirage_crypto.AES.GCM.of_secret tag_key in
  let nonce = tag_nonce tag_key tag in
  let encrypted_tag = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce tag in
  let encrypted_tag_with_nonce = nonce ^ encrypted_tag in
  let _ = db_exec_update db "INSERT INTO tag(name) VALUES(?) ON CONFLICT DO NOTHING" [| Data.TEXT encrypted_tag_with_nonce |] in
  let result = db_exec_query db "SELECT id FROM tag WHERE name = ?" [| Data.TEXT encrypted_tag_with_nonce |] in
  match result with
  | [] -> None
  | row :: _ -> row.(0) |> Data.to_int
  | exception _ -> None

let add_tag_to_document db document_id tag master_key =
  match add_tag db tag master_key with
  | Some tag_id ->
      ignore (db_exec_update db "INSERT INTO tag_document(tag_id, document_id) VALUES(?, ?)"
        [| Data.INT (Int64.of_int tag_id); Data.INT (Int64.of_int document_id) |])
  | None -> ()

(* Tag names are stored encrypted (see [add_tag]); the nonce used for each
   one is stored alongside its ciphertext (see [get_or_create_tag_key]), so
   decrypting back never needs to guess the plaintext first. *)
let decrypt_tag_name cipher encrypted_tag_with_nonce =
  let nonce = String.sub encrypted_tag_with_nonce 0 12 in
  let encrypted_tag =
    String.sub encrypted_tag_with_nonce 12 (String.length encrypted_tag_with_nonce - 12)
  in
  Mirage_crypto.AES.GCM.authenticate_decrypt ~key:cipher ~nonce encrypted_tag

let list_tags db master_key =
  let tag_key = get_or_create_tag_key db master_key in
  let cipher = Mirage_crypto.AES.GCM.of_secret tag_key in
  let rows = db_exec_query db
    "SELECT tag.name, COUNT(tag_document.document_id) FROM tag \
     LEFT JOIN tag_document ON tag_document.tag_id = tag.id \
     GROUP BY tag.id" [||]
  in
  List.filter_map (fun row ->
      match row.(0) |> Data.to_string with
      | None -> None
      | Some encrypted_tag_with_nonce ->
        (match decrypt_tag_name cipher encrypted_tag_with_nonce with
         | None -> None
         | Some tag ->
           let count = row.(1) |> Data.to_int |> Option.value ~default:0 in
           Some (tag, count))
    ) rows
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

(* The (decrypted) names of every tag currently attached to [document_id]. *)
let document_tags db document_id master_key =
  let tag_key = get_or_create_tag_key db master_key in
  let cipher = Mirage_crypto.AES.GCM.of_secret tag_key in
  let rows = db_exec_query db
    "SELECT tag.name FROM tag \
     JOIN tag_document ON tag_document.tag_id = tag.id \
     WHERE tag_document.document_id = ?"
    [| Data.INT (Int64.of_int document_id) |]
  in
  List.filter_map (fun row ->
      match row.(0) |> Data.to_string with
      | None -> None
      | Some encrypted_tag_with_nonce -> decrypt_tag_name cipher encrypted_tag_with_nonce
    ) rows

let document_date db document_id =
  match db_exec_query db "SELECT user_date FROM document WHERE id = ?"
          [| Data.INT (Int64.of_int document_id) |] with
  | row :: _ -> row.(0) |> Data.to_string
  | [] -> None

(* --- TF-IDF tag suggestion ---
   Each tag's documents are pooled into one pseudo-document, giving a
   TF-IDF vector per tag; a candidate document gets its own TF-IDF vector
   the same way. Cosine similarity between the two then ranks how well a
   tag's vocabulary matches the document's. [word] below is always the
   HMAC'd stem stored in [document_inverted_index], never plaintext. *)

let index_term_count positions_json =
  match Yojson.Safe.from_string positions_json with
  | `List positions -> List.length positions
  | _ -> 0

let document_term_frequencies db document_id =
  let rows = db_exec_query db
      "SELECT word, positions FROM document_inverted_index WHERE document_id = ?"
      [| Data.INT (Int64.of_int document_id) |]
  in
  List.filter_map (fun row ->
      match row.(0) |> Data.to_string, row.(1) |> Data.to_string with
      | Some word, Some positions -> Some (word, index_term_count positions)
      | _ -> None
    ) rows

let tag_term_frequencies db tag_id =
  let rows = db_exec_query db
      "SELECT dii.word, dii.positions
       FROM document_inverted_index AS dii
       JOIN tag_document AS td ON td.document_id = dii.document_id
       WHERE td.tag_id = ?"
      [| Data.INT (Int64.of_int tag_id) |]
  in
  let counts : (string, int) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun row ->
      match row.(0) |> Data.to_string, row.(1) |> Data.to_string with
      | Some word, Some positions ->
        let count = index_term_count positions in
        let current = Option.value ~default:0 (Hashtbl.find_opt counts word) in
        Hashtbl.replace counts word (current + count)
      | _ -> ()
    ) rows;
  Hashtbl.fold (fun word count acc -> (word, count) :: acc) counts []

(* Number of distinct documents each of [words] occurs in, i.e. the raw
   material for their inverse document frequency. *)
let document_frequencies db words =
  if words = [] then []
  else
    let placeholders = String.concat ", " (List.map (fun _ -> "?") words) in
    let rows = db_exec_query db
        (Printf.sprintf
           "SELECT word, COUNT(DISTINCT document_id) FROM document_inverted_index \
            WHERE word IN (%s) GROUP BY word"
           placeholders)
        (Array.of_list (List.map (fun w -> Data.BLOB w) words))
    in
    List.filter_map (fun row ->
        match row.(0) |> Data.to_string, row.(1) |> Data.to_int with
        | Some word, Some df -> Some (word, df)
        | _ -> None
      ) rows

let indexed_document_count db =
  match db_exec_query db "SELECT COUNT(DISTINCT document_id) FROM document_inverted_index" [||] with
  | row :: _ -> Option.value ~default:0 (row.(0) |> Data.to_int)
  | [] -> 0

let tfidf_vector term_frequencies df_of total_documents =
  List.filter_map (fun (word, tf) ->
      match Hashtbl.find_opt df_of word with
      | None | Some 0 -> None
      | Some df ->
        let idf = log (float_of_int total_documents /. float_of_int df) in
        Some (word, float_of_int tf *. idf)
    ) term_frequencies

let cosine_similarity vector_a vector_b =
  let table_b = Hashtbl.create (List.length vector_b) in
  List.iter (fun (word, v) -> Hashtbl.replace table_b word v) vector_b;
  let dot = List.fold_left (fun acc (word, v) ->
      match Hashtbl.find_opt table_b word with
      | Some v2 -> acc +. (v *. v2)
      | None -> acc
    ) 0. vector_a
  in
  let norm vector = sqrt (List.fold_left (fun acc (_, v) -> acc +. (v *. v)) 0. vector) in
  let norm_a = norm vector_a and norm_b = norm vector_b in
  if norm_a = 0. || norm_b = 0. then 0.
  else dot /. (norm_a *. norm_b)

(* Ranks every tag not already on [document_id] by TF-IDF cosine similarity
   to it, highest first. Requires the document to have been indexed (i.e.
   not added with [--no-index]) and at least one existing tag to already
   have indexed documents of its own. *)
let suggest_tags_for_document db document_id master_key =
  let doc_tf = document_term_frequencies db document_id in
  if doc_tf = [] then []
  else begin
    let tag_key = get_or_create_tag_key db master_key in
    let cipher = Mirage_crypto.AES.GCM.of_secret tag_key in
    let total_documents = indexed_document_count db in
    let already_tagged =
      db_exec_query db "SELECT tag_id FROM tag_document WHERE document_id = ?"
        [| Data.INT (Int64.of_int document_id) |]
      |> List.filter_map (fun row -> row.(0) |> Data.to_int)
    in
    let tag_rows = db_exec_query db "SELECT id, name FROM tag" [||] in
    List.filter_map (fun row ->
        match row.(0) |> Data.to_int, row.(1) |> Data.to_string with
        | Some tag_id, Some encrypted_name when not (List.mem tag_id already_tagged) ->
          let tag_tf = tag_term_frequencies db tag_id in
          if tag_tf = [] then None
          else begin
            let words =
              List.sort_uniq compare (List.map fst doc_tf @ List.map fst tag_tf)
            in
            let df_of = Hashtbl.create (List.length words) in
            List.iter (fun (word, df) -> Hashtbl.replace df_of word df)
              (document_frequencies db words);
            let doc_vector = tfidf_vector doc_tf df_of total_documents in
            let tag_vector = tfidf_vector tag_tf df_of total_documents in
            let score = cosine_similarity doc_vector tag_vector in
            (match decrypt_tag_name cipher encrypted_name with
             | Some tag when score > 0. -> Some (tag, score)
             | _ -> None)
          end
        | _ -> None
      ) tag_rows
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  end

let update_date_to_document db document_id (date : string) =
  ignore (db_exec_update db "UPDATE document SET user_date = ? WHERE id = ?"
    [| Data.TEXT date; Data.INT (Int64.of_int document_id) |])

let update_title_to_document db document_id (title : string) =
  ignore (db_exec_update db "UPDATE document SET title = ? WHERE id = ?"
    [| Data.TEXT title; Data.INT (Int64.of_int document_id) |])

(* How many stemmed-word positions apart two matched query terms may be for
   a document to get the "terms are close together" ranking boost. *)
let search_proximity_window = 5

(* For a document already known to match the search (it has at least one of
   [hashed_stems]): how many of the distinct stems it actually contains, and
   the smallest distance (in stemmed-word positions) between two
   occurrences of two *different* matched stems. [max_int] means either
   fewer than two stems matched, or is otherwise not comparable - it just
   sorts after any document that does have a measurable distance. *)
let text_search_rank db document_id hashed_stems =
  let placeholders = String.concat ", " (List.map (fun _ -> "?") hashed_stems) in
  let rows = db_exec_query db
      (Printf.sprintf
         "SELECT positions FROM document_inverted_index WHERE document_id = ? AND word IN (%s)"
         placeholders)
      (Array.of_list (Data.INT (Int64.of_int document_id) :: List.map (fun h -> Data.BLOB h) hashed_stems))
  in
  let occurrences = List.map (fun row ->
      match row.(0) |> Data.to_string with
      | None -> []
      | Some json ->
        (match Yojson.Safe.from_string json with
         | `List positions -> List.filter_map (function `Int i -> Some i | _ -> None) positions
         | _ -> [])
    ) rows
  in
  let matched_count = List.length occurrences in
  let rec distinct_pairs = function
    | [] -> []
    | x :: rest -> List.map (fun y -> (x, y)) rest @ distinct_pairs rest
  in
  let min_distance =
    List.fold_left (fun best (positions_a, positions_b) ->
        List.fold_left (fun best pos_a ->
            List.fold_left (fun best pos_b -> min best (abs (pos_a - pos_b))) best positions_b
          ) best positions_a
      ) max_int (distinct_pairs occurrences)
  in
  (matched_count, min_distance)

(* A --date filter accepts a year ("2024"), a year and month ("2024-03"), or
   a full date ("2024-03-15"); each is matched against the corresponding
   truncation of the stored date. *)
let date_filter_condition date =
  let year_re = Str.regexp "^[0-9][0-9][0-9][0-9]$" in
  let month_re = Str.regexp "^[0-9][0-9][0-9][0-9]-[0-9][0-9]$" in
  let day_re = Str.regexp "^[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]$" in
  if Str.string_match day_re date 0 then ("date(d.user_date) = date(?)", date)
  else if Str.string_match month_re date 0 then ("strftime('%Y-%m', d.user_date) = ?", date)
  else if Str.string_match year_re date 0 then ("strftime('%Y', d.user_date) = ?", date)
  else failwith "Date mauvais format (attendu AAAA, AAAA-MM ou AAAA-MM-JJ)"

let search_documents db search_text date mime filename tags master_key : document list =
  let query = ref "SELECT d.id, d.created_at, d.filename, d.mime_type, d.title FROM document AS d" in
  let params = ref [] in
  let where_clause = ref false in
  (* Set when [search_text] is given: the hashed stems of the search
     phrase, used after the query runs to rank matches (see below). *)
  let ranking_stems = ref None in

  let add_condition ?(check_where = true) cond param =
    params := param :: !params;
    if check_where && not !where_clause then begin
      where_clause := true;
      query := !query ^ " WHERE " ^ cond;
    end else
      query := !query ^ " AND " ^ cond;
  in

  let add_join table cond =
    query := !query ^ " JOIN " ^ table ^ " ON " ^ cond
  in

  if tags <> [] then
    begin
      match master_key with
      | None -> failwith "No master key provided"
      | Some master_key ->
        let tag_key = get_or_create_tag_key db master_key in
        (* Each tag needs its own tag_document/tag join pair: a single shared
           join can only ever match one tag name per document row, which
           would make requiring several tags at once (AND) impossible. *)
        List.iteri (fun i tag ->
            let cipher = Mirage_crypto.AES.GCM.of_secret tag_key in
            let nonce = tag_nonce tag_key tag in
            let encrypted_tag = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce tag in
            let encrypted_tag_with_nonce = nonce ^ encrypted_tag in
            let td = Printf.sprintf "td%d" i in
            let t = Printf.sprintf "t%d" i in
            add_join (Printf.sprintf "tag_document AS %s" td) (Printf.sprintf "%s.document_id = d.id" td);
            add_join (Printf.sprintf "tag AS %s" t) (Printf.sprintf "%s.id = %s.tag_id AND %s.name = ?" t td t);
            params := Data.TEXT encrypted_tag_with_nonce :: !params
          ) tags;
    end;

  (match filename with
   | Some f -> add_condition "d.filename LIKE ?" (Data.TEXT ("%" ^ f ^ "%"))
   | None -> ());

  (match mime with
   | Some m -> add_condition "d.mime_type = ?" (Data.TEXT m)
   | None -> ());

  (match date with
   | Some d ->
     let cond, param = date_filter_condition d in
     add_condition cond (Data.TEXT param)
   | None -> ());

  (* A search phrase matches a document that contains at least one of its
     stemmed words (not all of them): results are then ranked below by how
     many of the stems were found, and how close together they are. *)
  (match search_text with
   | None -> ()
   | Some text ->
     (match master_key with
      | None -> failwith "No master key provided"
      | Some master_key ->
        let index_salt = get_or_create_index_salt db master_key in
        let stems = Inverted_index.stem_text text Inverted_index.French
                    |> List.map fst |> List.sort_uniq compare in
        if stems <> [] then begin
          let hashed_stems = List.map
              (fun word -> Digestif.SHA3_256.(to_raw_string (digest_string (index_salt ^ word))))
              stems
          in
          ranking_stems := Some hashed_stems;
          let placeholders = String.concat ", " (List.map (fun _ -> "?") hashed_stems) in
          add_condition
            (Printf.sprintf
               "EXISTS (SELECT 1 FROM document_inverted_index WHERE document_id = d.id AND word IN (%s))"
               placeholders)
            (Data.BLOB (List.hd hashed_stems));
          (* [add_condition] only threads through a single param; the rest
             of the IN-list values are appended the same way it prepends
             its own, so the final order (after the trailing [List.rev])
             still matches the placeholders as written above. *)
          params := List.rev_append (List.map (fun h -> Data.BLOB h) (List.tl hashed_stems)) !params
        end));

  let rows = db_exec_query db !query (Array.of_list (List.rev !params)) in

  let documents = List.map (fun row ->
    {
      id = (match row.(0) |> Data.to_int with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      created_at = (match row.(1) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      filename = (match row.(2) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      mimetype = (match row.(3) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
      title = row.(4) |> Data.to_string;
    }
  ) rows in

  match !ranking_stems with
  | None -> documents
  | Some hashed_stems ->
    documents
    |> List.map (fun doc -> (doc, text_search_rank db doc.id hashed_stems))
    |> List.stable_sort (fun (_, (count_a, dist_a)) (_, (count_b, dist_b)) ->
        if count_a <> count_b then compare count_b count_a
        else
          let close_a = dist_a <= search_proximity_window in
          let close_b = dist_b <= search_proximity_window in
          if close_a <> close_b then compare close_b close_a
          else compare dist_a dist_b)
    |> List.map fst

let get_document db document_id : document option =
  let results = db_exec_query db
    "SELECT filename, created_at, mime_type, title FROM document WHERE id = ?"
    [| Data.INT (Int64.of_int document_id) |]
  in
  match results with
  | [] -> None
  | row :: _ ->
      Some {
        id = document_id;
        created_at = (match row.(1) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        filename = (match row.(0) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        mimetype = (match row.(2) |> Data.to_string with
          | Some i -> i
          | None -> failwith "Erreur de conversion SQL");
        title = row.(3) |> Data.to_string;
      }
  | exception _ -> None

(* Removes a document and everything that references it (pages, tags,
   inverted index entries). Returns [true] if a document was deleted. *)
let delete_document db document_id : bool =
  let id_param = [| Data.INT (Int64.of_int document_id) |] in
  ignore (db_exec_update db "DELETE FROM page WHERE document_id = ?" id_param);
  ignore (db_exec_update db "DELETE FROM tag_document WHERE document_id = ?" id_param);
  ignore (db_exec_update db "DELETE FROM document_inverted_index WHERE document_id = ?" id_param);
  db_exec_update db "DELETE FROM document WHERE id = ?" id_param > 0

(* Rebuilds the inverted index for a document from its stored (encrypted)
   pages, replacing whatever was indexed for it before. Useful after the
   extraction tooling changed, or after a document was added with
   [--no-index]. Each page is decrypted to a temporary file (its own
   extraction runs on disk, like at add time) and removed right after.
   Returns [false] if the document doesn't exist or has no page. *)
let reindex_document db document_id master_key =
  match get_document db document_id, get_pages db document_id with
  | None, _ | _, [] -> false
  | Some doc, pages ->
    ignore (db_exec_update db "DELETE FROM document_inverted_index WHERE document_id = ?"
              [| Data.INT (Int64.of_int document_id) |]);
    let index_salt = get_or_create_index_salt db master_key in
    let ext =
      try
        let dot = String.rindex doc.filename '.' in
        String.sub doc.filename dot (String.length doc.filename - dot)
      with Not_found -> ""
    in
    let total_pages = List.length pages in
    List.iteri (fun i page ->
        match decrypt_page db page master_key with
        | Error _ -> ()
        | Ok content ->
          Printf.eprintf "Reindexing document %d: page %d/%d\n%!" document_id (i + 1) total_pages;
          let temp_file = Filename.temp_file "perdoc_reindex" ext in
          let oc = open_out_bin temp_file in
          output_string oc content;
          close_out oc;
          let text = Extract_text.extract_text temp_file French in
          (try Unix.unlink temp_file with Unix.Unix_error _ -> ());
          let words = Inverted_index.stem_text text French in
          List.iter (fun (word, positions) ->
              if String.length word > 1 then
                let hmac_word = Digestif.SHA3_256.(to_raw_string (digest_string (index_salt ^ word))) in
                let positions_json = Yojson.Safe.to_string (`List (List.map (fun p -> `Int p) positions)) in
                ignore (db_exec_update db
                  "INSERT INTO document_inverted_index(document_id, word, positions)
                   VALUES(?, ?, ?)
                   ON CONFLICT(document_id, word) DO UPDATE SET positions = excluded.positions"
                  [| Data.INT (Int64.of_int document_id); Data.BLOB hmac_word; Data.TEXT positions_json |])
            ) words
      ) pages;
    true

let max_page_order db document_id =
  match db_exec_query db "SELECT COALESCE(MAX(\"order\"), 0) FROM page WHERE document_id = ?"
          [| Data.INT (Int64.of_int document_id) |] with
  | row :: _ -> (match row.(0) |> Data.to_int with Some o -> o | None -> 0)
  | [] -> 0

(* Merges [source_ids] into [target_id]: every page of every source document
   is reassigned to [target_id], appended after its existing pages (each
   source's own page order is preserved relative to itself). The target's
   inverted index is then rebuilt from all of its pages (old and newly
   moved). A source left without any page afterwards - which is always the
   case, since all of its pages were just moved out - is deleted, along with
   its own tags and index entries. *)
let merge_documents db target_id source_ids master_key =
  match get_document db target_id with
  | None -> Result.Error (Printf.sprintf "No document with id %d" target_id)
  | Some _ ->
    let missing = List.filter (fun id -> get_document db id = None) source_ids in
    if missing <> [] then
      Result.Error (Printf.sprintf "No document with id %s"
               (String.concat ", " (List.map string_of_int missing)))
    else begin
      List.iter (fun source_id ->
          if source_id <> target_id then begin
            let next_order = ref (max_page_order db target_id) in
            List.iter (fun page ->
                incr next_order;
                ignore (db_exec_update db
                  "UPDATE page SET document_id = ?, \"order\" = ? WHERE id = ?"
                  [| Data.INT (Int64.of_int target_id);
                     Data.INT (Int64.of_int !next_order);
                     Data.INT (Int64.of_int page.page_id) |])
              ) (get_pages db source_id);
            ignore (delete_document db source_id)
          end
        ) source_ids;
      ignore (reindex_document db target_id master_key);
      Result.Ok ()
    end

(* Decrypts an [old_key]-wrapped blob (nonce ^ ciphertext, as stored by
   [get_or_create_master_wrapped_key]) and re-wraps its plaintext under
   [new_key] with a fresh nonce. *)
let rewrap_with_new_key ~old_key ~new_key encrypted_with_nonce =
  let nonce = String.sub encrypted_with_nonce 0 12 in
  let ciphertext = String.sub encrypted_with_nonce 12 (String.length encrypted_with_nonce - 12) in
  let old_cipher = Mirage_crypto.AES.GCM.of_secret old_key in
  match Mirage_crypto.AES.GCM.authenticate_decrypt ~key:old_cipher ~nonce ciphertext with
  | None -> None
  | Some plaintext ->
    let _ = Crypt.use_dev_urandom () in
    let new_cipher = Mirage_crypto.AES.GCM.of_secret new_key in
    let new_nonce = Mirage_crypto_rng.generate 12 in
    let new_ciphertext = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:new_cipher ~nonce:new_nonce plaintext in
    Some (new_nonce ^ new_ciphertext)

(* Changes the master key. Every secret it protects - the
   [master_wrapped_setting_names] rows - is wrapped directly and only once in
   [setting], regardless of how many tags/pages/index entries it in turn
   protects, so rotating the master key only ever has to re-wrap these rows:
   no page, tag or index row is touched. Runs in a transaction so a wrong
   [old_key] leaves the database untouched. *)
let change_master_key db old_key new_key =
  ignore (exec db "BEGIN TRANSACTION");
  let placeholders = String.concat ", " (List.map (fun _ -> "?") master_wrapped_setting_names) in
  let settings = db_exec_query db
      (Printf.sprintf "SELECT name, value FROM setting WHERE name IN (%s)" placeholders)
      (Array.of_list (List.map (fun name -> Data.TEXT name) master_wrapped_setting_names))
  in
  let result =
    List.fold_left (fun acc row ->
        match acc with
        | Result.Error _ -> acc
        | Result.Ok () ->
          (match row.(0) |> Data.to_string, row.(1) |> Data.to_string with
           | Some name, Some value ->
             (match rewrap_with_new_key ~old_key ~new_key value with
              | None -> Result.Error (Printf.sprintf "Unable to decrypt setting %s with the given key" name)
              | Some new_value ->
                ignore (db_exec_update db "UPDATE setting SET value = ? WHERE name = ?"
                          [| Data.TEXT new_value; Data.TEXT name |]);
                Result.Ok ())
           | _ -> Result.Error "Erreur de conversion SQL")
      ) (Result.Ok ()) settings
  in
  match result with
  | Result.Error msg -> ignore (exec db "ROLLBACK"); Result.Error msg
  | Result.Ok () -> ignore (exec db "COMMIT"); Result.Ok ()

let create_database_schema db =
  let queries = [
    "CREATE TABLE IF NOT EXISTS document(
      id integer PRIMARY KEY,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      user_date TIMESTAMP,
      filename string,
      mime_type string,
      title string
    );";
    "CREATE TABLE IF NOT EXISTS page(
      id integer PRIMARY KEY,
      document_id int,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      \"order\" integer,
      binary bytes,
      content_length integer,
      key bytes,
      sha256 bytes UNIQUE
    );";
    "CREATE TABLE IF NOT EXISTS tag(id integer PRIMARY KEY, created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP, name bytes UNIQUE);";
    "CREATE TABLE IF NOT EXISTS tag_document(tag_id int, document_id int, UNIQUE(tag_id, document_id));";
    "CREATE TABLE IF NOT EXISTS language(id integer PRIMARY KEY, name string UNIQUE);";
    "CREATE TABLE IF NOT EXISTS document_inverted_index(document_id int, word string, positions bytes, UNIQUE(document_id, word));";
    "CREATE TABLE IF NOT EXISTS consult_executable(mime_type string UNIQUE, executable string);";
    "CREATE TABLE IF NOT EXISTS setting(name string UNIQUE, value bytes);"
  ] in
  List.iter (fun query ->
      ignore (db_exec_update db query [||])
    ) queries

let process_adding_file db filename tags master_key no_index =
  let result = insert_document db filename master_key no_index in
  let id = match result with
    | `New id -> id
    | `Existing id -> id
  in
  List.iter (fun tag ->
      add_tag_to_document db id tag master_key
    ) tags;
  match result with
  | `New _     -> Printf.printf "Inserted document %s\n" filename
  | `Existing _ -> Printf.printf "Document %s already exists (ID: %d)\n" filename id

(* Adds [filename] as a new page of an existing document, appended after
   whatever pages it already has ("order" = max + 1), encrypted the same
   way the first page is at document creation. Returns the page's order. *)
let add_page_to_document db document_id filename master_key no_index =
  let ic = open_in_bin filename in
  let content =
    let len = in_channel_length ic in
    let buf = Bytes.create len in
    really_input ic buf 0 len;
    close_in ic;
    Bytes.to_string buf
  in

  let sha256 = content_fingerprint (get_or_create_fingerprint_key db master_key) content in

  let next_order =
    let result = db_exec_query db
      "SELECT COALESCE(MAX(p.\"order\"), 0) + 1
       FROM page AS p
       WHERE p.document_id = ?"
      [| Data.INT (Int64.of_int document_id) |]
    in
    match result with
    | row :: _ ->
      (match row.(0) |> Data.to_int with
       | Some o -> o
       | None -> failwith "Erreur de conversion SQL")
    | [] -> 1
  in

  let _ = Crypt.use_dev_urandom () in
  let page_key = Mirage_crypto_rng.generate 32 in
  let cipher = Mirage_crypto.AES.GCM.of_secret page_key in
  let nonce = Mirage_crypto_rng.generate 12 in
  let encrypted_binary = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce content in
  let encrypted_content = nonce ^ encrypted_binary in

  let page_wrap_key = get_or_create_page_wrap_key db master_key in
  let wrap_cipher = Mirage_crypto.AES.GCM.of_secret page_wrap_key in
  let wrap_nonce = Mirage_crypto_rng.generate 12 in
  let encrypted_key = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:wrap_cipher ~nonce:wrap_nonce page_key in
  let encrypted_key_with_nonce = wrap_nonce ^ encrypted_key in

  ignore (db_exec_update db
    "INSERT INTO page(document_id, \"order\", binary, content_length, key, sha256)
     VALUES(?, ?, ?, ?, ?, ?)"
    [| Data.INT (Int64.of_int document_id);
       Data.INT (Int64.of_int next_order);
       Data.TEXT encrypted_content; Data.INT (Int64.of_int (String.length content));
       Data.TEXT encrypted_key_with_nonce; Data.TEXT sha256 |]);

  if not no_index then begin
    let index_salt = get_or_create_index_salt db master_key in
    let text = Extract_text.extract_text filename French in
    let words = Inverted_index.stem_text text French in
    List.iter (fun (word, positions) ->
      if String.length word > 1 then
        let hmac_word = Digestif.SHA3_256.(to_raw_string (digest_string (index_salt ^ word))) in
        let positions_json = Yojson.Safe.to_string (`List (List.map (fun p -> `Int p) positions)) in
        (* A word already indexed for this document (from an earlier page)
           just has its stored positions replaced: positions aren't used by
           search matching (an EXISTS check), only the word itself is. *)
        ignore (db_exec_update db
          "INSERT INTO document_inverted_index(document_id, word, positions)
           VALUES(?, ?, ?)
           ON CONFLICT(document_id, word) DO UPDATE SET positions = excluded.positions"
          [| Data.INT (Int64.of_int document_id); Data.BLOB hmac_word; Data.TEXT positions_json |])
    ) words
  end;

  next_order

(* Adds several files as pages of a single new document: the first file
   becomes the document (and its first page, as [insert_document] already
   does), the rest are appended as further pages in the order given. *)
let process_adding_files db filenames tags master_key no_index =
  match filenames with
  | [] -> failwith "No filename provided"
  | first :: rest ->
    let result = insert_document db first master_key no_index in
    let id = match result with
      | `New id -> id
      | `Existing id -> id
    in
    List.iter (fun tag -> add_tag_to_document db id tag master_key) tags;
    (match result with
     | `New _      -> Printf.printf "Inserted document %s\n" first
     | `Existing _ -> Printf.printf "Document %s already exists (ID: %d)\n" first id);
    List.iter (fun filename ->
        let order = add_page_to_document db id filename master_key no_index in
        Printf.printf "Added page %s to document %d (order %d)\n" filename id order
      ) rest

(* True if some process on the system currently holds an open file
   descriptor on [path] (Linux only, via /proc; harmlessly returns false
   elsewhere). *)
let file_has_open_fd path =
  match (try Some (Unix.realpath path) with Unix.Unix_error _ -> None) with
  | None -> false
  | Some real ->
    let is_pid_dir name = String.length name > 0 && String.for_all (fun c -> c >= '0' && c <= '9') name in
    let fd_points_to_real fd_dir fd =
      match Unix.readlink (Filename.concat fd_dir fd) with
      | link -> link = real
      | exception Unix.Unix_error _ -> false
    in
    let pid_has_it_open pid =
      let fd_dir = Printf.sprintf "/proc/%s/fd" pid in
      try Array.exists (fd_points_to_real fd_dir) (Sys.readdir fd_dir)
      with Sys_error _ -> false
    in
    (try Array.exists (fun pid -> is_pid_dir pid && pid_has_it_open pid) (Sys.readdir "/proc")
     with Sys_error _ -> false)

(* Deletes [temp_file] once no process has it open anymore, so a decrypted
   document does not linger on disk after the viewer used to "consult" it
   has closed. Runs detached in a background process because launchers like
   xdg-open (Linux) or open (macOS) hand off to the real viewer and return
   immediately, so we cannot just wait on them. A short grace period gives
   the real viewer a chance to open the file before we start watching, and
   a hard deadline guarantees cleanup even if that never happens (e.g. on a
   platform without /proc, or an application that reads the file fully
   before we ever observe it as open). *)
let cleanup_temp_file_when_closed temp_file =
  match Unix.fork () with
  | 0 ->
    (try
       ignore (Unix.setsid ());
       Unix.sleepf 2.0;
       (* Deadline of half an hour *)
       let deadline = Unix.gettimeofday () +. 30. *. 60. in
       let seen_open = ref false in
       let rec loop () =
         if Sys.file_exists temp_file then begin
           let is_open = file_has_open_fd temp_file in
           if is_open then seen_open := true;
           if (!seen_open && not is_open) || ((not is_open) && Unix.gettimeofday () > deadline) then
             (try Unix.unlink temp_file with Unix.Unix_error _ -> ())
           else begin
               Unix.sleepf (if !seen_open then 60.0 else 10.0);
             loop ()
           end
         end
       in
       loop ()
     with _ -> ());
    Unix._exit 0
  | _ -> ()

(* The per-mime-type executable overrides used by [consult_binary]/
   [consult_document]/[consult_page] - mime types with no row here fall back
   to the OS default (xdg-open/open/start). *)
let list_consult_executables db =
  db_exec_query db "SELECT mime_type, executable FROM consult_executable ORDER BY mime_type" [||]
  |> List.filter_map (fun row ->
      match row.(0) |> Data.to_string, row.(1) |> Data.to_string with
      | Some mime_type, Some executable -> Some (mime_type, executable)
      | _ -> None)

let set_consult_executable db mime_type executable =
  ignore (db_exec_update db
    "INSERT INTO consult_executable(mime_type, executable) VALUES(?, ?)
     ON CONFLICT(mime_type) DO UPDATE SET executable = excluded.executable"
    [| Data.TEXT mime_type; Data.TEXT executable |])

let delete_consult_executable db mime_type : bool =
  db_exec_update db "DELETE FROM consult_executable WHERE mime_type = ?" [| Data.TEXT mime_type |] > 0

(* Opens already-decrypted [binary] with whatever program is configured (or
   the OS default) for [mimetype], via a temp file cleaned up once the
   viewer is done with it (or, failing that, on a half-hour deadline - see
   [cleanup_temp_file_when_closed]). *)
let consult_binary db mimetype binary =
  let results = db_exec_query db
    "SELECT executable FROM consult_executable WHERE mime_type = ?"
    [| Data.TEXT mimetype |]
  in
  let executable = match results with
    | [] -> None
    | row :: _ -> row.(0) |> Data.to_string
  in
  (* [blocks] tells us whether waiting on the launched process (below) also
     waits for the real viewer: a user-configured executable is assumed to
     run in the foreground, but xdg-open/open/start all hand off to the real
     viewer and return immediately, so we can't rely on them to know when
     the viewer is actually done with the file. *)
  let command, args, blocks = match executable with
    | Some exe -> (exe, [], true)
    | None ->
        let os_type = Sys.os_type in
        if os_type = "Win32" || os_type = "Cygwin" then
          ("cmd", ["/C"; "start"], false)
        else if os_type = "Unix" then
          let is_mac =
            try
              let ic = Unix.open_process_in "uname -s" in
              let line = try input_line ic with End_of_file -> "" in
              let _ = Unix.close_process_in ic in
              String.length line >= 6 && String.sub line 0 6 = "Darwin"
            with _ -> false
          in
          if is_mac then ("open", ["-n"], false)
          else ("xdg-open", [], false)
        else
          ("xdg-open", [], false)
  in
  let temp_file = Filename.temp_file "perdoc" "tmp" in
  let oc = open_out_bin temp_file in
  output_string oc binary;
  close_out oc;
  let full_args = Array.of_list (command :: args @ [temp_file]) in
  let pid = Unix.open_process_args full_args.(0) full_args in
  let _ = Unix.close_process pid in
  if blocks then
    (try Unix.unlink temp_file with Unix.Unix_error _ -> ())
  else
    cleanup_temp_file_when_closed temp_file

let consult_document db doc master_key =
  match decrypt_first_page db doc.id master_key with
  | Ok binary ->
      consult_binary db doc.mimetype binary;
      Ok ()
  | Error e -> Error e

(* Same as [consult_document], but for one specific page rather than always
   the document's first one. *)
let consult_page db mimetype page master_key =
  match decrypt_page db page master_key with
  | Ok binary ->
      consult_binary db mimetype binary;
      Ok ()
  | Error e -> Error e

let check_date (date : string) =
  let re = Str.regexp "^[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]$" in
  if not (Str.string_match re date 0) then
    failwith "Date mauvais format"
