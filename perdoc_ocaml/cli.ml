(* CLI module for perdoc - OCaml version with stdlib only *)

open Cmdliner

(* Types for commands *)
type sub_command_runner = Sqlite3.db -> (unit, string) result

type list_command = {
  search : string option;
  date : string option;
  mime : string option;
  filename : string option;
  tags : string list;
  key : string option;
}

type add_command = {
  tags : string option;
  filenames : string list;
  key : string;
  no_index : bool;
}

type get_command = {
  id : int;
  tags : string option;
  date : string option;
  title : string option;
  output : string option;
  consult : bool;
  add_page : string option;
  reindex : bool;
  key : string;
}

(* List command implementation *)
let run_list_command (db : Sqlite3.db) (cmd : list_command) =
  let tags = List.map String.trim cmd.tags in
  let documents = Common.search_documents db cmd.search cmd.date cmd.mime cmd.filename tags cmd.key in
  List.iter (fun doc ->
    let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
    Printf.printf "%d: %s (%s)\n" doc.Common.id name doc.created_at
  ) documents

(* Add command implementation *)
let rec add_command_walk_tree db filename tags master_key no_index =
  let stat = Unix.stat filename in
  if stat.Unix.st_kind = Unix.S_DIR then
    let filename =
      if String.length filename > 0 && filename.[String.length filename - 1] = '/' then
        String.sub filename 0 (String.length filename - 1)
      else filename
    in
    if String.starts_with ~prefix:"." (Filename.basename filename) then
      Ok ()
    else begin
      let entries = Sys.readdir filename in
      let results = Array.to_list (Array.map (fun subfile ->
        add_command_walk_tree db (Filename.concat filename subfile) tags master_key no_index
      ) entries) in
      let errors = List.filter_map (function Ok _ -> None | Error e -> Some e) results in
      if errors <> [] then
        Error (String.concat "; " errors)
      else
        Ok ()
    end
  else begin
    let _ = Common.process_adding_file db filename tags master_key no_index in
    Ok ()
  end

let run_add_command db (cmd : add_command) =
  let tags = (match cmd.tags with Some t -> String.split_on_char ',' t | None -> []) in
  match cmd.filenames with
  | [] -> Error "No filename provided"
  | [filename] ->
    (* A single argument can be a file or a directory (recursed into,
       creating one document per file found). Several arguments must all be
       plain files: their contents become the pages of one new document. *)
    add_command_walk_tree db filename tags cmd.key cmd.no_index
  | filenames ->
    let not_files = List.filter (fun f ->
        match (try Some (Unix.stat f) with Unix.Unix_error _ -> None) with
        | Some stat -> stat.Unix.st_kind <> Unix.S_REG
        | None -> true
      ) filenames
    in
    if not_files <> [] then
      Error (Printf.sprintf "Not a file: %s" (String.concat ", " not_files))
    else begin
      Common.process_adding_files db filenames tags cmd.key cmd.no_index;
      Ok ()
    end

(* Get command implementation *)
let run_get_command db (cmd : get_command) =
  let doc = Common.get_document db cmd.id in
  match doc with
  | None -> Printf.printf "No document with this id\n"; Ok ()
  | Some doc ->
    let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
    Printf.printf "%d: %s (%s)\n" doc.Common.id name doc.Common.created_at;

    (* Handle tags *)
    (match cmd.tags with
     | Some tags ->
       let split_tags = String.split_on_char ',' tags in
       List.iter (fun tag -> Common.add_tag_to_document db doc.id tag cmd.key) split_tags
     | None -> ());

    (* Handle date *)
    (match cmd.date with
     | Some date_str ->
       let _ = Common.check_date date_str in
       Common.update_date_to_document db doc.Common.id date_str
     | None -> ());

    (* Handle title *)
    (match cmd.title with
     | Some title -> Common.update_title_to_document db doc.Common.id title
     | None -> ());

    (* Handle add-page *)
    (match cmd.add_page with
     | Some page_filename ->
       let order = Common.add_page_to_document db doc.id page_filename cmd.key false in
       Printf.printf "Added page %s to document %d (order %d)\n" page_filename doc.id order
     | None -> ());

    (* Handle reindex *)
    if cmd.reindex then begin
      if Common.reindex_document db doc.id cmd.key then
        Printf.printf "Reindexed document %d\n" doc.id
      else
        Printf.printf "Document %d has no page to index\n" doc.id
    end;

    (* Handle output *)
    (match cmd.output with
     | Some output_file ->
       (match Common.decrypt_first_page db doc.id cmd.key with
        | Ok content ->
          let oc = open_out_bin output_file in
          output_string oc content;
          close_out oc
        | Error msg -> Printf.eprintf "Error decrypting file: %s\n" msg)
     | None -> ());

    (* Handle consult *)
    if cmd.consult then
      Common.consult_document db doc cmd.key
    else
      Ok ()

(* Tags command implementation *)
let run_tags_command db master_key =
  let tags = Common.list_tags db master_key in
  List.iter (fun (name, count) -> Printf.printf "%s (%d)\n" name count) tags

(* Suggest-tags command implementation *)
let run_suggest_tags_command db id master_key limit threshold =
  match Common.get_document db id with
  | None -> Printf.printf "No document with this id\n"
  | Some _ ->
    let suggestions =
      Common.suggest_tags_for_document db id master_key
      |> List.filter (fun (_, score) -> score >= threshold)
    in
    let suggestions = match limit with
      | Some n -> List.filteri (fun i _ -> i < n) suggestions
      | None -> suggestions
    in
    if suggestions = [] then
      Printf.printf "No tag suggestion for document %d\n" id
    else
      List.iter (fun (tag, score) -> Printf.printf "%s (%.2f)\n" tag score) suggestions

(* Delete command implementation *)
let run_delete_command db (id : int) =
  if Common.delete_document db id then
    Printf.printf "Deleted document %d\n" id
  else
    Printf.printf "No document with this id\n"

(* Merge command implementation *)
let run_merge_command db target_id source_ids master_key =
  match Common.merge_documents db target_id source_ids master_key with
  | Ok () ->
    Printf.printf "Merged document(s) %s into document %d\n"
      (String.concat ", " (List.map string_of_int source_ids)) target_id
  | Error msg -> Printf.eprintf "Error: %s\n" msg

(* Database connection *)
let get_connection db_name =
  if db_name = "" then
    Sqlite3.db_open (Sys.getenv "HOME" ^ "perdocal.db")
  else
    Sqlite3.db_open db_name

(* [--db] is optional: when omitted, falls back to the database remembered
   in the XDG config (see config.ml), written there the last time --db was
   passed. Fails with a clear message if neither is usable. *)
let resolve_db_path db_opt =
  match db_opt with
  | Some path ->
    Config.save_db_path path;
    path
  | None -> (
    match Config.read_db_path () with
    | Some path when Sys.file_exists path && not (Sys.is_directory path) -> path
    | Some path ->
      failwith
        (Printf.sprintf "No database specified: pass --db. The database remembered in %s does not exist: %s"
           (Config.config_file_path ()) path)
    | None ->
      failwith
        (Printf.sprintf
           "No database specified: pass --db, or run once with --db to remember one (config file: %s)"
           (Config.config_file_path ())))

(* Main CLI setup *)
let setup_cli () =
  let db_arg =
    let doc = "Database file path" in
    Arg.(value & opt (some string) None & info ["db"] ~docv:"DB_FILE" ~doc)
  in

  let read_crypt_key key_filename =
    let key_exists =
      try let _ = Unix.stat key_filename in true
      with Unix.Unix_error _ -> false
    in
    if not key_exists then
      failwith "key filename doesn't exists"
    else
      match Crypt.read_key_file key_filename with
      | Ok key -> key
      | Error msg -> failwith (Printf.sprintf "Error reading key: %s\n" msg)
  in

  (* [--key] on every command below is the human-typed passphrase (as read
     by the GUI's [ask_master_key]), not a raw derived key, so it must go
     through the same KDF as [Common.master_key_of_passphrase] rather than
     being used as-is. The passphrase is read from a file - not passed
     inline - only to avoid it leaking through the shell history/process
     list; a trailing newline (e.g. from `echo pass > file`) is stripped. *)
  let read_passphrase_file filename =
    let passphrase_exists =
      try let _ = Unix.stat filename in true
      with Unix.Unix_error _ -> false
    in
    if not passphrase_exists then
      failwith "key filename doesn't exists"
    else
      let content = Crypt.read_file filename in
      let len = String.length content in
      if len > 0 && content.[len - 1] = '\n' then String.sub content 0 (len - 1)
      else content
  in

  let derive_master_key db_conn key_filename =
    match Common.master_key_of_passphrase db_conn (read_passphrase_file key_filename) with
    | Ok key -> key
    | Error msg -> failwith msg
  in

  let list_cmd =
    let search   = Arg.(value & opt (some string) None & info ["search"]   ~docv:"SEARCH"   ~doc:"Search phrase: matched against its stemmed words (a document needs only one to show up); results are ranked by how many stems matched, then by how close together they are in the document") in
    let date     = Arg.(value & opt (some string) None & info ["date"]     ~docv:"DATE"     ~doc:"Date of documents: a year (YYYY), a year and month (YYYY-MM), or a full date (YYYY-MM-DD)") in
    let mime     = Arg.(value & opt (some string) None & info ["mime"]     ~docv:"MIME"     ~doc:"Mime type of the documents") in
    let filename = Arg.(value & opt (some string) None & info ["filename"] ~docv:"FILENAME" ~doc:"Documents whose filename contains this substring") in
    let tags     = Arg.(value & opt (some string) None & info ["tags"]     ~docv:"TAGS"     ~doc:"Tags of the filename") in
    let key_filename = Arg.(value & opt (some string) None & info ["key"]  ~docv:"KEY_FILE" ~doc:"The filename containing the master passphrase to read from") in

    let term = Term.(const (fun search date mime filename tags db_opt key_filename ->
        let needs_key = tags <> None || search <> None in
        if needs_key <> (key_filename <> None) then
          failwith "tags/search need key parameter";
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = Option.map (derive_master_key db_conn) key_filename in
        let cmd = {
          search; date; mime; filename;
          key = master_key;
          tags = (match tags with Some t -> String.split_on_char ',' t | None -> []);
        } in
        run_list_command db_conn cmd;
        0
      ) $ search $ date $ mime $ filename $ tags $ db_arg $ key_filename)
    in
    Cmd.v (Cmd.info "list" ~doc:"List documents") term
  in

  let tags_cmd =
    let key_filename = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE" ~doc:"The filename containing the master passphrase to read from") in

    let term = Term.(const (fun db_opt key_filename ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = derive_master_key db_conn key_filename in
        run_tags_command db_conn master_key;
        0
      ) $ db_arg $ key_filename)
    in
    Cmd.v (Cmd.info "tags" ~doc:"List tags, with the number of documents using each") term
  in

  let suggest_tags_cmd =
    let id        = Arg.(required & pos 0 (some int) None & info [] ~docv:"ID") in
    let limit     = Arg.(value & opt (some int) None & info ["limit"] ~docv:"N" ~doc:"Maximum number of suggestions to show") in
    let threshold = Arg.(value & opt float 0.05 & info ["threshold"] ~docv:"SCORE" ~doc:"Minimum cosine-similarity score (0-1) for a tag to be suggested") in
    let key_filename = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE" ~doc:"The filename containing the master passphrase to read from") in

    let term = Term.(const (fun id limit threshold db_opt key_filename ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = derive_master_key db_conn key_filename in
        run_suggest_tags_command db_conn id master_key limit threshold;
        0
      ) $ id $ limit $ threshold $ db_arg $ key_filename)
    in
    Cmd.v (Cmd.info "suggest-tags" ~doc:"Suggest tags for a document, ranked by TF-IDF cosine similarity to documents already carrying each tag") term
  in

  let add_cmd =
    let tags      = Arg.(value & opt (some string) None & info ["tags"]     ~docv:"TAGS"     ~doc:"Tags to add to the filename") in
    let filenames = Arg.(non_empty & pos_all string [] & info [] ~docv:"FILENAME"
                            ~doc:"File(s) to add. A single file or directory behaves as before; \
                                   several files are combined into the pages of one document.") in
    let key_filename = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE" ~doc:"The filename containing the master passphrase to read from") in
    let no_index  = Arg.(value & flag & info ["no-index"] ~doc:"Do not build the inverted index for this file") in

    let term = Term.(const (fun tags filenames key_filename no_index db_opt ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = derive_master_key db_conn key_filename in
        let cmd = { tags; filenames; key = master_key; no_index } in
        (match run_add_command db_conn cmd with
         | Ok () -> 0
         | Error msg -> Printf.eprintf "Error: %s\n" msg; 1)
      ) $ tags $ filenames $ key_filename $ no_index $ db_arg)
    in
    Cmd.v (Cmd.info "add" ~doc:"Add document") term
  in

  let get_cmd =
    let id       = Arg.(required & pos 0 (some int) None & info [] ~docv:"ID") in
    let tags     = Arg.(value & opt (some string) None & info ["tags"]   ~docv:"TAGS"   ~doc:"Tags to add to the document") in
    let date     = Arg.(value & opt (some string) None & info ["date"]   ~docv:"DATE"   ~doc:"Date to add to the document") in
    let title    = Arg.(value & opt (some string) None & info ["title"]  ~docv:"TITLE"  ~doc:"Title to set on the document") in
    let output   = Arg.(value & opt (some string) None & info ["output"] ~docv:"OUTPUT" ~doc:"File where to write the content") in
    let consult  = Arg.(value & flag & info ["consult"] ~doc:"Consult file using default program") in
    let add_page = Arg.(value & opt (some string) None & info ["add-page"] ~docv:"FILE" ~doc:"Add a file as a new page of this document") in
    let reindex  = Arg.(value & flag & info ["reindex"] ~doc:"Rebuild the inverted index for this document") in
    let key_filename = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE" ~doc:"The filename containing the master passphrase to read from") in

    let term = Term.(const (fun id tags date title output consult add_page reindex db_opt key_filename ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = derive_master_key db_conn key_filename in
        let cmd = { id; tags; date; title; output; consult; add_page; reindex; key = master_key } in
        ignore (run_get_command db_conn cmd);
        0
      ) $ id $ tags $ date $ title $ output $ consult $ add_page $ reindex $ db_arg $ key_filename)
    in
    Cmd.v (Cmd.info "get" ~doc:"Get document") term
  in

  let createdb_cmd =
    let term = Term.(const (fun db_opt ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        Common.create_database_schema db_conn;
        0
      ) $ db_arg)
    in
    Cmd.v (Cmd.info "createdb" ~doc:"Create database") term
  in

  let delete_cmd =
    let id = Arg.(required & pos 0 (some int) None & info [] ~docv:"ID") in

    let term = Term.(const (fun id db_opt ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        run_delete_command db_conn id;
        0
      ) $ id $ db_arg)
    in
    Cmd.v (Cmd.info "delete" ~doc:"Delete a document") term
  in

  let merge_cmd =
    let target  = Arg.(required & pos 0 (some int) None & info [] ~docv:"TARGET_ID"
                          ~doc:"Document id the pages are merged into") in
    let sources = Arg.(non_empty & pos_right 0 int [] & info [] ~docv:"SOURCE_ID"
                          ~doc:"Document id(s) whose pages are moved into TARGET_ID; \
                                 emptied of their pages, they are then deleted") in
    let key_filename = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE"
                               ~doc:"The filename containing the master passphrase to read from") in

    let term = Term.(const (fun target sources db_opt key_filename ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let master_key = derive_master_key db_conn key_filename in
        run_merge_command db_conn target sources master_key;
        0
      ) $ target $ sources $ db_arg $ key_filename)
    in
    Cmd.v (Cmd.info "merge" ~doc:"Merge documents' pages into one document") term
  in

  let encrypt_cmd =
    let key_filename    = Arg.(required & opt (some string) None & info ["key"] ~docv:"KEY_FILE" ~doc:"The filename containing the key to read from") in
    let output_filename = Arg.(required & pos 0 (some string) None & info [] ~docv:"OUTPUT_FILE") in

    let term = Term.(const (fun key_filename output_filename db_opt ->
        let db = match db_opt with
          | Some db -> db
          | None -> failwith "Database file path is required"
        in
        let _db_conn = get_connection db in
        let key = read_crypt_key key_filename in
        let content = Crypt.encrypt_file db key in
        let oc = open_out_bin output_filename in
        output_string oc content;
        close_out oc;
        0
      ) $ key_filename $ output_filename $ db_arg)
    in
    Cmd.v (Cmd.info "encrypt" ~doc:"Encrypt database") term
  in

  let decrypt_cmd =
    let key_filename   = Arg.(required & pos 0 (some string) None & info [] ~docv:"KEY_FILE") in
    let input_filename = Arg.(required & pos 1 (some string) None & info [] ~docv:"INPUT_FILE") in

    let term = Term.(const (fun key_filename input_filename db_opt ->
        let db = match db_opt with
          | Some db -> db
          | None -> failwith "Database file path is required"
        in
        match Crypt.read_key_file key_filename with
        | Ok key ->
          (match Crypt.decrypt_file input_filename key with
           | Ok decrypted ->
             let oc = open_out_bin db in
             output_string oc decrypted;
             close_out oc;
             0
           | Error msg ->
             Printf.eprintf "Error decrypting file: %s\n" msg;
             1)
        | Error msg ->
          Printf.eprintf "Error reading key: %s\n" msg;
          1
      ) $ key_filename $ input_filename $ db_arg)
    in
    Cmd.v (Cmd.info "decrypt" ~doc:"Decrypt database") term
  in

  let change_key_cmd =
    let old_key_filename = Arg.(required & pos 0 (some string) None & info [] ~docv:"OLD_KEY_FILE"
                                   ~doc:"The filename containing the current master passphrase") in
    let new_key_filename = Arg.(required & pos 1 (some string) None & info [] ~docv:"NEW_KEY_FILE"
                                   ~doc:"The filename containing the new master passphrase") in

    let term = Term.(const (fun old_key_filename new_key_filename db_opt ->
        let db = resolve_db_path db_opt in
        let db_conn = get_connection db in
        let old_key = derive_master_key db_conn old_key_filename in
        let new_key = derive_master_key db_conn new_key_filename in
        match Common.change_master_key db_conn old_key new_key with
        | Ok () ->
          Printf.printf "Master key changed\n";
          0
        | Error msg -> Printf.eprintf "Error: %s\n" msg; 1
      ) $ old_key_filename $ new_key_filename $ db_arg)
    in
    Cmd.v (Cmd.info "change-key" ~doc:"Change the master key, re-encrypting the settings it protects with a new one") term
  in

  [list_cmd; add_cmd; get_cmd; tags_cmd; suggest_tags_cmd; delete_cmd; merge_cmd; createdb_cmd; encrypt_cmd; decrypt_cmd; change_key_cmd]

(* Main execution *)
let exec () =
  let cmds = setup_cli () in
  match Cmd.eval' (Cmd.group (Cmd.info "perdoc") cmds) with
  | 0 -> exit 0
  | _ -> exit 1