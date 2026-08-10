(* GTK4 graphical front-end for the perdoc CLI commands (see cli.ml). *)

open Ocgtk_gtk.Gtk

let describe_exn = function
  | Failure msg -> msg
  | Sqlite3.Error msg -> "SQLite error: " ^ msg
  | exn -> Printexc.to_string exn

let split_tags = function
  | "" -> []
  | s -> List.map String.trim (String.split_on_char ',' s)

(* --- small widget helpers --- *)

let make_entry ?placeholder () =
  let e = Entry.new_ () in
  (match placeholder with
   | Some p -> e#set_placeholder_text (Some p)
   | None -> ());
  e#set_hexpand true;
  e

let add_row grid row label_text (widget : Widget.widget_t) =
  let lbl = Label.new_ (Some label_text) in
  lbl#set_xalign 0.0;
  grid#attach (lbl :> Widget.widget_t) 0 row 1 1;
  grid#attach widget 1 row 1 1

let make_grid () =
  let grid = Grid.new_ () in
  grid#set_row_spacing 6;
  grid#set_column_spacing 8;
  grid

let make_output_view () =
  let view = Text_view.new_ () in
  view#set_editable false;
  view#set_wrap_mode `WORD;
  view#set_monospace true;
  let scroll = Scrolled_window.new_ () in
  scroll#set_child (Some (view :> Widget.widget_t));
  scroll#set_vexpand true;
  (view, scroll)

let set_output view text =
  let buf = view#get_buffer () in
  buf#set_text text (String.length text)

let make_tab_container () =
  let vbox = Box.new_ `VERTICAL 8 in
  vbox#set_margin_top 12;
  vbox#set_margin_bottom 12;
  vbox#set_margin_start 12;
  vbox#set_margin_end 12;
  vbox

(* --- tabs --- *)
(* Every tab below operates on the database connection and master key
   collected once at startup (see [ask_database_path]/[ask_master_key]);
   none of them ask for a database or key file anymore. *)

let build_createdb_tab db =
  let vbox = make_tab_container () in
  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "(Re)Create Database Schema" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             Common.create_database_schema db;
             "Database schema created (or already present)."
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

(* Separator used both to join several paths picked in the native dialog
   into the (single-line) entry, and to split it back apart when reading it. *)
let file_list_sep = ';'

let paths_of_list_model (model : Ocgtk_gio.Gio.List_model.list_model_t) =
  List.filter_map
    (fun i ->
      match model#get_object i with
      | Some obj -> (new Ocgtk_gio.Gio.File.file (Gobject.unsafe_cast obj))#get_path ()
      | None -> None)
    (List.init (model#get_n_items ()) Fun.id)

let split_file_list text =
  String.split_on_char file_list_sep text |> List.map String.trim |> List.filter (fun s -> s <> "")

(* Clicking the "File / directory" field opens a native file picker (with
   multiple selection enabled) instead of requiring the path(s) to be typed
   by hand; it can only offer files (GTK has no single dialog mode covering
   both files and folders), so adding a whole directory still has to be
   typed in directly. *)
let make_browsable_file_entry ~(parent : Window.window_t) ?placeholder () =
  let entry = make_entry ?placeholder () in
  let click = Gesture_click.new_ () in
  ignore
    (click#on_pressed
       ~callback:(fun ~n_press:_ ~x:_ ~y:_ ->
         let chooser =
           File_chooser_native.new_ (Some "Choisir un ou plusieurs fichiers à ajouter") (Some parent)
             `OPEN (Some "Choisir") (Some "Annuler")
         in
         chooser#set_select_multiple true;
         ignore
           (chooser#on_response
              ~callback:(fun ~response_id ->
                if Ocgtk_gtk.Gtk_enums.responsetype_of_int response_id = `ACCEPT then
                  let paths = paths_of_list_model (chooser#get_files ()) in
                  if paths <> [] then
                    entry#set_text (String.concat (Printf.sprintf "%c " file_list_sep) paths))
              ());
         chooser#show ())
       ());
  entry#add_controller (click :> Event_controller.event_controller_t);
  entry

let build_add_tab ~parent db master_key =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let file_entry = make_browsable_file_entry ~parent ~placeholder:"/path/to/file-or-directory" () in
  let tags_entry = make_entry ~placeholder:"tag1, tag2" () in
  let no_index = Check_button.new_with_label (Some "Do not build search index") in
  let single_document =
    Check_button.new_with_label
      (Some "Document unique (plusieurs fichiers = pages d'un même document)")
  in
  add_row grid 0 "File / directory:" (file_entry :> Widget.widget_t);
  add_row grid 1 "Tags:" (tags_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);
  vbox#append (no_index :> Widget.widget_t);
  vbox#append (single_document :> Widget.widget_t);

  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "Add" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             let tags = split_tags (tags_entry#get_text ()) in
             let no_index = no_index#get_active () in
             match split_file_list (file_entry#get_text ()) with
             | [] -> "Error: no file selected"
             | [ path ] -> (
                 match Cli.add_command_walk_tree db path tags master_key no_index with
                 | Ok () -> "Document(s) added successfully."
                 | Error msg -> "Error: " ^ msg)
             | paths when single_document#get_active () ->
                 (* Several files, combined as the pages of one document
                    (same semantics as `perdoc add file1 file2 ...`). *)
                 Common.process_adding_files db paths tags master_key no_index;
                 Printf.sprintf "1 document created from %d files." (List.length paths)
             | paths -> (
                 let errors =
                   List.filter_map
                     (fun path ->
                       match Cli.add_command_walk_tree db path tags master_key no_index with
                       | Ok () -> None
                       | Error msg -> Some (path ^ ": " ^ msg))
                     paths
                 in
                 match errors with
                 | [] -> Printf.sprintf "%d documents added successfully." (List.length paths)
                 | errors -> "Error(s):\n" ^ String.concat "\n" errors)
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

let build_list_tab db master_key =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let search_entry = make_entry ~placeholder:"free text search" () in
  let date_entry = make_entry ~placeholder:"YYYY, YYYY-MM or YYYY-MM-DD" () in
  let mime_entry = make_entry ~placeholder:"e.g. application/pdf" () in
  let filename_entry = make_entry ~placeholder:"filename contains…" () in
  let tags_entry = make_entry ~placeholder:"tag1, tag2" () in
  add_row grid 0 "Search text:" (search_entry :> Widget.widget_t);
  add_row grid 1 "Date:" (date_entry :> Widget.widget_t);
  add_row grid 2 "Mime type:" (mime_entry :> Widget.widget_t);
  add_row grid 3 "Filename:" (filename_entry :> Widget.widget_t);
  add_row grid 4 "Tags:" (tags_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);

  let none_if_empty s = if s = "" then None else Some s in

  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "Search" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             let tags = split_tags (tags_entry#get_text ()) in
             let documents =
               Common.search_documents db
                 (none_if_empty (search_entry#get_text ()))
                 (none_if_empty (date_entry#get_text ()))
                 (none_if_empty (mime_entry#get_text ()))
                 (none_if_empty (filename_entry#get_text ()))
                 tags (Some master_key)
             in
             match documents with
             | [] -> "No document found."
             | docs ->
                 String.concat "\n"
                   (List.map
                      (fun doc ->
                        let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
                        Printf.sprintf "%d: %s (%s)" doc.Common.id name doc.Common.created_at)
                      docs)
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

let build_get_tab db master_key =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let id_entry = make_entry ~placeholder:"document id" () in
  let tags_entry = make_entry ~placeholder:"tag1, tag2 (to add)" () in
  let date_entry = make_entry ~placeholder:"YYYY-MM-DD (to set)" () in
  let title_entry = make_entry ~placeholder:"new title (to set)" () in
  let output_entry = make_entry ~placeholder:"/path/to/save-decrypted-file (optional)" () in
  let consult = Check_button.new_with_label (Some "Open with default program") in
  add_row grid 0 "Document id:" (id_entry :> Widget.widget_t);
  add_row grid 1 "Tags to add:" (tags_entry :> Widget.widget_t);
  add_row grid 2 "Date to set:" (date_entry :> Widget.widget_t);
  add_row grid 3 "Title to set:" (title_entry :> Widget.widget_t);
  add_row grid 4 "Save content to:" (output_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);
  vbox#append (consult :> Widget.widget_t);

  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "Get" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             let id =
               match int_of_string_opt (String.trim (id_entry#get_text ())) with
               | Some id -> id
               | None -> failwith "Document id must be an integer"
             in
             match Common.get_document db id with
             | None -> "No document with this id"
             | Some doc ->
                 let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
                 let lines = ref [ Printf.sprintf "%d: %s (%s)" doc.Common.id name doc.Common.created_at ] in
                 (match split_tags (tags_entry#get_text ()) with
                  | [] -> ()
                  | tags ->
                      List.iter (fun tag -> Common.add_tag_to_document db doc.id tag master_key) tags;
                      lines := !lines @ [ "Tags added." ]);
                 (match String.trim (date_entry#get_text ()) with
                  | "" -> ()
                  | date_str ->
                      Common.check_date date_str;
                      Common.update_date_to_document db doc.Common.id date_str;
                      lines := !lines @ [ "Date updated." ]);
                 (match String.trim (title_entry#get_text ()) with
                  | "" -> ()
                  | title ->
                      Common.update_title_to_document db doc.Common.id title;
                      lines := !lines @ [ "Title updated." ]);
                 (match String.trim (output_entry#get_text ()) with
                  | "" -> ()
                  | output_file -> (
                      match Common.decrypt_first_page db doc.Common.id master_key with
                      | Ok content ->
                          let oc = open_out_bin output_file in
                          output_string oc content;
                          close_out oc;
                          lines := !lines @ [ "Content written to " ^ output_file ]
                      | Error msg -> lines := !lines @ [ "Error decrypting file: " ^ msg ]));
                 if consult#get_active () then
                   (match Common.consult_document db doc master_key with
                    | Ok () -> lines := !lines @ [ "Opened with default program." ]
                    | Error msg -> lines := !lines @ [ "Error: " ^ msg ]);
                 String.concat "\n" !lines
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

let build_encrypt_tab () =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let db_entry = make_entry ~placeholder:"/path/to/perdoc.db (file to encrypt)" () in
  let key_entry = make_entry ~placeholder:"/path/to/key (read, or generated if missing)" () in
  let output_entry = make_entry ~placeholder:"/path/to/encrypted-output" () in
  add_row grid 0 "Database file:" (db_entry :> Widget.widget_t);
  add_row grid 1 "Key file:" (key_entry :> Widget.widget_t);
  add_row grid 2 "Output file:" (output_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);

  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "Encrypt" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             let key_filename = key_entry#get_text () in
             if key_filename = "" then failwith "The filename of the key is not set";
             let key_exists = try let _ = Unix.stat key_filename in true with Unix.Unix_error _ -> false in
             let key =
               if key_exists then
                 match Crypt.read_key_file key_filename with
                 | Ok k -> k
                 | Error msg -> failwith ("Error reading key: " ^ msg)
               else Crypt.generate_key key_filename
             in
             let content = Crypt.encrypt_file (db_entry#get_text ()) key in
             let output_filename = output_entry#get_text () in
             let oc = open_out_bin output_filename in
             output_string oc content;
             close_out oc;
             "Encrypted content written to " ^ output_filename
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

let build_decrypt_tab () =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let key_entry = make_entry ~placeholder:"/path/to/key" () in
  let input_entry = make_entry ~placeholder:"/path/to/encrypted-input" () in
  let db_entry = make_entry ~placeholder:"/path/to/write-decrypted-output" () in
  add_row grid 0 "Key file:" (key_entry :> Widget.widget_t);
  add_row grid 1 "Input file:" (input_entry :> Widget.widget_t);
  add_row grid 2 "Output database file:" (db_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);

  let output, scroll = make_output_view () in
  let btn = Button.new_with_label "Decrypt" in
  ignore
    (btn#on_clicked
       ~callback:(fun () ->
         let text =
           try
             match Crypt.read_key_file (key_entry#get_text ()) with
             | Error msg -> "Error reading key: " ^ msg
             | Ok key -> (
                 match Crypt.decrypt_file (input_entry#get_text ()) key with
                 | Error msg -> "Error decrypting file: " ^ msg
                 | Ok decrypted ->
                     let db_filename = db_entry#get_text () in
                     let oc = open_out_bin db_filename in
                     output_string oc decrypted;
                     close_out oc;
                     "Decrypted content written to " ^ db_filename)
           with exn -> "Error: " ^ describe_exn exn
         in
         set_output output text)
       ());
  vbox#append (btn :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  vbox

(* --- startup: ask for the database, then for the master key --- *)

let response_ok = 1
let response_cancel = 0

(* A plain text field (rather than a native "Save" dialog) is used so that
   typing the path of a brand-new database never triggers the OS's "replace
   existing file?" prompt, which is confusing when the intent is simply to
   open a database that already exists. "Browse..." only ever opens an
   `OPEN`-mode picker (for an existing file); creating a new database is
   done by typing its path directly. *)
let ask_database_path ~(parent : Window.window_t) ~on_cancel on_chosen =
  let dialog = Dialog.new_ () in
  dialog#set_title (Some "Base de données perdoc");
  dialog#set_transient_for (Some parent);
  dialog#set_modal true;

  let content = dialog#get_content_area () in
  content#set_margin_top 12;
  content#set_margin_bottom 12;
  content#set_margin_start 12;
  content#set_margin_end 12;
  content#set_spacing 8;

  let label = Label.new_ (Some "Chemin de la base de données (existante, ou à créer) :") in
  label#set_xalign 0.0;
  let path_entry = make_entry ~placeholder:"/path/to/perdoc.db" () in
  path_entry#set_activates_default true;
  let browse_btn = Button.new_with_label "Parcourir…" in
  let path_row = Box.new_ `HORIZONTAL 8 in
  path_row#append (path_entry :> Widget.widget_t);
  path_row#append (browse_btn :> Widget.widget_t);
  let error_label = Label.new_ (Some "") in
  error_label#set_xalign 0.0;
  content#append (label :> Widget.widget_t);
  content#append (path_row :> Widget.widget_t);
  content#append (error_label :> Widget.widget_t);

  ignore
    (browse_btn#on_clicked
       ~callback:(fun () ->
         let chooser =
           File_chooser_native.new_
             (Some "Choisir une base de données perdoc existante")
             (Some parent) `OPEN (Some "Choisir") (Some "Annuler")
         in
         ignore
           (chooser#on_response
              ~callback:(fun ~response_id ->
                if Ocgtk_gtk.Gtk_enums.responsetype_of_int response_id = `ACCEPT then
                  match chooser#get_file () with
                  | Some file -> (
                      match file#get_path () with
                      | Some path -> path_entry#set_text path
                      | None -> ())
                  | None -> ())
              ());
         chooser#show ())
       ());

  ignore (dialog#add_button "Annuler" response_cancel);
  ignore (dialog#add_button "Valider" response_ok);
  dialog#set_default_response response_ok;

  ignore
    (dialog#on_response
       ~callback:(fun ~response_id ->
         if response_id = response_ok then
           let path = String.trim (path_entry#get_text ()) in
           if path = "" then error_label#set_text "Le chemin ne peut pas être vide."
           else begin
             dialog#destroy ();
             on_chosen path
           end
         else begin
           dialog#destroy ();
           on_cancel ()
         end)
       ());
  dialog#present ()

let ask_master_key ~(parent : Window.window_t) ~on_cancel on_key =
  let dialog = Dialog.new_ () in
  dialog#set_title (Some "Master key");
  dialog#set_transient_for (Some parent);
  dialog#set_modal true;

  let content = dialog#get_content_area () in
  content#set_margin_top 12;
  content#set_margin_bottom 12;
  content#set_margin_start 12;
  content#set_margin_end 12;
  content#set_spacing 8;

  let label = Label.new_ (Some "Entrez la master key :") in
  label#set_xalign 0.0;
  let key_entry = Password_entry.new_ () in
  key_entry#set_placeholder_text "Master key";
  key_entry#set_activates_default true;
  key_entry#set_width_chars 70;
  key_entry#set_show_peek_icon true;
  let error_label = Label.new_ (Some "") in
  error_label#set_xalign 0.0;
  content#append (label :> Widget.widget_t);
  content#append (key_entry :> Widget.widget_t);
  content#append (error_label :> Widget.widget_t);

  ignore (dialog#add_button "Annuler" response_cancel);
  ignore (dialog#add_button "Valider" response_ok);
  dialog#set_default_response response_ok;

  ignore
    (dialog#on_response
       ~callback:(fun ~response_id ->
         if response_id = response_ok then
           match Crypt.parse_key ~what:"The master key" (key_entry#get_text ()) with
           | Ok key ->
               dialog#destroy ();
               on_key key
           | Error msg -> error_label#set_text msg
         else begin
           dialog#destroy ();
           on_cancel ()
         end)
       ());
  dialog#present ()

(* [build_window] and [open_database] are mutually recursive: the "Changer
   de base…" bar built by [build_window] re-runs [open_database] to switch
   to another database without restarting the application; cancelling that
   switch is a no-op (the currently open database and its tabs are left
   untouched, unlike the very first, startup-time selection). *)
let rec build_window (window : Window.window_t) db_path db master_key =
  let outer = Box.new_ `VERTICAL 0 in

  let bar = Box.new_ `HORIZONTAL 8 in
  bar#set_margin_top 8;
  bar#set_margin_bottom 8;
  bar#set_margin_start 8;
  bar#set_margin_end 8;
  let path_label = Label.new_ (Some (Printf.sprintf "Base : %s" db_path)) in
  path_label#set_xalign 0.0;
  path_label#set_hexpand true;
  let switch_btn = Button.new_with_label "Changer de base…" in
  ignore
    (switch_btn#on_clicked
       ~callback:(fun () ->
         ask_database_path ~parent:window ~on_cancel:(fun () -> ()) (fun new_path ->
             open_database ~window ~on_cancel:(fun () -> ()) new_path))
       ());
  bar#append (path_label :> Widget.widget_t);
  bar#append (switch_btn :> Widget.widget_t);

  let notebook = Notebook.new_ () in
  let add_tab title (tab : Widget.widget_t) =
    let tab_label = Label.new_ (Some title) in
    ignore (notebook#append_page tab (Some (tab_label :> Widget.widget_t)))
  in
  add_tab "Create DB" (build_createdb_tab db :> Widget.widget_t);
  add_tab "Add" (build_add_tab ~parent:window db master_key :> Widget.widget_t);
  add_tab "List / Search" (build_list_tab db master_key :> Widget.widget_t);
  add_tab "Get" (build_get_tab db master_key :> Widget.widget_t);
  add_tab "Encrypt" (build_encrypt_tab () :> Widget.widget_t);
  add_tab "Decrypt" (build_decrypt_tab () :> Widget.widget_t);
  notebook#set_vexpand true;

  outer#append (bar :> Widget.widget_t);
  outer#append (notebook :> Widget.widget_t);
  window#set_child (Some (outer :> Widget.widget_t))

and open_database ~(window : Window.window_t) ~on_cancel db_path =
  let db = Cli.get_connection db_path in
  Common.create_database_schema db;
  Config.save_db_path db_path;
  window#set_title (Some (Printf.sprintf "perdoc — %s" db_path));
  ask_master_key ~parent:window ~on_cancel (fun master_key ->
      build_window window db_path db master_key)

let activate app =
  let window = Window.new_ () in
  window#set_title (Some "perdoc");
  window#set_default_size 720 560;

  app#hold ();
  ignore
    (window#on_close_request
       ~callback:(fun () ->
         app#release ();
         false)
       ());
  window#present ();

  let on_cancel () = exit 0 in
  match Config.usable_db_path () with
  | Some db_path -> open_database ~window ~on_cancel db_path
  | None -> ask_database_path ~parent:window ~on_cancel (fun db_path -> open_database ~window ~on_cancel db_path)

let () =
  ignore (Ocgtk_gtk.GMain.init ());
  let app = Application.new_ (Some "org.perdoc.Gui") [ `DEFAULT_FLAGS ] in
  ignore (app#on_activate ~callback:(fun () -> activate app) ());
  let status = app#run 0 None in
  exit status
