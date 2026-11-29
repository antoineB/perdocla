(* GTK4 graphical front-end for the perdoc CLI commands (see cli.ml). *)

open Ocgtk_gtk.Gtk

let describe_exn = function
  | Failure msg -> msg
  | Sqlite3.Error msg -> "SQLite error: " ^ msg
  | exn -> Printexc.to_string exn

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
  (* Capture phase: Entry has its own internal click gesture (for cursor
     placement/selection) that otherwise claims the press first and starves
     this one, added in the default bubble phase, of its callback. *)
  click#set_propagation_phase `CAPTURE;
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

(* A checkbox per existing tag, followed by one or more text fields (each
   for one brand-new tag not yet in the database) and a "+" button that
   appends another such field. The row is a FlowBox rather than a plain
   horizontal box so that once there are more than 5 tags it wraps onto
   further lines (5 per line) instead of growing off-screen. Every new
   field is re-appended right before the "+" button, so the button -
   removed and re-appended each time - always stays last. *)
let make_tags_row ?(preselected = []) db master_key =
  let tags_box = Flow_box.new_ () in
  tags_box#set_selection_mode `NONE;
  tags_box#set_max_children_per_line 5;
  tags_box#set_column_spacing 8;
  tags_box#set_row_spacing 8;
  let tag_checks =
    List.map
      (fun (tag, _count) ->
        let cb = Check_button.new_with_label (Some tag) in
        if List.mem tag preselected then cb#set_active true;
        tags_box#append (cb :> Widget.widget_t);
        (tag, cb))
      (try Common.list_tags db master_key with _ -> [])
  in
  let new_tag_entries = ref [] in
  let plus_btn = Button.new_with_label "+" in
  tags_box#append (plus_btn :> Widget.widget_t);
  let add_new_tag_field () =
    let entry = make_entry ~placeholder:"new tag" () in
    new_tag_entries := !new_tag_entries @ [ entry ];
    tags_box#remove (plus_btn :> Widget.widget_t);
    tags_box#append (entry :> Widget.widget_t);
    tags_box#append (plus_btn :> Widget.widget_t)
  in
  add_new_tag_field ();
  ignore (plus_btn#on_clicked ~callback:add_new_tag_field ());
  let selected_tags () =
    let from_checks =
      List.filter_map (fun (tag, cb) -> if cb#get_active () then Some tag else None) tag_checks
    in
    let from_entries =
      List.filter_map
        (fun entry -> match String.trim (entry#get_text ()) with "" -> None | tag -> Some tag)
        !new_tag_entries
    in
    from_checks @ from_entries
  in
  (tags_box, selected_tags)

let build_add_tab ~parent db master_key =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let file_entry = make_browsable_file_entry ~parent ~placeholder:"/path/to/file-or-directory" () in
  let tags_box, selected_tags = make_tags_row db master_key in
  let no_index = Check_button.new_with_label (Some "Do not build search index") in
  let single_document =
    Check_button.new_with_label
      (Some "Single document (several files = pages of the same document)")
  in
  add_row grid 0 "File / directory:" (file_entry :> Widget.widget_t);
  add_row grid 1 "Tags:" (tags_box :> Widget.widget_t);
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
             let tags = selected_tags () in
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

(* Dialog opened by a page's "Save" button: lets the destination path (its
   text field pre-filled with a sensible default) be reviewed or edited
   before writing that page's decrypted content to disk. *)
let open_save_page_dialog ~(parent : Window.window_t) db master_key page ~default_name =
  let dialog = Dialog.new_ () in
  dialog#set_title (Some "Save page");
  dialog#set_transient_for (Some parent);
  dialog#set_modal true;

  let content = dialog#get_content_area () in
  content#set_margin_top 12;
  content#set_margin_bottom 12;
  content#set_margin_start 12;
  content#set_margin_end 12;
  content#set_spacing 8;

  let label = Label.new_ (Some "Save to:") in
  label#set_xalign 0.0;
  let path_entry = make_entry ~placeholder:"/path/to/file" () in
  path_entry#set_text default_name;
  content#append (label :> Widget.widget_t);
  content#append (path_entry :> Widget.widget_t);

  let status_label = Label.new_ (Some "") in
  status_label#set_xalign 0.0;
  content#append (status_label :> Widget.widget_t);

  let btn_row = Box.new_ `HORIZONTAL 8 in
  let save_btn = Button.new_with_label "Save" in
  let cancel_btn = Button.new_with_label "Cancel" in
  btn_row#append (save_btn :> Widget.widget_t);
  btn_row#append (cancel_btn :> Widget.widget_t);
  content#append (btn_row :> Widget.widget_t);

  ignore
    (save_btn#on_clicked
       ~callback:(fun () ->
         match Common.decrypt_page db page master_key with
         | Error msg -> status_label#set_text ("Error: " ^ msg)
         | Ok content_str -> (
             try
               let oc = open_out_bin (String.trim (path_entry#get_text ())) in
               output_string oc content_str;
               close_out oc;
               dialog#destroy ()
             with exn -> status_label#set_text ("Error: " ^ describe_exn exn)))
       ());

  ignore (cancel_btn#on_clicked ~callback:(fun () -> dialog#destroy ()) ());

  dialog#present ()

(* Dialog opened by clicking a row in the List / Search tab's results: shows
   the document's pages, lets its tags/date/title be edited or its content
   opened with the default program or saved to disk, and can delete the
   document outright. [on_changed] is called after any edit or deletion so
   the caller can refresh its own state (the search results and the
   tag-filter checkboxes). *)
let open_document_dialog ~(parent : Window.window_t) db master_key document_id ~on_changed =
  match Common.get_document db document_id with
  | None -> ()
  | Some doc ->
      let dialog = Dialog.new_ () in
      dialog#set_title (Some (Printf.sprintf "Document %d" document_id));
      dialog#set_transient_for (Some parent);
      dialog#set_modal true;

      let content = dialog#get_content_area () in
      content#set_margin_top 12;
      content#set_margin_bottom 12;
      content#set_margin_start 12;
      content#set_margin_end 12;
      content#set_spacing 8;

      let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
      let header = Label.new_ (Some (Printf.sprintf "%s (%s)" name doc.Common.created_at)) in
      header#set_xalign 0.0;
      content#append (header :> Widget.widget_t);

      let grid = make_grid () in
      let date_entry = make_entry ~placeholder:"YYYY-MM-DD" () in
      let title_entry = make_entry ~placeholder:"title" () in
      (match Common.document_date db document_id with Some d -> date_entry#set_text d | None -> ());
      (match doc.Common.title with Some t -> title_entry#set_text t | None -> ());
      add_row grid 0 "Date:" (date_entry :> Widget.widget_t);
      add_row grid 1 "Title:" (title_entry :> Widget.widget_t);
      content#append (grid :> Widget.widget_t);

      let tags_label = Label.new_ (Some "Tags:") in
      tags_label#set_xalign 0.0;
      let existing_tags = try Common.document_tags db document_id master_key with _ -> [] in
      let tags_box, selected_tags = make_tags_row ~preselected:existing_tags db master_key in
      content#append (tags_label :> Widget.widget_t);
      content#append (tags_box :> Widget.widget_t);

      let status_label = Label.new_ (Some "") in
      status_label#set_xalign 0.0;

      let pages = Common.get_pages db document_id in
      let pages_label = Label.new_ (Some (Printf.sprintf "Pages (%d):" (List.length pages))) in
      pages_label#set_xalign 0.0;
      content#append (pages_label :> Widget.widget_t);
      List.iter
        (fun page ->
          let row = Box.new_ `HORIZONTAL 8 in
          let lbl =
            Label.new_
              (Some
                 (Printf.sprintf "  #%d — order %d — %d bytes" page.Common.page_id page.Common.page_order
                    page.Common.content_length))
          in
          lbl#set_xalign 0.0;
          let view_btn = Button.new_with_label "View" in
          ignore
            (view_btn#on_clicked
               ~callback:(fun () ->
                 match Common.consult_page db doc.Common.mimetype page master_key with
                 | Ok () -> ()
                 | Error msg -> status_label#set_text ("Error: " ^ msg))
               ());
          let save_page_btn = Button.new_with_label "Save" in
          ignore
            (save_page_btn#on_clicked
               ~callback:(fun () ->
                 let default_name =
                   (* Insert "_<page order>" before the extension, if any, rather than
                      after it - e.g. "report.pdf" + page 2 -> "report_2.pdf". *)
                   match String.rindex_opt doc.Common.filename '.' with
                   | Some dot when dot > 0 ->
                       Printf.sprintf "%s_%d%s"
                         (String.sub doc.Common.filename 0 dot)
                         page.Common.page_order
                         (String.sub doc.Common.filename dot (String.length doc.Common.filename - dot))
                   | _ -> Printf.sprintf "%s_%d" doc.Common.filename page.Common.page_order
                 in
                 open_save_page_dialog ~parent:(dialog :> Window.window_t) db master_key page ~default_name)
               ());
          row#append (lbl :> Widget.widget_t);
          row#append (view_btn :> Widget.widget_t);
          row#append (save_page_btn :> Widget.widget_t);
          content#append (row :> Widget.widget_t))
        pages;

      content#append (status_label :> Widget.widget_t);

      let btn_row = Box.new_ `HORIZONTAL 8 in
      let save_btn = Button.new_with_label "Save" in
      let delete_btn = Button.new_with_label "Delete document" in
      let close_btn = Button.new_with_label "Close" in
      btn_row#append (save_btn :> Widget.widget_t);
      btn_row#append (delete_btn :> Widget.widget_t);
      btn_row#append (close_btn :> Widget.widget_t);
      content#append (btn_row :> Widget.widget_t);

      ignore
        (save_btn#on_clicked
           ~callback:(fun () ->
             try
               (match String.trim (date_entry#get_text ()) with
                | "" -> ()
                | date_str ->
                    Common.check_date date_str;
                    Common.update_date_to_document db document_id date_str);
               (match String.trim (title_entry#get_text ()) with
                | "" -> ()
                | title -> Common.update_title_to_document db document_id title);
               (match List.filter (fun tag -> not (List.mem tag existing_tags)) (selected_tags ()) with
                | [] -> ()
                | new_tags -> List.iter (fun tag -> Common.add_tag_to_document db document_id tag master_key) new_tags);
               dialog#destroy ();
               on_changed ()
             with exn -> status_label#set_text ("Error: " ^ describe_exn exn))
           ());

      ignore
        (delete_btn#on_clicked
           ~callback:(fun () ->
             let confirm_dialog = Dialog.new_ () in
             confirm_dialog#set_title (Some "Confirm deletion");
             confirm_dialog#set_transient_for (Some (dialog :> Window.window_t));
             confirm_dialog#set_modal true;
             let confirm_content = confirm_dialog#get_content_area () in
             confirm_content#set_margin_top 12;
             confirm_content#set_margin_bottom 12;
             confirm_content#set_margin_start 12;
             confirm_content#set_margin_end 12;
             let confirm_label =
               Label.new_ (Some (Printf.sprintf "Delete document %d? This cannot be undone." document_id))
             in
             confirm_label#set_xalign 0.0;
             confirm_content#append (confirm_label :> Widget.widget_t);
             let cancel_response = 0 and delete_response = 1 in
             ignore (confirm_dialog#add_button "Cancel" cancel_response);
             ignore (confirm_dialog#add_button "Delete" delete_response);
             confirm_dialog#set_default_response cancel_response;
             ignore
               (confirm_dialog#on_response
                  ~callback:(fun ~response_id ->
                    confirm_dialog#destroy ();
                    if response_id = delete_response then
                      if Common.delete_document db document_id then begin
                        dialog#destroy ();
                        on_changed ()
                      end
                      else status_label#set_text "Error: document not found.")
                  ());
             confirm_dialog#present ())
           ());

      ignore (close_btn#on_clicked ~callback:(fun () -> dialog#destroy ()) ());

      dialog#present ()

let build_list_tab ~(parent : Window.window_t) db master_key =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let search_entry = make_entry ~placeholder:"free text search" () in
  let date_entry = make_entry ~placeholder:"YYYY, YYYY-MM or YYYY-MM-DD" () in
  let mime_entry = make_entry ~placeholder:"e.g. application/pdf" () in
  let filename_entry = make_entry ~placeholder:"filename contains…" () in
  add_row grid 0 "Search text:" (search_entry :> Widget.widget_t);
  add_row grid 1 "Date:" (date_entry :> Widget.widget_t);
  add_row grid 2 "Mime type:" (mime_entry :> Widget.widget_t);
  add_row grid 3 "Filename:" (filename_entry :> Widget.widget_t);

  (* One checkbox per tag that exists in the database, all on the same
     line, rather than a free-text field: a filter can only ever match
     tags that already exist. [refresh_tags] rebuilds this row from the
     database; the caller re-runs it every time this tab is switched to,
     so tags added elsewhere (e.g. the Add tab) show up without restarting
     the app. *)
  let tags_box = Flow_box.new_ () in
  tags_box#set_selection_mode `NONE;
  tags_box#set_max_children_per_line 5;
  tags_box#set_column_spacing 8;
  tags_box#set_row_spacing 8;
  let tag_checks = ref [] in
  let refresh_tags () =
    tags_box#remove_all ();
    tag_checks :=
      List.map
        (fun (tag, _count) ->
          let cb = Check_button.new_with_label (Some tag) in
          tags_box#append (cb :> Widget.widget_t);
          (tag, cb))
        (try Common.list_tags db master_key with _ -> [])
  in
  refresh_tags ();
  add_row grid 4 "Tags:" (tags_box :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);

  let none_if_empty s = if s = "" then None else Some s in

  let status_label = Label.new_ (Some "") in
  status_label#set_xalign 0.0;

  (* Search results as clickable rows rather than plain text: activating
     one (single click - GtkListBox's default) opens the document dialog.
     [results_ids] tracks, in the same order as the rows, which document
     each one is - a row's position (GList_box_row.get_index) is the only
     thing the row-activated signal hands back. *)
  let list_box = List_box.new_ () in
  let results_ids = ref [||] in
  let scroll = Scrolled_window.new_ () in
  scroll#set_child (Some (list_box :> Widget.widget_t));
  scroll#set_vexpand true;

  let run_search () =
    try
      let tags = List.filter_map (fun (tag, cb) -> if cb#get_active () then Some tag else None) !tag_checks in
      let documents =
        Common.search_documents db
          (none_if_empty (search_entry#get_text ()))
          (none_if_empty (date_entry#get_text ()))
          (none_if_empty (mime_entry#get_text ()))
          (none_if_empty (filename_entry#get_text ()))
          tags (Some master_key)
      in
      list_box#remove_all ();
      results_ids := Array.of_list (List.map (fun doc -> doc.Common.id) documents);
      (match documents with
       | [] -> status_label#set_text "No document found."
       | docs -> status_label#set_text (Printf.sprintf "%d document(s)." (List.length docs)));
      List.iter
        (fun doc ->
          let name = match doc.Common.title with Some t -> t | None -> doc.Common.filename in
          let lbl = Label.new_ (Some (Printf.sprintf "%d: %s (%s)" doc.Common.id name doc.Common.created_at)) in
          lbl#set_xalign 0.0;
          list_box#append (lbl :> Widget.widget_t))
        documents
    with exn ->
      list_box#remove_all ();
      results_ids := [||];
      status_label#set_text ("Error: " ^ describe_exn exn)
  in

  ignore
    (list_box#on_row_activated
       ~callback:(fun ~row ->
         let index = row#get_index () in
         if index >= 0 && index < Array.length !results_ids then
           open_document_dialog ~parent db master_key (!results_ids).(index) ~on_changed:(fun () ->
               run_search ();
               refresh_tags ()))
       ());

  let btn = Button.new_with_label "Search" in
  ignore (btn#on_clicked ~callback:run_search ());

  vbox#append (btn :> Widget.widget_t);
  vbox#append (status_label :> Widget.widget_t);
  vbox#append (scroll :> Widget.widget_t);
  (vbox, refresh_tags)

let build_encrypt_tab () =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let db_entry = make_entry ~placeholder:"/path/to/perdoc.db (file to encrypt)" () in
  let key_entry = make_entry ~placeholder:"/path/to/key" () in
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
             if not key_exists then failwith "key filename doesn't exist";
             let key =
               match Crypt.read_key_file key_filename with
               | Ok k -> k
               | Error msg -> failwith ("Error reading key: " ^ msg)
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

(* Lets the [consult_executable] table (mime type -> program used to open a
   document/page, see [Common.consult_binary]) be listed, added to, edited
   and removed from. Unlike tags, mime types and executables are stored in
   the clear, so no master key is needed here. *)
let build_consult_tab db =
  let vbox = make_tab_container () in
  let grid = make_grid () in
  let mime_entry = make_entry ~placeholder:"e.g. application/pdf" () in
  let executable_entry = make_entry ~placeholder:"e.g. /usr/bin/evince (empty = remove, use OS default)" () in
  add_row grid 0 "Mime type:" (mime_entry :> Widget.widget_t);
  add_row grid 1 "Executable:" (executable_entry :> Widget.widget_t);
  vbox#append (grid :> Widget.widget_t);

  let status_label = Label.new_ (Some "") in
  status_label#set_xalign 0.0;

  let list_box = List_box.new_ () in
  let scroll = Scrolled_window.new_ () in
  scroll#set_child (Some (list_box :> Widget.widget_t));
  scroll#set_vexpand true;

  let rec refresh () =
    list_box#remove_all ();
    List.iter
      (fun (mime_type, executable) ->
        let row = Box.new_ `HORIZONTAL 8 in
        let lbl = Label.new_ (Some (Printf.sprintf "%s → %s" mime_type executable)) in
        lbl#set_xalign 0.0;
        lbl#set_hexpand true;
        let edit_btn = Button.new_with_label "Edit" in
        ignore
          (edit_btn#on_clicked
             ~callback:(fun () ->
               mime_entry#set_text mime_type;
               executable_entry#set_text executable)
             ());
        let delete_btn = Button.new_with_label "Delete" in
        ignore
          (delete_btn#on_clicked
             ~callback:(fun () ->
               ignore (Common.delete_consult_executable db mime_type);
               status_label#set_text (Printf.sprintf "Removed %s." mime_type);
               refresh ())
             ());
        row#append (lbl :> Widget.widget_t);
        row#append (edit_btn :> Widget.widget_t);
        row#append (delete_btn :> Widget.widget_t);
        list_box#append (row :> Widget.widget_t))
      (Common.list_consult_executables db)
  in
  refresh ();

  let save_btn = Button.new_with_label "Save" in
  ignore
    (save_btn#on_clicked
       ~callback:(fun () ->
         let mime_type = String.trim (mime_entry#get_text ()) in
         let executable = String.trim (executable_entry#get_text ()) in
         if mime_type = "" then status_label#set_text "Error: mime type is required"
         else begin
           if executable = "" then ignore (Common.delete_consult_executable db mime_type)
           else Common.set_consult_executable db mime_type executable;
           mime_entry#set_text "";
           executable_entry#set_text "";
           status_label#set_text "Saved.";
           refresh ()
         end)
       ());

  vbox#append (save_btn :> Widget.widget_t);
  vbox#append (status_label :> Widget.widget_t);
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

let ask_master_key ~(parent : Window.window_t) ~db ~on_cancel on_key =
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
         if response_id = response_ok then begin
           (* Key stretching costs ~1s (see [Common.master_key_of_passphrase])
              and blocks the main loop, so the label is set and the pending
              events drained *first* - otherwise the message would only be
              painted once the work it announces is already over. *)
           error_label#set_text "Dérivation de la clé…";
           while Ocgtk_gtk.GMain.iteration false do () done;
           match Common.master_key_of_passphrase db (key_entry#get_text ()) with
           | Ok key ->
               dialog#destroy ();
               on_key key
           | Error msg -> error_label#set_text msg
         end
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
    notebook#append_page tab (Some (tab_label :> Widget.widget_t))
  in
  ignore (add_tab "Create DB" (build_createdb_tab db :> Widget.widget_t));
  ignore (add_tab "Add" (build_add_tab ~parent:window db master_key :> Widget.widget_t));
  let list_vbox, refresh_list_tags = build_list_tab ~parent:window db master_key in
  let list_page_num = add_tab "List / Search" (list_vbox :> Widget.widget_t) in
  ignore (add_tab "Encrypt" (build_encrypt_tab () :> Widget.widget_t));
  ignore (add_tab "Decrypt" (build_decrypt_tab () :> Widget.widget_t));
  ignore (add_tab "Consult programs" (build_consult_tab db :> Widget.widget_t));
  notebook#set_vexpand true;

  (* The tag checkboxes on the List / Search tab are rebuilt from the
     database every time that tab is switched to, so tags added elsewhere
     since the window was opened (e.g. via the Add tab) show up without
     restarting the app. *)
  ignore
    (notebook#on_switch_page
       ~callback:(fun ~page:_ ~page_num -> if page_num = list_page_num then refresh_list_tags ())
       ());

  outer#append (bar :> Widget.widget_t);
  outer#append (notebook :> Widget.widget_t);
  window#set_child (Some (outer :> Widget.widget_t))

and open_database ~(window : Window.window_t) ~on_cancel db_path =
  let db = Cli.get_connection db_path in
  Common.create_database_schema db;
  Config.save_db_path db_path;
  window#set_title (Some (Printf.sprintf "perdoc — %s" db_path));
  ask_master_key ~parent:window ~db ~on_cancel (fun master_key ->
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
  Prctl.set_not_dumpable ();
  Crypt.use_dev_urandom ();
  ignore (Ocgtk_gtk.GMain.init ());
  let app = Application.new_ (Some "org.perdoc.Gui") [ `DEFAULT_FLAGS ] in
  ignore (app#on_activate ~callback:(fun () -> activate app) ());
  let status = app#run 0 None in
  exit status
