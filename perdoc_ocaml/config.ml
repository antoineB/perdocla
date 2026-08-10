(* Persists the path of the last database used (via --db on the CLI, or
   picked in the GUI), following the XDG Base Directory spec, so the user
   isn't required to repeat it on every run. *)

let rec mkdir_p dir =
  if dir = "" || dir = "/" || Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let config_dir () =
  match Sys.getenv_opt "XDG_CONFIG_HOME" with
  | Some dir when dir <> "" -> Filename.concat dir "perdoc"
  | _ -> Filename.concat (Sys.getenv "HOME") ".config/perdoc"

let config_file_path () = Filename.concat (config_dir ()) "config.json"

let read_db_path () =
  let path = config_file_path () in
  if not (Sys.file_exists path) then None
  else
    try
      match Yojson.Safe.from_file path with
      | `Assoc fields -> (
          match List.assoc_opt "database" fields with
          | Some (`String db_path) -> Some db_path
          | _ -> None)
      | _ -> None
    with _ -> None

(* --db (CLI) and the path typed in the GUI are both taken relative to
   wherever the process happens to be running; store an absolute path so the
   remembered database still resolves correctly from a different directory
   (or from the GUI, which has no meaningful "current directory" at all).
   Only the directory is resolved via [Unix.realpath] (also cleaning up any
   "." / ".." / symlinks) since the database file itself may not exist yet
   (e.g. `createdb`), and [realpath] requires its argument to exist. *)
let to_absolute path =
  let dir = Filename.dirname path in
  let base = Filename.basename path in
  let abs_dir =
    try Unix.realpath dir
    with Unix.Unix_error _ -> if Filename.is_relative dir then Filename.concat (Sys.getcwd ()) dir else dir
  in
  Filename.concat abs_dir base

let save_db_path db_path =
  mkdir_p (config_dir ());
  Yojson.Safe.to_file (config_file_path ()) (`Assoc [ ("database", `String (to_absolute db_path)) ])

(* [Some path] only when the config names a database whose file actually
   exists; this is what CLI and GUI startup both need before trusting it. *)
let usable_db_path () =
  match read_db_path () with
  | Some path when Sys.file_exists path && not (Sys.is_directory path) -> Some path
  | _ -> None
