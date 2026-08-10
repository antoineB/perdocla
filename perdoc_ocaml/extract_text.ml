(* Text extraction module for perdoc - OCaml version *)

let run_command cmd args =
  let full_args = Array.of_list (cmd :: args) in
  let pid = Unix.open_process_args cmd full_args in
  let _ = Unix.close_process pid in
  ()

let run_command_capture cmd args =
  let full_args = Array.of_list (cmd :: args) in
  let ic = Unix.open_process_args_in cmd full_args in
  let buf = Buffer.create 1024 in
  (try
    while true do
      Buffer.add_channel buf ic 4096
    done
  with End_of_file -> ());
  let _ = Unix.close_process_in ic in
  Buffer.contents buf

let command_available cmd =
  try
    let ic = Unix.open_process_in (Printf.sprintf "command -v %s" (Filename.quote cmd)) in
    let line = (try input_line ic with End_of_file -> "") in
    let _ = Unix.close_process_in ic in
    String.length (String.trim line) > 0
  with _ -> false

let tesseract_extract filename language =
  if not (command_available "tesseract") then begin
    Printf.eprintf "Warning: tesseract is not installed, cannot extract text from %s\n%!" filename;
    ""
  end
  else begin
    let lang_code = match language with
      | Inverted_index.French  -> "fra"
      | Inverted_index.English -> "eng"
    in
    run_command_capture "tesseract" [filename; "stdout"; "-l"; lang_code]
  end

let mutool_convert filename language =
  if not (command_available "mutool") then begin
    Printf.eprintf "Warning: mutool is not installed, cannot extract text from %s\n%!" filename;
    ""
  end
  else begin
    let dir = Filename.temp_file "perdoc" "pdf" in
    Unix.unlink dir;
    Unix.mkdir dir 0o700;
    let out_pattern = Filename.concat dir "out_%d.png" in
    run_command "mutool" ["convert"; "-F"; "png"; "-o"; out_pattern; filename];
    let entries = Sys.readdir dir in
    Array.sort String.compare entries;
    let total = Array.length entries in
    let buf = Buffer.create 1024 in
    Array.iteri (fun i entry ->
      Printf.eprintf "\r  OCR %s: image %d/%d%!" filename (i + 1) total;
      let path = Filename.concat dir entry in
      let text = tesseract_extract path language in
      Buffer.add_char buf ' ';
      Buffer.add_string buf text
    ) entries;
    if total > 0 then Printf.eprintf "\n%!";
    (try
      Array.iter (fun entry ->
        Unix.unlink (Filename.concat dir entry)
      ) (Sys.readdir dir)
    with _ -> ());
    (try Unix.rmdir dir with _ -> ());
    Buffer.contents buf
  end

let get_mime_type filename =
  try
    let cmd = Printf.sprintf "file --brief --mime-type %s" (Filename.quote filename) in
    let ic = Unix.open_process_in cmd in
    let result = (try input_line ic with End_of_file -> "") in
    let _ = Unix.close_process_in ic in
    String.trim result
  with _ -> "application/octet-stream"

let extract_text filename language =
  let mime = get_mime_type filename in
  match mime with
  | "image/jpeg" | "image/png" -> tesseract_extract filename language
  | "application/pdf"          -> mutool_convert filename language
  | _                          -> ""
