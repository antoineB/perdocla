(* Text extraction module for perdoc - OCaml version with stdlib only *)
(* Simplified text extraction - would need proper OCR libraries *)
let tesseract_extract _ _ =
  (* This would call tesseract OCR in a real implementation *)
  "Extracted text from image"

let mutool_convert _ _ =
  (* This would call mutool to convert PDF to images then OCR *)
  "Extracted text from PDF"

let extract_text filename (language : Inverted_index.language) =
  let mimetype = "application/octet-stream" in
  match mimetype with
  | "image/jpeg" | "image/png" ->
      let ic = open_in_bin filename in
      let len = in_channel_length ic in
      let content = Bytes.create len in
      really_input ic content 0 len;
      close_in ic;
      tesseract_extract (Bytes.to_string content) language
  | "application/pdf" -> mutool_convert filename language
  | _ -> ""