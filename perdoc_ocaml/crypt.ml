(* Cryptography module for perdoc - OCaml version with stdlib only *)
module Urandom = Urandom

let use_dev_urandom () =
  let g = Mirage_crypto_rng.create (module Urandom) in
  Mirage_crypto_rng.set_default_generator g

let read_file filename =
  let ic = open_in_bin filename in
  let len = in_channel_length ic in
  let buf = Bytes.create len in
  really_input ic buf 0 len;
  close_in ic;
  Bytes.to_string buf

let write_file filename content =
  let oc = open_out_bin filename in
  output_string oc content;
  close_out oc

(* Key generation *)
let generate_key key_filename =
  let key = Mirage_crypto_rng.generate 32 in
  write_file key_filename (Hex.to_string (Hex.of_cstruct (Cstruct.of_string key)));
  key

(* File encryption *)
let encrypt_file filename key =
  let content = read_file filename in
  let cipher = Mirage_crypto.AES.GCM.of_secret key in
  let _ = use_dev_urandom () in
  let nonce = Mirage_crypto_rng.generate 12 in
  let ciphertext = Mirage_crypto.AES.GCM.authenticate_encrypt ~key:cipher ~nonce content in
  nonce ^ ciphertext

(* File decryption *)
let decrypt_file filename key =
  let content = read_file filename in
  if String.length content < 12 then
    Error "ciphertext too short"
  else
    let nonce = String.sub content 0 12 in
    let ciphertext = String.sub content 12 (String.length content - 12) in
    let cipher = Mirage_crypto.AES.GCM.of_secret key in
    match Mirage_crypto.AES.GCM.authenticate_decrypt ~key:cipher ~nonce ciphertext with
    | Some plaintext -> Ok plaintext
    | None -> Error "decryption failed"

(* Parses a key given either as hex-encoded text or as 32 raw bytes
   (the two forms accepted in key files, also used for a key typed
   directly by a user). [what] names the source in the error message. *)
let parse_key ~what content =
  try
    let hex = Hex.of_string content in
    let key = Hex.to_cstruct hex in
    if Cstruct.length key = 32 then
      Ok (Cstruct.to_string key)
    else
      Error (Printf.sprintf "%s should be 32 bytes length" what)
  with _ ->
    if String.length content = 32 then
      Ok content
    else
      Error (Printf.sprintf "%s should be 32 bytes length" what)

(* Key file reading *)
let read_key_file filename =
  parse_key ~what:(Printf.sprintf "The file %s" filename) (read_file filename)
