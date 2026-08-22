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

(* Only ever used for key files, hence 0600 rather than [open_out_bin]'s
   0666-minus-umask: a master key readable by every other account on the
   machine defeats the point of encrypting anything. [open_out_gen] applies
   the mode on creation only, so an already-existing (and possibly
   world-readable) file is tightened explicitly. *)
let write_file filename content =
  let oc = open_out_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o600 filename in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc content);
  try Unix.chmod filename 0o600 with Unix.Unix_error _ -> ()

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

(* Key file reading. A key file holds 32 bytes straight from the system RNG
   (see [generate_key]), so it is already a full-entropy AES key and is used
   as-is - unlike a key typed by a human, which must go through the KDF
   below. *)
let read_key_file filename =
  parse_key ~what:(Printf.sprintf "The file %s" filename) (read_file filename)

(* --- deriving a master key from a typed passphrase --- *)

let to_hex s =
  String.concat "" (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))

let of_hex h =
  if String.length h mod 2 <> 0 then None
  else
    try Some (String.init (String.length h / 2)
                (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2))))
    with _ -> None

(* PBKDF2-HMAC-SHA256 (RFC 2898 section 5.2), checked against the RFC 7914
   section 11 test vectors. Used instead of a memory-hard function only
   because Argon2id would mean a new C dependency; it is the weaker choice
   against GPU attackers, but it is what turns an offline guess from "one
   AES-GCM open" into [iterations] HMACs. *)
let pbkdf2_sha256 ~password ~salt ~iterations ~length =
  let hmac data = Digestif.SHA256.(to_raw_string (hmac_string ~key:password data)) in
  let h_len = 32 in
  let block_count = (length + h_len - 1) / h_len in
  let buf = Buffer.create (block_count * h_len) in
  for i = 1 to block_count do
    let counter =
      let b = Bytes.create 4 in
      Bytes.set_int32_be b 0 (Int32.of_int i);
      Bytes.to_string b
    in
    let u1 = hmac (salt ^ counter) in
    let acc = Bytes.of_string u1 in
    let u = ref u1 in
    for _ = 2 to iterations do
      let next = hmac !u in
      String.iteri
        (fun j c -> Bytes.set acc j (Char.chr (Char.code (Bytes.get acc j) lxor Char.code c)))
        next;
      u := next
    done;
    Buffer.add_bytes buf acc
  done;
  String.sub (Buffer.contents buf) 0 length

type kdf_params = { iterations : int; salt : string }

(* OWASP's 2023 floor for PBKDF2-HMAC-SHA256, ~1.2s on a current desktop.
   Recorded per database rather than hardcoded at the point of use, so this
   can be raised later without locking existing databases out. *)
let default_kdf_iterations = 600_000
let kdf_salt_length = 16

(* "pbkdf2-sha256$<iterations>$<hex salt>": self-describing, so a database
   written by a future version using another algorithm is recognised as
   such instead of being silently fed to this one. The salt is not secret -
   it only has to be unique per database - so it is stored in the clear,
   which it must be: it is needed before any key exists. *)
let kdf_params_to_string p =
  Printf.sprintf "pbkdf2-sha256$%d$%s" p.iterations (to_hex p.salt)

let kdf_params_of_string s =
  match String.split_on_char '$' s with
  | [ "pbkdf2-sha256"; iterations; salt ] -> (
      match int_of_string_opt iterations, of_hex salt with
      | Some iterations, Some salt when iterations > 0 && salt <> "" ->
          Ok { iterations; salt }
      | _ -> Error "Malformed KDF parameters")
  | _ -> Error (Printf.sprintf "Unsupported key derivation scheme in %S" s)

let generate_kdf_params () =
  let _ = use_dev_urandom () in
  { iterations = default_kdf_iterations; salt = Mirage_crypto_rng.generate kdf_salt_length }

let derive_key params passphrase =
  pbkdf2_sha256 ~password:passphrase ~salt:params.salt ~iterations:params.iterations ~length:32
