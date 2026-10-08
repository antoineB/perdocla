(* Main module for perdoc - OCaml version with Eio *)

module Cli = Cli

let main () =
  Prctl.set_not_dumpable ();
  Printexc.record_backtrace true;
  Crypt.use_dev_urandom ();
  match Cli.exec () with
  | Ok () -> ()
  | Error msg -> Printf.eprintf "Error: %s\n" msg

let () = main ()
