(* Main module for perdoc - OCaml version with Eio *)

module Cli = Cli

let main () =
  Printexc.record_backtrace true;
  match Cli.exec () with
  | Ok () -> ()
  | Error msg -> Printf.eprintf "Error: %s\n" msg

let () = main ()
