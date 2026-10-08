(* Bindings to prctl(2) *)

external set_not_dumpable : unit -> unit = "caml_prctl_set_not_dumpable"
