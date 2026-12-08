open Optitrust
open Target
open Prelude

let _ = Flags.typechecking_mode := Flags.ProofPreserving
(* let _ = Flags.recompute_resources_between_steps := true *)

let _ = Run.script_cpp (fun () ->
  (* !! Matrix.pad ~padded_dim:2 ~offset:1 [cFunDef "main1"; cVarDef "a"]; *)
  (* !! Matrix.pad ~padded_dim:1 ~offset:10 [cFunDef "main2"; cVarDef "a"];

  !! Matrix.pad ~padded_dim:1 ~offset:2 [cFunDef "main3"; cVarDef "a"];
  !! Matrix.pad ~padded_dim:2 ~offset:4 [cFunDef "main3"; cVarDef "a"];
  !! Matrix.pad ~padded_dim:3 ~offset:16 [cFunDef "main3"; cVarDef "a"];
  !! Matrix.pad ~padded_dim:4 ~offset:32 [cFunDef "main3"; cVarDef "b"]; *)
  Trace.recompute_resources ();
  )
