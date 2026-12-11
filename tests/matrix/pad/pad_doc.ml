open Optitrust
open Target
open Prelude

let _ = Flags.typechecking_mode := ProofPreserving

let _ =
  Run.script_cpp (fun _ ->
      !!Matrix.pad ~padded_dim:2 ~offset:1 [cFunDef "main"; cVarDef "a"];
  )
