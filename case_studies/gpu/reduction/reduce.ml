open Optitrust
open Prelude

let _ = Flags.typechecking_mode := Flags.ProofPreserving
let _ = Flags.recompute_resources_between_steps := false
let _ = Flags.disable_stringreprs := true
let _ = Flags.save_ast_for_steps := Some Flags.Steps_important
(* let _ = Flags.only_big_steps := true *)

let _ = Run.script_cpp (fun () -> ())
let int = trm_int
let log_tpb = 8
let tpb = 1 lsl log_tpb
let stride = 2

let stage_ok = fun i -> true (* i = 6 *)

let parallelize_reduction ?(temp_sums: string option) (inner_loop: string) (outer_loop: string) (sum_var: string): unit = begin
  bigstep (Printf.sprintf "parallelize reduction for %s,%s,%s" inner_loop outer_loop sum_var);
  let t = Option.unsome_or_else temp_sums (fresh_var_name ~prefix:"t") in
  let d = fresh_var_name ~prefix:"d" () in
  let t_scope = t ^ "_scope" in
  !! Sequence.intro ~mark:t_scope ~start:[tFirst; cForBody outer_loop] ~stop:[tLast; cForBody outer_loop] ();
  !! Variable.local_name ~var:sum_var ~local_var:t [cMark t_scope];
  !! Sequence.elim [cMark t_scope];
  !! Variable.insert ~name:d ~typ:typ_f32 ~value:(trm_get (trm_find_var sum_var [])) [cForBody outer_loop; tFirst];
  !! Accesses.shift_var ~inv:true ~factor:(trm_find_var d []) [cFor outer_loop; cVarDef t];
  !! Variable.inline [cVarDef d];
  !! Ghost.flatten_expr_rewrites [nbMulti; cWriteVar t; dRHS];
  !! Arith.simpl_surrounding_expr Arith.gather_rec [nbMulti; cVar sum_var];
  !! Resources.loop_minimize [occLast; cFor inner_loop];
  !! Loop.hoist [cVarDef t];
  !! Loop.fission [tBefore; cFor outer_loop; cWriteVar sum_var];
end

(* Create loop nest for kernel *)
let _ = Run.script_cpp_stage stage_ok (fun () ->
  !! Loop.tile (int (stride*tpb)) ~index:"bi" ~bound:TileDivides [cFor "i"];
  !! Loop.tile (int stride) ~index:"ti" ~bound:TileDivides [cFor "i"];
  !! Matrix.local_name_tile ~uninit_post:true ~var:"arr" ~local_var:"d_arr" [cFor "bi"];
  !! Matrix.memcpy [nbMulti; cFor "i1"];
)

(* Parallelize first-level reduction: threads sum `stride` number of elements in parallel *)
let _ = Run.script_cpp_stage stage_ok (fun () ->
  parallelize_reduction ~temp_sums:"tile" "i" "ti" "sum";
  Marks.rem_all_marks_rec [];
)

(* Parallelize top-level reduction: blocks sum `tpb` elements in parallel *)
let _ = Run.script_cpp_stage stage_ok (fun () ->
  parallelize_reduction ~temp_sums:"partial_sums" "ti" "bi" "sum";
  !! Loop.hoist_alloc ~dest:[tBefore; occFirst; cFor "bi"] [cVarDef "tile"];
  !! Matrix.local_name_tile ~uninit_pre:true ~var:"partial_sums" ~local_var:"d_partial_sums" [occFirst; cFor "bi"];
  !! Matrix.memcpy [nbMulti; cFor "i1"];
  Marks.rem_all_marks_rec [];
)

let replace_with_tree_reduce (logN: trm) (sum_instr: target) : unit =
  Nobrace_transfo.remove_after (fun () -> Target.iter (fun p ->
    let seq_ind,loop_p = Path.index_in_surrounding_loop p in

    let lhs, rhs = trm_inv ~error:"expected set" trm_set_inv (Target.resolve_path p) in
    let arr_get,_ = trm_inv ~error:"expected plus" trm_add_inv rhs in
    let arr = trm_inv ~error:"expected get" trm_get_inv arr_get in

    let range,_,instrs,contract = trm_inv ~error:"expected for" trm_for_inv_instrs (Target.resolve_path loop_p) in

    let _ = Mlist.split (seq_ind+1) instrs in (* post_ghosts *)

    let arr' = trm_subst_var range.index (trm_int 0) arr in
    let arr_alias_v = new_var (fresh_var_name ~prefix:"reduce_arr_" ()) in
    let decl_arr_alias = trm_let (arr_alias_v, Option.unsome arr.typ) arr' in

    let sum_temp_v = new_var (fresh_var_name ~prefix:"sum_temp_" ()) in
    let tree_reduce_var,_ = find_var "tree_reduce" [] in
    let reduce_call = trm_let (sum_temp_v, typ_f32)
      (trm_apps (trm_var tree_reduce_var)
      [trm_var arr_alias_v; logN; range.stop]) in

    let write_sum = trm_set lhs (trm_var sum_temp_v) in

    let _,invariant = List.nth (contract.invariant.linear) 0 in
    let open Resource_formula in
    let invariant_formula = Pattern.pattern_match invariant [
      Pattern.(formula_points_to __ !__ __) (fun model () ->
        (fun t -> trm_subst_var range.index t model))
    ] in

    let v = new_var "v" in
    (* TODO: reuse the post_ghosts to make this not admitted;
    the problem is that they would rewrite lhs ~~> a(i) + inv(i) -> lhs ~~> inv(i+1), as opposed to directly
    giving the equality a(i) + inv(i) = inv(i+1). This makes it difficult to prove the equality reduce_sum(N,A) = inv(N) by induction.*)
    (* TODO: this is also kind of broken in the current script, it skips a step in this admit -
      tree_reduce does not properly produce the reduce_sum equality, and this admit is hiding that *)
    let rewrite = Resource_trm.ghost_rewrite_linear ~admitted:true ~typ:typ_f32 ~into:(invariant_formula range.stop) (formula_fun [v, typ_f32] (formula_points_to ~mem_typ:mem_typ_any lhs (trm_var v))) in

    Target.apply_at_path (fun _ ->
      trm_seq_helper ~braces:false [
        Trm decl_arr_alias;
        Trm reduce_call;
        Trm write_sum;
        Trm (Resource_trm.ghost rewrite);
      ]
    ) loop_p
  ) sum_instr)

(* Parallelize block-level reduction using tree reduction: *)
let _ = Run.script_cpp_stage stage_ok (fun () ->
  (* NOTE: this inserts a Trm_arbitrary. that's why we reparse. *)
  let tree_reduction_path = (Filename.dirname (Trace.get_context ()).prefix) ^ "/tree_reduction.h" in
  !! Sequence.insert ~reparse:true (stmt (File.get_contents tree_reduction_path))[tBefore; cFunDef "reduce"];

  let sum_tg = [cFunDef "reduce"; cFor "bi"; cFor "ti"; cArrayWrite "d_partial_sums"] in
  !! Ghost.flatten_expr_rewrites (sum_tg @ [dRHS]);
  !! replace_with_tree_reduce (trm_int log_tpb) sum_tg;

  !! Resources.ensure_computed ();

  !! Function.inline_def [cFunDef "tree_reduce"];

  (* Mask writing of final result to only 1 thread *)
  !! Loop_basic.intro_loop_single_on ~index:"ti_f" (trm_int tpb) [tAfter; cFor "i" ~body:[cFor "t"]] [tAfter; occLast; cArrayWrite "d_partial_sums"];

  !! Resources.ensure_computed ();

  (* Inline tile read result *)
  !! Instr.move ~dest:[tAfter; cVarDef "out_sum"] [cVarDef ~regexp:true "sum_temp_.*"];
  !! Resources.ensure_computed ();
  (* FIXME: this is broken, necessary ?
  !! Variable.inline [cVarDef "out_sum"];
  !! Resources.ensure_computed (); *)
  (* Don't need to write 0 at the start anymore *)
  !! Instr.delete ~nb_extra:2 [occFirst; tSpanAround [cArrayWrite "d_partial_sums"]];
  !! Resources.ensure_computed ();
)

let _ = Run.script_cpp_stage stage_ok (fun () ->
  (* Tile malloc/free needs to be moved closer to kernel than gmem operations *)
  !! Instr.move ~dest:[tBefore; cVarDef "tile"] [cVarDef "d_partial_sums"];
  !! Instr.move ~dest:[tAfter; occFirst; cFor "bi"] [cDelete ~arg:[cVar "tile"] ()];

  let kernel_body_mark = "kernel_body" in
  !! Marks.add kernel_body_mark [occFirst; cFor "bi"];
  let setup_mark = "setup" in
  !! Marks.add setup_mark [tBefore; occFirst; cFor "bi"];
  let teardown_mark = "teardown" in
  !! Marks.add teardown_mark [tAfter; occFirst; cFor "bi"];
  let launch_mark = "launch" in
  !! Marks.add launch_mark [tBefore; cVarDef "tile"];
  let kill_mark = "kill" in
  !! Marks.add kill_mark [tAfter; cDelete ~arg:[cVar "tile"] ()];

  let bpg_t = (trm_exact_div_int (trm_find_var "N" []) (trm_int (tpb*stride))) in
  let tpb_t = (trm_int tpb) in
  let smem_sz_t = trm_mul_int (trm_sizeof typ_f32) tpb_t in
  !! Gpu.create_kernel_launch [bpg_t] [tpb_t] [smem_sz_t]
    ~setup_end:[cMark setup_mark] ~teardown_begin:[cMark teardown_mark]
    [cMark launch_mark] [cMark kill_mark];
  !! Show.add_marks_for_target_unit_tests [nbAny; cMark "kernel_sequence"; cFor "" ];

  !! Gpu.convert_tail_thread_for [] [cFor "ti"];
  !! Gpu.convert_tail_thread_for [] [cFor "i"; cFor "t"];
  !! Gpu.convert_tail_thread_for [1] [cFor "ti_f"];

  !! Instr.move ~dest:[tAfter; occFirst; cFor "bi"] [cCall "kernel_teardown_begin"];
)

let _ = Run.script_cpp_stage stage_ok (fun () ->
  !! Marks.add "kernel_sequence" [cSeq ~instrs_pred:(Target.target_list_one_st [cCall "kernel_launch"]) ()];
  !! Gpu.convert_magic_thread_fors ~patch_steps:(fun () ->
    Gpu.insert_threadsctx_rewrite ~msize:true
      (trm_int tpb)
      (trm_shiftl ~typ:typ_int (trm_int 1) (trm_int log_tpb))
      [tBefore; cFor "i"; cFor "t"];
    Gpu.insert_threadsctx_rewrite ~msize:true
      (trm_shiftl ~typ:typ_int (trm_int 1) (trm_int log_tpb))
      (trm_int tpb)
      [tAfter; cFor "i"; cFor "t"];
  ) [nbAny; cMark "kernel_sequence"; cFor "" ];
  !! Gpu.convert_to_shared_mem ~chop_dims:1 [cVarDef "tile"];
  !! Gpu.convert_to_global_mem [nbAny; cVarDefs ["d_arr"; "d_partial_sums"]];

  (* let out_sum_p = Target.resolve_target_exactly_one [cVarDef "out_sum"] in
  let (_, out_sum_seq_p) = Path.index_in_seq out_sum_p in
  !! Variable_basic.init_detach (target_of_path out_sum_p);
  !! Matrix.intro_malloc0 (fst (find_var "out_sum" [])) (target_of_path out_sum_seq_p); *)
  !! Gpu.convert_to_register_mem ~chop_dims:0 [cVarDef "out_sum"];

  !! Gpu.magic_barrier_to_teardown_sync [occLast; cCall "magic_barrier"];
  !! Gpu.magic_barrier_to_blocksync [cMark "kernel_sequence"] [nbAny; cCall "magic_barrier"];

  (* TODO: remove this patch to fix the free variable detection
  The variable N declared in the body of `tree_reduce` is used as
  a `thread for` loop bound. The CUDA code generator tries to generate indexing
  expressions at the top of the kernel with that variable, but since it's at the top of the kernel
  and references N before it's declared, it's considered a free variable.
  But it's also not declared on the host level. Normally, having a variable as thread for loop
  bounds is illegal, but this is just a pure constant, so it can be inlined as a quick fix to the problem. *)
  !! Variable.inline [cVarDef ~regexp:true "N.+"];

  !! Instr.move ~dest:[tFirst; cMark "kernel_sequence"] [cCall "kernel_launch"];
  !! Resources.ensure_computed ();
  let fully_typed = Trace.ast () in
  Flags.typechecking_mode := Flags.SemanticsPreserving;
  !! Resources.delete_annots [cFunBody "reduce"];
  !! Loop.delete_all_void [cFunBody "reduce"];
  !! Trace.generate_cuda ~check_expected:true ();
  !! Trace.set_ast fully_typed;
)
