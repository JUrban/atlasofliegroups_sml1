(*
  CakeML program for the lazy FPP unitary-dual check (fpp2).

  1. The pure functions of fppSpec and fppLazy are translated to CakeML by
     the proof-producing translator; the certificate theorems are saved below.
  2. Unverified glue is added: text formatting of the queries sent to atlas,
     parsing of the table file, the tables kept in vectors, the FFI call,
     and main.
  3. The complete program is exported as the constant fpp2_prog, which is
     compiled inside the logic in compile2/fpp2CompileScript.sml.
*)
Theory fppLazyProg
Ancestors
  fppSpec fppLazy basisProg mlstring mlint mlmap
Libs
  preamble ml_translatorLib ml_progLib basisFunctionsLib

val _ = translation_extends "basisProg";

(* ------------------------------------------------------------------------ *)
(* 1. Verified core                                                          *)
(* ------------------------------------------------------------------------ *)

(* HOL's FOLDL is not part of the basis translation *)
val FOLDL_v_thm = translate FOLDL;

val vdot_v_thm = translate vdot_def;
val vadd_v_thm = translate vadd_def;
val vsum_v_thm = translate vsum_def;
val vget_v_thm = translate vget_def;
val bary_v_thm = translate bary_def;
val th1_v_thm = translate th1_def;
val matched_v_thm = translate matched_def;

(* the slow reference program and the closedness audit *)
val slice_tests_v_thm = translate slice_tests_def;
val slow_tests_v_thm = translate slow_tests_def;
val slow_v_thm = translate slow_def;

(* MEM is an abbreviation in HOL; give the translator its executable form *)
Theorem subface_code[local]:
  subface g f ⇔ EVERY (λi. MEMBER i f) g
Proof
  rw[subface_def, ml_translatorTheory.MEMBER_INTRO]
QED

val subface_v_thm = translate subface_code;
val slice_closed_v_thm = translate slice_closed_def;
val audit_v_thm = translate audit_def;

(* all faces, from the adjacency of vertices *)
val cliques2_v_thm = translate cliques2_def;
val faces_of_v_thm = translate faces_of_code;

(* the lazy program *)
val baryf_v_thm = translate baryf_def;
val face_chk_v_thm = translate face_chk_def;
val compat_v_thm = translate compat_def;
val dels_v_thm = translate dels_def;
val has_bad_v_thm = translate has_bad_def;
val consider_v_thm = translate consider_def;
val round_v_thm = translate round_def;
val lazy_slice_v_thm = translate lazy_slice_def;
val lazy_x_v_thm = translate lazy_x_def;
val lazy_memo_v_thm = translate lazy_memo_def;
val fast2_v_thm = translate fast2_def;

(* the audit of the blocks *)
Theorem cover_chk_code[local]:
  cover_chk bl f ⇔
    let vs = FLAT (FILTER (λb. b ≠ [] ∧ subface b f) bl) in
      ALL_DISTINCT vs ∧ EVERY (λi. MEMBER i vs) f
Proof
  rw[cover_chk_def, ml_translatorTheory.MEMBER_INTRO]
QED

val cover_chk_v_thm = translate cover_chk_code;
val cover_audit_v_thm = translate cover_audit_def;

(* adjacency of vertices and the blocks of a slice *)
val cell_v_thm = translate cell_def;
val cellv_v_thm = translate cellv_def;
val sepc_v_thm = translate sepc_def;
val nosep_v_thm = translate nosep_def;
val iota_v_thm = translate iota_def;
val vsub_v_thm = translate vsub_def;
val blk_orbit_v_thm = translate blk_orbit_def;
val grp_add_v_thm = translate grp_add_def;
val blk_fixed_v_thm = translate blk_fixed_def;

Theorem slow_certificate = slow_v_thm;
Theorem audit_certificate = audit_v_thm;
Theorem faces_of_certificate = faces_of_v_thm;
Theorem fast2_certificate = fast2_v_thm;
Theorem cover_audit_certificate = cover_audit_v_thm;
Theorem blk_orbit_certificate = blk_orbit_v_thm;
Theorem blk_fixed_certificate = blk_fixed_v_thm;

(* ------------------------------------------------------------------------ *)
(* 2. Unverified glue: query text and keys                                   *)
(* ------------------------------------------------------------------------ *)

(* atlas writes negative numbers with a minus sign *)
Definition int_str_def:
  int_str (i:int) =
    if i < 0 then concat [strlit "-"; mlint$toString (0 - i)]
    else mlint$toString i
End

Definition vec_str_def:
  vec_str (v:int list) (d:int) =
    concat [strlit "["; concatWith (strlit ",") (MAP int_str v);
            strlit "]/"; int_str d]
End

(* first_param(finalize(parameter(x, l/d, s/(k*d)))) *)
Definition nrm_query_def:
  nrm_query (d:int) (x:num) (l:int list) (s:int list, k:num) =
    concat [strlit "prints(\"@\",fpp_nrm("; mlint$toString (&x); strlit ",";
            vec_str l d; strlit ","; vec_str s (&k * d); strlit "))"]
End

Definition uni_query_def:
  uni_query (p:mlstring) =
    concat [strlit "prints(\"@\",fpp_uni("; p; strlit "))"]
End

(* keys of faces and of vectors in the search tables *)
Definition fkey_def:
  fkey (f:num list) = concatWith (strlit " ") (MAP (λi. mlint$toString (&i)) f)
End

Definition vkey_def:
  vkey (v:int list) = concatWith (strlit ",") (MAP int_str v)
End

(* the index of each vertex *)
Definition mk_vidx_def:
  mk_vidx vof (n:num) =
    FOLDL (λm i. mlmap$insert m (vkey (vof i)) i)
          (mlmap$empty mlstring$compare) (iota 0 n)
End

val int_str_v_thm = translate int_str_def;
val vec_str_v_thm = translate vec_str_def;
val nrm_query_v_thm = translate nrm_query_def;
val uni_query_v_thm = translate uni_query_def;
val fkey_v_thm = translate fkey_def;
val vkey_v_thm = translate vkey_def;
val mk_vidx_v_thm = translate mk_vidx_def;

(* ------------------------------------------------------------------------ *)
(* 2. Unverified glue: reading the tables                                    *)
(* ------------------------------------------------------------------------ *)

Definition to_int_def:
  to_int s = case mlint$fromString s of NONE => (0:int) | SOME i => i
End

Definition to_num_def:
  to_num (i:int) = if i < 0 then (0:num) else Num i
End

Definition take_row_def:
  take_row (n:num) (xs:int list) =
    if n = 0 then ([], xs) else
      case xs of
        [] => ([], [])
      | (y::ys) => let (r, rest) = take_row (n - 1) ys in (y::r, rest)
End

Definition rows_def:
  rows (m:num) (n:num) (xs:int list) =
    if m = 0 then [] else
      let (r, rest) = take_row n xs in r :: rows (m - 1) n rest
End

(* State: (denominator, rank, coroots, vertices, kgb entries), the lists
   reversed.  Lines: D denominator, R rank, A coroot, V vertex,
   X kgb-number theta (row by row), L lambda (of the last X). *)
Definition add_line_def:
  add_line (d:int, r:num, cs:int list list, vs:int list list,
            ks:(num # int list list # int list list) list) line =
    case tokens (λc. c = #" " ∨ c = #"\n") line of
      [] => (d,r,cs,vs,ks)
    | (tag::rest) =>
        let ns = MAP to_int rest in
          if tag = strlit "L" then
            (case ks of
               [] => (d,r,cs,vs,ks)
             | ((x,th,ls)::ks1) => (d,r,cs,vs,(x,th,ns::ls)::ks1))
          else if tag = strlit "X" then
            (case ns of
               [] => (d,r,cs,vs,ks)
             | (x::th) => (d,r,cs,vs,(to_num x, rows r r th, [])::ks))
          else if tag = strlit "V" then (d,r,cs,ns::vs,ks)
          else if tag = strlit "A" then (d,r,ns::cs,vs,ks)
          else if tag = strlit "D" then
            (case ns of [] => (d,r,cs,vs,ks) | (n::_) => (n,r,cs,vs,ks))
          else if tag = strlit "R" then
            (case ns of [] => (d,r,cs,vs,ks) | (n::_) => (d,to_num n,cs,vs,ks))
          else (d,r,cs,vs,ks)
End

Definition add_lines_def:
  add_lines st lines = FOLDL add_line st lines
End

Definition finish_tables_def:
  finish_tables (d:int, r:num, cs:int list list, vs:int list list,
                 ks:(num # int list list # int list list) list) =
    (d, REVERSE cs, REVERSE vs,
     REVERSE (MAP (λ(x,th,ls). (x,th,REVERSE ls)) ks))
End

val to_int_v_thm = translate to_int_def;
val to_num_v_thm = translate to_num_def;
val take_row_v_thm = translate take_row_def;
val rows_v_thm = translate rows_def;
val add_line_v_thm = translate add_line_def;
val add_lines_v_thm = translate add_lines_def;
val finish_tables_v_thm = translate finish_tables_def;

(* ------------------------------------------------------------------------ *)
(* 2. Unverified glue: the atlas FFI call and main                           *)
(* ------------------------------------------------------------------------ *)

(* The foreign function "atlas" sends one line to the atlas process and
   returns its reply: bytes 0-1 of the buffer hold the length, the reply
   follows.  The foreign function stops the whole program if atlas does not
   answer, so that a failure can never be taken for an answer. *)
Quote add_cakeml:
  fun atlas_call q =
    let
      val buf = Word8Array.array 16384 (Word8.fromInt 0)
      val u = #(atlas) q buf
      val n = Word8.toInt (Word8Array.sub buf 0) * 256 +
              Word8.toInt (Word8Array.sub buf 1)
    in
      Word8Array.substring buf 2 n
    end
End

(* Only the two answers "true" and "false" are accepted from fpp_uni. *)
Quote add_cakeml:
  fun atlas_uni p =
    if p = "ZERO" then False else
      let val r = atlas_call (uni_query p) in
        if r = "true" then True
        else if r = "false" then False
        else (TextIO.output TextIO.stdErr "unexpected answer from fpp_uni\n";
              Runtime.exit 3; False)
      end
End

Quote add_cakeml:
  fun print_lines ps =
    case ps of
      [] => ()
    | (p::rest) => (TextIO.print p; TextIO.print "\n"; print_lines rest)
End

Quote add_cakeml:
  fun print_result res =
    (print_lines res;
     TextIO.print "count ";
     TextIO.print (Int.toString (List.length res));
     TextIO.print "\n")
End

Quote add_cakeml:
  fun print_check name ok =
    (TextIO.print name;
     TextIO.print (if ok then " passed\n" else " FAILED\n"))
End

(* Reads the files one after the other. *)
Quote add_cakeml:
  fun read_tables st fnames =
    case fnames of
      [] => Some st
    | (fname::rest) =>
        (case TextIO.inputLinesFile #"\n" fname of
           None => None
         | Some lines => read_tables (add_lines st lines) rest)
End

Quote add_cakeml:
  fun fpp_run mode st =
    case finish_tables st of
      (d, (coroots, (verts, kgb))) =>
        let
          val vv = Vector.fromList verts
          val n = Vector.length vv
          fun vof i = Vector.sub vv i
          val cv = Vector.fromList (List.map (cellv d coroots) verts)
          fun adj i j = nosep (Vector.sub cv i) (Vector.sub cv j)
          fun nrm x l b = atlas_call (nrm_query d x l b)
          fun blk_o u = blk_orbit adj vof vkey (mk_vidx vof n) n
          fun blk_f u = blk_fixed vof vkey n
        in
          if mode = "lazy" then
            print_result (fast2 nrm atlas_uni adj vof fkey (blk_o ()) n kgb)
          else if mode = "lazyf" then
            print_result (fast2 nrm atlas_uni adj vof fkey (blk_f ()) n kgb)
          else if mode = "slow" then
            print_result (slow nrm atlas_uni kgb verts (faces_of adj n))
          else if mode = "audit" then
            print_check "closedness audit"
              (audit nrm atlas_uni kgb verts (faces_of adj n))
          else if mode = "cover" then
            print_check "block audit"
              (cover_audit (blk_o ()) kgb verts (faces_of adj n))
          else if mode = "coverf" then
            print_check "block audit (fixed vertices only)"
              (cover_audit (blk_f ()) kgb verts (faces_of adj n))
          else if mode = "faces" then
            print_result (List.map fkey (faces_of adj n))
          else TextIO.output TextIO.stdErr "unknown mode\n"
        end
End

Quote add_cakeml:
  fun fpp_main u =
    case CommandLine.arguments () of
      (mode::fnames) =>
        (case read_tables (1, (0, ([], ([], [])))) fnames of
           None => (TextIO.output TextIO.stdErr "cannot read the table files\n";
                    Runtime.exit 2)
         | Some st => fpp_run mode st)
    | _ => TextIO.output TextIO.stdErr
             "usage: fpp2 (lazy|lazyf|slow|audit|cover|coverf|faces) TABLES...\n"
End

(* ------------------------------------------------------------------------ *)
(* 3. The complete program                                                   *)
(* ------------------------------------------------------------------------ *)

val prog_tm =
  let
    val st = get_ml_prog_state ()
    val decls = ml_progLib.get_prog st
    val call = “Dlet unknown_loc (Pcon NONE [])
                  (App Opapp [Var (Short (strlit "fpp_main")); Con NONE []])”
  in
    listSyntax.mk_snoc (call, decls) |> EVAL |> concl |> rhs
  end;

Definition fpp2_prog_def:
  fpp2_prog = ^prog_tm
End

(* The certificates of the verified core, for the record. *)
val _ = print "\n=== fast2_certificate ===\n";
val _ = print_thm fast2_v_thm;
val _ = print "\n=== slow_certificate ===\n";
val _ = print_thm slow_v_thm;
val _ = print "\n=== audit_certificate ===\n";
val _ = print_thm audit_v_thm;
val _ = print "\n=== cover_audit_certificate ===\n";
val _ = print_thm cover_audit_v_thm;
val _ = print "\n";
