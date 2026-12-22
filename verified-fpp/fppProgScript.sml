(*
  CakeML program for the FPP unitary-dual check.

  1. The pure functions of fppSpec (slow and fast) are translated to CakeML
     by the proof-producing translator; the certificate theorems are
     slow_v_thm and fast_v_thm below.
  2. A small amount of unverified glue is added: text formatting of the
     queries sent to atlas, parsing of the table file, the FFI call, and
     main.
  3. The complete program is exported as the constant fpp_prog, which is
     compiled inside the logic in compile/fppCompileScript.sml.
*)
Theory fppProg
Ancestors
  fppSpec basisProg mlstring mlint mlmap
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
val fast_slice_v_thm = translate fast_slice_def;
val eq_scaled_v_thm = translate eq_scaled_def;
val pre_x_v_thm = translate pre_x_def;
val cands_v_thm = translate cands_def;
val fast_memo_v_thm = translate fast_memo_def;
val fast_v_thm = translate fast_def;

val slice_closed_v_thm = translate slice_closed_def;
val audit_v_thm = translate audit_def;

Theorem slow_certificate = slow_v_thm;
Theorem fast_certificate = fast_v_thm;
Theorem audit_certificate = audit_v_thm;

(* ------------------------------------------------------------------------ *)
(* 2. Unverified glue: query text                                            *)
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

val int_str_v_thm = translate int_str_def;
val vec_str_v_thm = translate vec_str_def;
val nrm_query_v_thm = translate nrm_query_def;
val uni_query_v_thm = translate uni_query_def;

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

(* State: (denominator, rank, vertices, faces, kgb entries), all reversed. *)
Definition add_line_def:
  add_line (d:int, r:num, vs:int list list, fs:num list list,
            ks:(num # int list list # int list list) list) line =
    case tokens (λc. c = #" " ∨ c = #"\n") line of
      [] => (d,r,vs,fs,ks)
    | (tag::rest) =>
        let ns = MAP to_int rest in
          if tag = strlit "D" then
            (case ns of [] => (d,r,vs,fs,ks) | (n::_) => (n,r,vs,fs,ks))
          else if tag = strlit "R" then
            (case ns of [] => (d,r,vs,fs,ks) | (n::_) => (d,to_num n,vs,fs,ks))
          else if tag = strlit "V" then (d,r,ns::vs,fs,ks)
          else if tag = strlit "F" then (d,r,vs,MAP to_num ns::fs,ks)
          else if tag = strlit "X" then
            (case ns of
               [] => (d,r,vs,fs,ks)
             | (x::th) => (d,r,vs,fs,(to_num x, rows r r th, [])::ks))
          else if tag = strlit "L" then
            (case ks of
               [] => (d,r,vs,fs,ks)
             | ((x,th,ls)::ks1) => (d,r,vs,fs,(x,th,ns::ls)::ks1))
          else (d,r,vs,fs,ks)
End

Definition parse_tables_def:
  parse_tables lines =
    case FOLDL add_line (1,0,[],[],[]) lines of
      (d,r,vs,fs,ks) =>
        (d, REVERSE (MAP (λ(x,th,ls). (x,th,REVERSE ls)) ks),
         REVERSE vs, REVERSE fs)
End

val to_int_v_thm = translate to_int_def;
val to_num_v_thm = translate to_num_def;
val take_row_v_thm = translate take_row_def;
val rows_v_thm = translate rows_def;
val add_line_v_thm = translate add_line_def;
val parse_tables_v_thm = translate parse_tables_def;

(* ------------------------------------------------------------------------ *)
(* 2. Unverified glue: the atlas FFI call and main                           *)
(* ------------------------------------------------------------------------ *)

(* The foreign function "atlas" sends one line to the atlas process and
   returns its reply: bytes 0-1 of the buffer hold the length, the reply
   follows.  Length 65535 signals failure. *)
Quote add_cakeml:
  fun atlas_call q =
    let
      val buf = Word8Array.array 16384 (Word8.fromInt 0)
      val u = #(atlas) q buf
      val n = Word8.toInt (Word8Array.sub buf 0) * 256 +
              Word8.toInt (Word8Array.sub buf 1)
    in
      if n = 65535 then
        (TextIO.output TextIO.stdErr "atlas call failed\n"; "ERROR")
      else Word8Array.substring buf 2 n
    end
End

Quote add_cakeml:
  fun print_lines ps =
    case ps of
      [] => ()
    | (p::rest) => (TextIO.print p; TextIO.print "\n"; print_lines rest)
End

Quote add_cakeml:
  fun fpp_run mode lines =
    case parse_tables lines of
      (d, (kgb, (verts, faces))) =>
        let
          fun nrm x l b = atlas_call (nrm_query d x l b)
          fun uni p =
            if p = "ZERO" then False else atlas_call (uni_query p) = "true"
        in
          if mode = "audit" then
            (if audit nrm uni kgb verts faces
             then TextIO.print "audit passed\n"
             else TextIO.print "audit FAILED\n")
          else
            let
              val res =
                if mode = "slow" then slow nrm uni kgb verts faces
                else fast nrm uni kgb verts faces
            in
              (print_lines res;
               TextIO.print "count ";
               TextIO.print (Int.toString (List.length res));
               TextIO.print "\n")
            end
        end
End

Quote add_cakeml:
  fun fpp_main u =
    case CommandLine.arguments () of
      [mode, fname] =>
        (case TextIO.inputLinesFile #"\n" fname of
           None => TextIO.output TextIO.stdErr "cannot read the table file\n"
         | Some lines => fpp_run mode lines)
    | _ => TextIO.output TextIO.stdErr "usage: fpp (fast|slow|audit) TABLES\n"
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

Definition fpp_prog_def:
  fpp_prog = ^prog_tm
End

(* The certificates of the verified core, for the record. *)
val _ = print "\n=== slow_certificate ===\n";
val _ = print_thm slow_v_thm;
val _ = print "\n=== fast_certificate ===\n";
val _ = print_thm fast_v_thm;
val _ = print "\n=== audit_certificate ===\n";
val _ = print_thm audit_v_thm;
val _ = print "\n";
