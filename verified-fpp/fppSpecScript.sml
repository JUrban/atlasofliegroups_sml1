(*
  FPP unitary dual: reference specification, slow (V1-style) reference
  program, fast (closedness-pruned, memoised) program, and the proof that
  the two programs compute the same list.

  Everything here is pure HOL.  The two atlas operations are parameters:

    nrm x l b   the canonical text of  first_param(finalize(parameter(x,l,b)))
    uni p       is_unitary of the parameter with canonical text p

  and the group data are tables:

    kgb    one entry (x, theta_x, lambdas_x) per KGB element
    verts  the vertices of the fundamental parallelepiped
    faces  the faces, each a list of vertex indices

  All vectors are integer vectors: vertices and lambdas are scaled by one
  common denominator, which only the (unverified) oracle wrapper needs.
*)
Theory fppSpec
Ancestors
  arithmetic list rich_list pred_set sorting integer finite_map toto
  mlstring mlmap
Libs
  preamble

(* ------------------------------------------------------------------------ *)
(* Integer vectors                                                           *)
(* ------------------------------------------------------------------------ *)

Definition vdot_def:
  vdot [] ys = (0:int) ∧
  vdot (x::xs) [] = 0 ∧
  vdot (x::xs) (y::ys) = x * y + vdot xs ys
End

Definition vadd_def:
  vadd [] ys = (ys:int list) ∧
  vadd (x::xs) [] = x::xs ∧
  vadd (x::xs) (y::ys) = (x + y) :: vadd xs ys
End

Definition vsum_def:
  vsum [] = ([]:int list) ∧
  vsum (v::vs) = vadd v (vsum vs)
End

Definition vget_def:
  vget [] (n:num) = ([]:int list) ∧
  vget (v::vs) n = if n = 0 then v else vget vs (n - 1)
End

(* Barycentre of a face, as (sum of its vertices, number of vertices). *)
Definition bary_def:
  bary verts (f:num list) = (vsum (MAP (vget verts) f), LENGTH f)
End

(* (1 + theta) v, for theta given as a list of rows. *)
Definition th1_def:
  th1 (th:int list list) v = vadd v (MAP (λr. vdot r v) th)
End

(* The triple (x, lambda, barycentre) has infinitesimal character equal to
   the barycentre:  (1 + theta_x) b = (1 + theta_x) lambda,  with b = s / k. *)
Definition matched_def:
  matched th l (s,k:num) ⇔ th1 th s = MAP (λa. &k * a) (th1 th l)
End

(* ------------------------------------------------------------------------ *)
(* Specification                                                             *)
(* ------------------------------------------------------------------------ *)

Definition U_ref_def:
  U_ref nrm uni kgb verts faces =
    { (p:mlstring) |
      ∃x th ls l f.
        MEM (x:num,th,ls) kgb ∧ MEM l ls ∧ MEM f faces ∧
        matched th l (bary verts f) ∧
        p = nrm x l (bary verts f) ∧ uni p }
End

(* The one mathematical assumption used by the fast program: for fixed
   (x, lambda) the unitary set is closed, so a face of a unitary face is
   unitary. *)
Definition face_closed_def:
  face_closed nrm uni kgb verts faces ⇔
    ∀x th ls l f g.
      MEM (x:num,th,ls) kgb ∧ MEM l ls ∧ MEM f faces ∧ MEM g faces ∧
      matched th l (bary verts f) ∧ matched th l (bary verts g) ∧
      (∀i. MEM i g ⇒ MEM i f) ∧
      uni (nrm x l (bary verts f) : mlstring) ⇒
      uni (nrm x l (bary verts g))
End

(* ------------------------------------------------------------------------ *)
(* Slow reference program                                                    *)
(* ------------------------------------------------------------------------ *)

Definition slice_tests_def:
  slice_tests nrm uni (x:num) th l bs =
    FILTER uni (MAP (nrm x l) (FILTER (matched th l) bs)) : mlstring list
End

Definition slow_tests_def:
  slow_tests nrm uni kgb bs =
    FLAT (MAP (λ(x,th,ls).
                 FLAT (MAP (λl. slice_tests nrm uni x th l bs) ls)) kgb)
End

Definition slow_def:
  slow nrm uni kgb verts faces =
    MAP FST
      (mlmap$toAscList
         (FOLDL (λm p. mlmap$insert m p ()) (mlmap$empty mlstring$compare)
            (slow_tests nrm uni kgb (MAP (bary verts) faces))))
End

(* ------------------------------------------------------------------------ *)
(* Fast program                                                              *)
(* ------------------------------------------------------------------------ *)

Definition subface_def:
  subface (g:num list) f ⇔ EVERY (λi. MEM i f) g
End

(* One (x, lambda) slice.  bad: faces already found non-unitary in this
   slice.  memo: every parameter whose unitarity has been decided so far. *)
Definition fast_slice_def:
  fast_slice nrm uni (x:num) l [] bad memo = memo ∧
  fast_slice nrm uni x l ((f,b)::rest) bad memo =
    if EXISTS (λg. subface g f) bad then
      fast_slice nrm uni x l rest bad memo
    else
      let p = nrm x l b in
        case mlmap$lookup memo p of
          SOME u =>
            fast_slice nrm uni x l rest (if u then bad else f::bad) memo
        | NONE =>
            let u = uni p in
              fast_slice nrm uni x l rest (if u then bad else f::bad)
                (mlmap$insert memo p u)
End

(* Selecting the candidate faces of a slice, without recomputing
   (1 + theta) s for every lambda and without building vectors:
   pre_x attaches (1 + theta_x) s to every face once per KGB element, and
   cands c keeps the faces whose attached vector is k * c. *)
Definition eq_scaled_def:
  eq_scaled (k:int) [] [] = T ∧
  eq_scaled k [] (c::cs) = F ∧
  eq_scaled k (t::ts) [] = F ∧
  eq_scaled k (t::ts) (c::cs) = (t = k * c ∧ eq_scaled k ts cs)
End

Definition pre_x_def:
  pre_x th [] = [] ∧
  pre_x th ((f:num list,s,k:num)::fbs) = (f,s,k,th1 th s) :: pre_x th fbs
End

Definition cands_def:
  cands (c:int list) [] = [] ∧
  cands c ((f:num list,s:int list,k:num,t)::rest) =
    if eq_scaled (&k) t c then (f,s,k) :: cands c rest else cands c rest
End

Definition fast_memo_def:
  fast_memo nrm uni kgb fbs =
    FOLDL (λmemo (x,th,ls).
             let tfbs = pre_x th fbs in
               FOLDL (λmemo l.
                        fast_slice nrm uni x l (cands (th1 th l) tfbs) [] memo)
                     memo ls)
          (mlmap$empty mlstring$compare) kgb
End

Definition fast_def:
  fast nrm uni kgb verts faces =
    MAP FST
      (FILTER SND
         (mlmap$toAscList
            (fast_memo nrm uni kgb (MAP (λf. (f, bary verts f)) faces))))
End

(* ------------------------------------------------------------------------ *)
(* The order on parameter keys                                               *)
(* ------------------------------------------------------------------------ *)

Definition key_lt_def:
  key_lt (x:mlstring) y ⇔ mlstring$compare x y = Less
End

Theorem key_lt_eq[local]:
  key_lt = (λx y. mlstring$compare x y = Less)
Proof
  rw[FUN_EQ_THM, key_lt_def]
QED

Theorem key_lt_trans:
  transitive key_lt
Proof
  rw[transitive_def, key_lt_def]
  \\ metis_tac[mlstringTheory.TotOrd_compare, TotOrd]
QED

Theorem key_lt_irrefl:
  irreflexive key_lt
Proof
  rw[irreflexive_def, key_lt_def]
  \\ `mlstring$compare x x = Equal` by metis_tac[mlstringTheory.TotOrd_compare, TotOrd]
  \\ fs[]
QED

Theorem key_lt_antisym:
  antisymmetric key_lt
Proof
  rw[antisymmetric_def, key_lt_def]
  \\ `mlstring$compare x y = Greater` by metis_tac[mlstringTheory.TotOrd_compare, TotOrd]
  \\ fs[]
QED

Theorem sorted_key_lt_eq:
  ∀l1 l2. SORTED key_lt l1 ∧ SORTED key_lt l2 ∧ set l1 = set l2 ⇒ l1 = l2
Proof
  rpt strip_tac
  \\ `ALL_DISTINCT l1 ∧ ALL_DISTINCT l2`
       by metis_tac[SORTED_ALL_DISTINCT, key_lt_irrefl, key_lt_trans]
  \\ metis_tac[SORTED_ALL_DISTINCT_LIST_TO_SET_EQ, key_lt_trans,
               key_lt_antisym]
QED

(* ------------------------------------------------------------------------ *)
(* Facts about the map library                                               *)
(* ------------------------------------------------------------------------ *)

Theorem keys_sorted:
  map_ok m ∧ cmp_of m = mlstring$compare ⇒
  SORTED key_lt (MAP FST (toAscList m))
Proof
  strip_tac
  \\ drule mlmapTheory.MAP_FST_toAscList
  \\ simp[key_lt_eq]
QED

Theorem MEM_toAscList_lookup:
  map_ok m ⇒ (MEM (k,v) (toAscList m) ⇔ mlmap$lookup m k = SOME v)
Proof
  strip_tac
  \\ simp[mlmapTheory.lookup_thm]
  \\ eq_tac
  >- metis_tac[mlmapTheory.MEM_toAscList]
  \\ strip_tac
  \\ drule mlmapTheory.MAP_FST_toAscList \\ strip_tac
  \\ `k ∈ FDOM (to_fmap m)` by fs[FLOOKUP_DEF]
  \\ `MEM k (MAP FST (toAscList m))` by metis_tac[]
  \\ pop_assum mp_tac
  \\ simp[MEM_MAP, EXISTS_PROD]
  \\ strip_tac
  \\ imp_res_tac mlmapTheory.MEM_toAscList
  \\ gvs[]
QED

Theorem FOLDL_insert_unit:
  ∀ps m.
    map_ok m ⇒
    map_ok (FOLDL (λm p. mlmap$insert m p ()) m ps) ∧
    cmp_of (FOLDL (λm p. mlmap$insert m p ()) m ps) = cmp_of m ∧
    FDOM (to_fmap (FOLDL (λm p. mlmap$insert m p ()) m ps)) =
      FDOM (to_fmap m) ∪ set ps
Proof
  Induct
  >- rw[]
  \\ rpt gen_tac \\ strip_tac
  \\ simp[]
  \\ first_x_assum (qspec_then `mlmap$insert m h ()` mp_tac)
  \\ impl_tac >- simp[mlmapTheory.insert_thm]
  \\ strip_tac
  \\ simp[mlmapTheory.insert_thm]
  \\ rw[EXTENSION] \\ metis_tac[]
QED

(* ------------------------------------------------------------------------ *)
(* The slow program computes the specification                               *)
(* ------------------------------------------------------------------------ *)

Theorem MEM_slice_tests:
  MEM p (slice_tests nrm uni x th l bs) ⇔
  uni p ∧ ∃b. MEM b bs ∧ matched th l b ∧ p = nrm x l b
Proof
  rw[slice_tests_def, MEM_FILTER, MEM_MAP]
  \\ metis_tac[]
QED

Theorem set_slow_tests:
  set (slow_tests nrm uni kgb (MAP (bary verts) faces)) =
  U_ref nrm uni kgb verts faces
Proof
  rw[EXTENSION, slow_tests_def, U_ref_def, MEM_FLAT, MEM_MAP, PULL_EXISTS,
     EXISTS_PROD, MEM_slice_tests]
  \\ eq_tac \\ strip_tac \\ gvs[]
  >- metis_tac[]
  \\ Cases_on `bary verts f` \\ metis_tac[]
QED

Theorem slow_correct:
  set (slow nrm uni kgb verts faces) = U_ref nrm uni kgb verts faces ∧
  SORTED key_lt (slow nrm uni kgb verts faces)
Proof
  qabbrev_tac `ps = slow_tests nrm uni kgb (MAP (bary verts) faces)`
  \\ `map_ok (mlmap$empty mlstring$compare : (mlstring,unit) map)`
       by simp[mlmapTheory.empty_thm, mlstringTheory.TotOrd_compare]
  \\ drule FOLDL_insert_unit
  \\ disch_then (qspec_then `ps` strip_assume_tac)
  \\ simp[slow_def]
  \\ conj_tac
  >- (drule mlmapTheory.MAP_FST_toAscList \\ strip_tac
      \\ pop_assum (assume_tac o GSYM)
      \\ gvs[mlmapTheory.empty_thm, Abbr `ps`, set_slow_tests])
  \\ irule keys_sorted \\ gvs[]
QED

(* ------------------------------------------------------------------------ *)
(* The fast program computes the specification                               *)
(* ------------------------------------------------------------------------ *)

Definition memo_ok_def:
  memo_ok uni U memo ⇔
    map_ok memo ∧ cmp_of memo = mlstring$compare ∧
    (∀p u. mlmap$lookup memo p = SOME u ⇒ (u ⇔ uni p)) ∧
    (∀p. mlmap$lookup memo p = SOME T ⇒ p ∈ U)
End

Definition memo_le_def:
  memo_le m1 m2 ⇔
    ∀p (u:bool). mlmap$lookup m1 (p:mlstring) = SOME u ⇒
                 mlmap$lookup m2 p = SOME u
End

Theorem memo_le_refl[simp]:
  memo_le m m
Proof
  rw[memo_le_def]
QED

Theorem memo_le_trans:
  memo_le m1 m2 ∧ memo_le m2 m3 ⇒ memo_le m1 m3
Proof
  rw[memo_le_def]
QED

Theorem memo_insert:
  memo_ok uni U memo ∧ mlmap$lookup memo p = NONE ∧ (uni p ⇒ p ∈ U) ⇒
  memo_ok uni U (mlmap$insert memo p (uni p)) ∧
  memo_le memo (mlmap$insert memo p (uni p)) ∧
  mlmap$lookup (mlmap$insert memo p (uni p)) p = SOME (uni p)
Proof
  simp[memo_ok_def, memo_le_def]
  \\ strip_tac
  \\ simp[mlmapTheory.insert_thm, mlmapTheory.lookup_insert]
  \\ rw[] \\ gvs[]
QED

(* One slice.  sl f says that f is a candidate face of this slice. *)
Theorem fast_slice_thm:
  (∀f g. sl f ∧ sl g ∧ (∀i. MEM i g ⇒ MEM i f) ∧
         uni (nrm x (l:int list) (bary verts f)) ⇒
         uni (nrm x l (bary verts g))) ∧
  (∀f. sl f ∧ uni (nrm x l (bary verts f)) ⇒
       nrm x l (bary verts f) ∈ U) ⇒
  ∀cs bad memo.
    EVERY (λ(f,b). sl f ∧ b = bary verts f) cs ∧
    EVERY (λg. sl g ∧ ¬uni (nrm x l (bary verts g))) bad ∧
    memo_ok uni U memo ⇒
    memo_ok uni U (fast_slice nrm uni x l cs bad memo) ∧
    memo_le memo (fast_slice nrm uni x l cs bad memo) ∧
    ∀f b. MEM (f,b) cs ∧ uni (nrm x l b) ⇒
          mlmap$lookup (fast_slice nrm uni x l cs bad memo) (nrm x l b) =
          SOME T
Proof
  strip_tac
  \\ Induct
  >- rw[fast_slice_def]
  \\ Cases
  \\ rename1 `(f,b)::cs`
  \\ rpt gen_tac \\ strip_tac
  \\ gvs[]
  \\ simp[fast_slice_def]
  \\ IF_CASES_TAC
  >- (
    (* f has a non-unitary face in this slice: it cannot be unitary *)
    `¬uni (nrm x l (bary verts f))` by (
      fs[EXISTS_MEM, EVERY_MEM, subface_def]
      \\ metis_tac[])
    \\ first_x_assum (qspecl_then [`bad`,`memo`] mp_tac)
    \\ impl_tac >- simp[]
    \\ strip_tac \\ simp[]
    \\ rw[] \\ gvs[] \\ metis_tac[])
  \\ qabbrev_tac `p = nrm x l (bary verts f)`
  \\ Cases_on `mlmap$lookup memo p` \\ simp[]
  >- (
    (* not in the memo: ask the oracle *)
    qabbrev_tac `memo2 = mlmap$insert memo p (uni p)`
    \\ `memo_ok uni U memo2 ∧ memo_le memo memo2 ∧
        mlmap$lookup memo2 p = SOME (uni p)` by (
      simp[Abbr `memo2`]
      \\ irule memo_insert \\ simp[Abbr `p`])
    \\ first_x_assum
         (qspecl_then [`if uni p then bad else f::bad`,`memo2`] mp_tac)
    \\ impl_tac >- (rw[] \\ fs[Abbr `p`])
    \\ strip_tac
    \\ rpt conj_tac
    >- simp[]
    >- metis_tac[memo_le_trans]
    \\ rw[] \\ gvs[] \\ metis_tac[memo_le_def])
  (* already in the memo *)
  \\ rename1 `mlmap$lookup memo p = SOME u`
  \\ `u ⇔ uni p` by metis_tac[memo_ok_def]
  \\ first_x_assum
       (qspecl_then [`if u then bad else f::bad`,`memo`] mp_tac)
  \\ impl_tac >- (rw[] \\ gvs[Abbr `p`])
  \\ strip_tac
  \\ rpt conj_tac
  >- simp[]
  >- simp[]
  \\ rw[] \\ gvs[] \\ metis_tac[memo_le_def]
QED

(* A fold that keeps the memo invariant, only ever extends the memo, and
   whose every step records the unitary parameters Q a of its element a. *)
Theorem FOLDL_memo:
  ∀Inv step (Q:'a -> mlstring -> bool) xs m.
    Inv m ∧
    (∀m a. Inv m ∧ MEM a xs ⇒
           Inv (step m a) ∧ memo_le m (step m a) ∧
           ∀p. Q a p ⇒ mlmap$lookup (step m a) p = SOME T) ⇒
    Inv (FOLDL step m xs) ∧ memo_le m (FOLDL step m xs) ∧
    ∀a p. MEM a xs ∧ Q a p ⇒ mlmap$lookup (FOLDL step m xs) p = SOME T
Proof
  ntac 3 gen_tac
  \\ Induct
  >- rw[]
  \\ rpt gen_tac \\ strip_tac
  \\ last_x_assum (qspec_then `step m h` mp_tac)
  \\ impl_tac >- (fs[] \\ metis_tac[])
  \\ strip_tac
  \\ `Inv (step m h) ∧ memo_le m (step m h) ∧
      ∀p. Q h p ⇒ mlmap$lookup (step m h) p = SOME T` by metis_tac[MEM]
  \\ simp[]
  \\ conj_tac >- metis_tac[memo_le_trans]
  \\ rw[] >- metis_tac[memo_le_def]
  \\ metis_tac[]
QED

Theorem eq_scaled_thm:
  ∀t c. eq_scaled k t c ⇔ t = MAP (λa. k * a) c
Proof
  Induct \\ Cases_on `c` \\ rw[eq_scaled_def]
QED

Theorem cands_thm:
  ∀fbs. cands (th1 th l) (pre_x th fbs) = FILTER (λ(f,b). matched th l b) fbs
Proof
  Induct
  >- rw[pre_x_def, cands_def]
  \\ PairCases
  \\ rw[pre_x_def, cands_def, matched_def, eq_scaled_thm]
QED

Theorem fast_memo_thm:
  face_closed nrm uni kgb verts faces ⇒
  memo_ok uni (U_ref nrm uni kgb verts faces)
    (fast_memo nrm uni kgb (MAP (λf. (f, bary verts f)) faces)) ∧
  ∀p. p ∈ U_ref nrm uni kgb verts faces ⇒
      mlmap$lookup
        (fast_memo nrm uni kgb (MAP (λf. (f, bary verts f)) faces)) p =
      SOME T
Proof
  strip_tac
  \\ qabbrev_tac `U = U_ref nrm uni kgb verts faces`
  \\ qabbrev_tac `fbs = MAP (λf. (f, bary verts f)) faces`
  \\ simp[fast_memo_def, cands_thm]
  \\ qspecl_then
       [`memo_ok uni U`,
        `λmemo (x,th,ls).
            FOLDL (λmemo l.
                     fast_slice nrm uni x l
                       (FILTER (λ(f,b). matched th l b) fbs) [] memo)
                  memo ls`,
        `λ(x,th,ls) p.
            ∃l f. MEM l ls ∧ MEM f faces ∧ matched th l (bary verts f) ∧
                  p = nrm x l (bary verts f) ∧ uni p`,
        `kgb`, `mlmap$empty mlstring$compare`] mp_tac FOLDL_memo
  \\ impl_tac
  >- (
    conj_tac
    >- simp[memo_ok_def, mlmapTheory.empty_thm,
            mlstringTheory.TotOrd_compare, mlmapTheory.lookup_thm]
    \\ rpt gen_tac
    \\ PairCases_on `a`
    \\ rename1 `MEM (x,th,ls) kgb`
    \\ strip_tac
    \\ simp[]
    (* the fold over the lambdas of one KGB element *)
    \\ qspecl_then
         [`memo_ok uni U`,
          `λmemo l.
              fast_slice nrm uni x l
                (FILTER (λ(f,b). matched th l b) fbs) [] memo`,
          `λl p. ∃f. MEM f faces ∧ matched th l (bary verts f) ∧
                     p = nrm x l (bary verts f) ∧ uni p`,
          `ls`, `m`] mp_tac FOLDL_memo
    \\ impl_tac
    >- (
      simp[]
      \\ rpt gen_tac \\ strip_tac
      \\ rename1 `MEM l ls`
      (* one slice *)
      \\ qspec_then `λf. MEM f faces ∧ matched th l (bary verts f)` mp_tac
           (Q.GEN `sl` fast_slice_thm)
      \\ impl_tac
      >- (
        simp[]
        \\ conj_tac
        >- (
          rpt strip_tac
          \\ qpat_x_assum `face_closed _ _ _ _ _`
               (mp_tac o SIMP_RULE (srw_ss()) [face_closed_def])
          \\ disch_then (qspecl_then [`x`,`th`,`ls`,`l`,`f`,`g`] mp_tac)
          \\ simp[])
        \\ simp[Abbr `U`, U_ref_def]
        \\ rpt strip_tac
        \\ qexistsl_tac [`x`,`th`,`ls`,`l`,`f`] \\ simp[])
      \\ disch_then
           (qspecl_then
              [`FILTER (λ(f,b). matched th l b) fbs`, `[]`, `m'`] mp_tac)
      \\ impl_tac
      >- simp[EVERY_MEM, MEM_FILTER, Abbr `fbs`, MEM_MAP, PULL_EXISTS]
      \\ strip_tac \\ simp[]
      \\ rw[]
      \\ first_x_assum irule
      \\ simp[MEM_FILTER, Abbr `fbs`, MEM_MAP]
      \\ qexists_tac `f` \\ simp[])
    \\ strip_tac \\ simp[]
    \\ rw[]
    \\ first_x_assum irule
    \\ qexists_tac `l` \\ simp[]
    \\ qexists_tac `f` \\ simp[])
  \\ strip_tac \\ simp[]
  \\ rw[Abbr `U`, U_ref_def]
  \\ first_x_assum irule
  \\ qexists_tac `(x,th,ls)` \\ simp[]
  \\ qexistsl_tac [`l`,`f`] \\ simp[]
QED

Theorem fast_correct:
  face_closed nrm uni kgb verts faces ⇒
  set (fast nrm uni kgb verts faces) = U_ref nrm uni kgb verts faces ∧
  SORTED key_lt (fast nrm uni kgb verts faces)
Proof
  strip_tac
  \\ drule fast_memo_thm
  \\ qabbrev_tac
       `memo = fast_memo nrm uni kgb (MAP (λf. (f, bary verts f)) faces)`
  \\ strip_tac
  \\ fs[memo_ok_def]
  \\ simp[fast_def]
  \\ conj_tac
  >- (
    rw[EXTENSION, MEM_MAP, MEM_FILTER, EXISTS_PROD, MEM_toAscList_lookup]
    \\ metis_tac[])
  \\ drule_all keys_sorted \\ strip_tac
  \\ fs[sorted_map]
  \\ irule SORTED_FILTER
  \\ simp[]
  \\ fs[transitive_def, inv_image_def]
  \\ metis_tac[key_lt_trans, transitive_def]
QED

(* ------------------------------------------------------------------------ *)
(* Main results                                                              *)
(* ------------------------------------------------------------------------ *)

Theorem fast_eq_slow:
  face_closed nrm uni kgb verts faces ⇒
  fast nrm uni kgb verts faces = slow nrm uni kgb verts faces
Proof
  strip_tac
  \\ irule sorted_key_lt_eq
  \\ metis_tac[fast_correct, slow_correct]
QED

Theorem slow_distinct:
  ALL_DISTINCT (slow nrm uni kgb verts faces) ∧
  LENGTH (slow nrm uni kgb verts faces) =
  CARD (U_ref nrm uni kgb verts faces)
Proof
  `ALL_DISTINCT (slow nrm uni kgb verts faces)`
     by metis_tac[SORTED_ALL_DISTINCT, key_lt_irrefl, key_lt_trans,
                  slow_correct]
  \\ metis_tac[ALL_DISTINCT_CARD_LIST_TO_SET, slow_correct]
QED

Theorem fast_distinct:
  face_closed nrm uni kgb verts faces ⇒
  ALL_DISTINCT (fast nrm uni kgb verts faces) ∧
  LENGTH (fast nrm uni kgb verts faces) =
  CARD (U_ref nrm uni kgb verts faces)
Proof
  metis_tac[fast_eq_slow, slow_distinct]
QED

(* ------------------------------------------------------------------------ *)
(* Auditing the assumption                                                   *)
(* ------------------------------------------------------------------------ *)

(* face_closed is a mathematical statement about atlas' answers.  For a
   group that is small enough it can simply be checked: audit tests every
   candidate face of every slice (as the slow program does) and then checks
   that no unitary face has a non-unitary face.  audit_thm says that this
   check decides face_closed, so a successful audit makes the equality of
   the fast and the slow program unconditional. *)

Definition slice_closed_def:
  slice_closed nrm uni (x:num) l cs =
    let us = MAP (λ(f,b). (f, uni (nrm x l b : mlstring))) cs in
      EVERY (λ(f,u). u ⇒ EVERY (λ(g,v). subface g f ⇒ v) us) us
End

Definition audit_def:
  audit nrm uni kgb verts faces =
    let fbs = MAP (λf. (f, bary verts f)) faces in
      EVERY (λ(x,th,ls).
               EVERY (λl. slice_closed nrm uni x l
                            (FILTER (λ(f,b). matched th l b) fbs)) ls) kgb
End

Theorem audit_thm:
  audit nrm uni kgb verts faces ⇔ face_closed nrm uni kgb verts faces
Proof
  simp[audit_def, slice_closed_def, face_closed_def, EVERY_MEM, MEM_MAP,
       MEM_FILTER, PULL_EXISTS, FORALL_PROD, subface_def]
  \\ metis_tac[]
QED

Theorem audit_fast_eq_slow:
  audit nrm uni kgb verts faces ⇒
  fast nrm uni kgb verts faces = slow nrm uni kgb verts faces
Proof
  metis_tac[audit_thm, fast_eq_slow]
QED
