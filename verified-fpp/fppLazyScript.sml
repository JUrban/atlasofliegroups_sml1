(*
  FPP unitary dual without a face table.

  fppSpec takes the faces of the fundamental parallelepiped as a table.  For
  E7 and E8 that table is far too large to write down, let alone to scan
  once per (x, lambda).  Here the faces are not an input.  They are defined
  from the vertices and an adjacency relation:

    a face is a non-empty set of vertices that are pairwise adjacent

  (two vertices are adjacent when no hyperplane of the affine coroot
  arrangement separates them; the relation is a parameter of this theory),
  and the fast program explores them lazily, slice by slice, growing faces
  one block of vertices at a time and never looking beyond the first
  non-unitary face in any direction.

    faces_of adj n       all faces, as decreasing lists of vertex indices
    fast2                the lazy program
    fast2_eq_slow        fast2 = slow on faces_of, assuming face_closed and
                         cover_ok
    cover_audit          a checker for cover_ok

  The reference program is the slow program of fppSpec, run on faces_of.
*)
Theory fppLazy
Ancestors
  arithmetic list rich_list pred_set sorting integer finite_map toto
  mlstring mlmap fppSpec
Libs
  preamble

(* ------------------------------------------------------------------------ *)
(* Faces as cliques                                                          *)
(* ------------------------------------------------------------------------ *)

(* All cliques on the vertices 0 .. n-1, the empty one included, each as a
   strictly decreasing list. *)
Definition cliques_def:
  cliques adj 0 = [[]:num list] ∧
  cliques adj (SUC k) =
    cliques adj k ++
    MAP (λf. k::f)
        (FILTER (λf. EVERY (λj. adj k j ∧ adj j k) f) (cliques adj k))
End

Definition faces_of_def:
  faces_of adj n = FILTER (λf. f ≠ []) (cliques adj n)
End

(* The same with the recursive call shared: the form that is run. *)
Definition cliques2_def:
  cliques2 adj (n:num) =
    if n = 0 then [[]:num list] else
      let k = n - 1 in
      let c = cliques2 adj k in
        c ++ MAP (λf. k::f) (FILTER (λf. EVERY (λj. adj k j ∧ adj j k) f) c)
End

Theorem cliques2_eq:
  ∀n. cliques2 adj n = cliques adj n
Proof
  Induct \\ once_rewrite_tac[cliques2_def] \\ simp[cliques_def]
QED

Theorem faces_of_code:
  faces_of adj n = FILTER (λf. f ≠ []) (cliques2 adj n)
Proof
  simp[faces_of_def, cliques2_eq]
QED

Definition cl_ok_def:
  cl_ok adj (n:num) (f:num list) ⇔
    ALL_DISTINCT f ∧ EVERY (λi. i < n) f ∧
    ∀i j. MEM i f ∧ MEM j f ∧ i ≠ j ⇒ adj i j
End

(* A face, in any order of its vertices. *)
Definition face_ok_def:
  face_ok adj n f ⇔ f ≠ [] ∧ cl_ok adj n f
End

Theorem sorted_gt_cons[local]:
  SORTED (λa b:num. b < a) (x::L) ⇔
  SORTED (λa b. b < a) L ∧ ∀y. MEM y L ⇒ y < x
Proof
  `transitive (λa b:num. b < a)` by simp[transitive_def]
  \\ drule SORTED_EQ \\ simp[]
QED

Theorem sorted_ge_cons[local]:
  SORTED (λa b:num. b ≤ a) (x::L) ⇔
  SORTED (λa b. b ≤ a) L ∧ ∀y. MEM y L ⇒ y ≤ x
Proof
  `transitive (λa b:num. b ≤ a)` by simp[transitive_def]
  \\ drule SORTED_EQ \\ simp[]
QED

Theorem MEM_cliques:
  ∀n f. MEM f (cliques adj n) ⇔ SORTED (λa b. b < a) f ∧ cl_ok adj n f
Proof
  Induct
  >- (Cases \\ simp[cliques_def, cl_ok_def])
  \\ gen_tac
  \\ simp[cliques_def, MEM_MAP, MEM_FILTER]
  \\ pop_assum kall_tac
  \\ eq_tac
  >- (
    strip_tac
    >- (fs[cl_ok_def, EVERY_MEM] \\ rw[] \\ res_tac \\ simp[])
    \\ gvs[sorted_gt_cons, cl_ok_def, EVERY_MEM]
    \\ rpt conj_tac
    >- (strip_tac \\ res_tac \\ fs[])
    >- (rw[] \\ res_tac \\ simp[])
    \\ rw[] \\ metis_tac[])
  \\ Cases_on `f`
  >- simp[cl_ok_def]
  \\ rename1 `h::t`
  \\ simp[sorted_gt_cons, cl_ok_def, EVERY_MEM]
  \\ strip_tac
  \\ Cases_on `h = n`
  >- (gvs[] \\ rw[] \\ res_tac \\ gvs[] \\ metis_tac[])
  \\ disj1_tac
  \\ conj_tac
  >- (rw[] \\ res_tac \\ fs[])
  \\ metis_tac[]
QED

Theorem MEM_faces_of:
  MEM f (faces_of adj n) ⇔ SORTED (λa b. b < a) f ∧ face_ok adj n f
Proof
  simp[faces_of_def, MEM_FILTER, MEM_cliques, face_ok_def] \\ metis_tac[]
QED

Theorem sorted_ge_distinct[local]:
  ∀l. SORTED (λa b:num. b ≤ a) l ∧ ALL_DISTINCT l ⇒ SORTED (λa b. b < a) l
Proof
  Induct
  >- simp[]
  \\ simp[sorted_gt_cons, sorted_ge_cons]
  \\ rw[] \\ res_tac
  \\ `y ≠ h` by metis_tac[]
  \\ simp[]
QED

(* Every face has a representative in faces_of. *)
Theorem face_canon:
  face_ok adj n vs ⇒ ∃f. MEM f (faces_of adj n) ∧ PERM vs f
Proof
  strip_tac
  \\ qabbrev_tac `f = QSORT (λa b:num. b ≤ a) vs`
  \\ qexists_tac `f`
  \\ `PERM vs f` by simp[Abbr `f`, QSORT_PERM]
  \\ `SORTED (λa b:num. b ≤ a) f` by (
        simp[Abbr `f`] \\ irule QSORT_SORTED
        \\ simp[transitive_def, total_def])
  \\ `∀i. MEM i f ⇔ MEM i vs` by metis_tac[PERM_MEM_EQ]
  \\ `ALL_DISTINCT f` by metis_tac[ALL_DISTINCT_PERM, face_ok_def, cl_ok_def]
  \\ `f ≠ []` by (strip_tac \\ gvs[face_ok_def])
  \\ simp[MEM_faces_of]
  \\ conj_tac >- (irule sorted_ge_distinct \\ simp[])
  \\ fs[face_ok_def, cl_ok_def, EVERY_MEM]
QED

(* ------------------------------------------------------------------------ *)
(* The barycentre does not depend on the order of the vertices               *)
(* ------------------------------------------------------------------------ *)

Theorem vadd_comm:
  ∀a b. vadd a b = vadd b a
Proof
  Induct \\ Cases_on `b` \\ simp[vadd_def]
  \\ metis_tac[INT_ADD_COMM]
QED

Theorem vadd_assoc:
  ∀a b c. vadd a (vadd b c) = vadd (vadd a b) c
Proof
  Induct \\ Cases_on `b` \\ Cases_on `c` \\ simp[vadd_def, INT_ADD_ASSOC]
QED

Theorem vsum_perm:
  ∀l1 l2. PERM l1 l2 ⇒ vsum l1 = vsum l2
Proof
  ho_match_mp_tac PERM_IND
  \\ rw[vsum_def]
  \\ metis_tac[vadd_assoc, vadd_comm]
QED

Theorem bary_perm:
  PERM f g ⇒ bary verts f = bary verts g
Proof
  rw[bary_def]
  >- (irule vsum_perm \\ irule PERM_MAP \\ simp[])
  \\ metis_tac[PERM_LENGTH]
QED

(* ------------------------------------------------------------------------ *)
(* The lazy program                                                          *)
(* ------------------------------------------------------------------------ *)

(* The barycentre through an accessor function, so that the program can use
   a constant-time vertex lookup. *)
Definition baryf_def:
  baryf (vof:num -> int list) (f:num list) = (vsum (MAP vof f), LENGTH f)
End

Theorem baryf_vget:
  baryf (vget verts) f = bary verts f
Proof
  simp[baryf_def, bary_def]
QED

Definition face_chk_def:
  face_chk adj (n:num) [] = T ∧
  face_chk adj n ((i:num)::b) =
    (i < n ∧ EVERY (λj. i ≠ j ∧ adj i j ∧ adj j i) b ∧ face_chk adj n b)
End

(* Every vertex of b is adjacent to every vertex of vt. *)
Definition compat_def:
  compat adj (b:num list) (vt:num list) ⇔
    EVERY (λi. EVERY (λj. i ≠ j ∧ adj i j ∧ adj j i) vt) b
End

(* All ways of deleting one element of a list. *)
Definition dels_def:
  dels [] = [] ∧
  dels ((t:num list)::ts) = ts :: MAP (λr. t::r) (dels ts)
End

(* A node is a list of blocks, newest first; its face is their
   concatenation.  bad maps the key of a face found (or inferred)
   non-unitary in this slice to that face.  has_bad looks up the faces
   obtained from the candidate b::nd by deleting one block of nd, and checks
   that what it finds really is a face of the candidate. *)
Definition has_bad_def:
  has_bad bad key (b:num list) nd (vs:num list) ⇔
    EXISTS (λnd'. case mlmap$lookup bad (key (b ++ FLAT nd') : mlstring) of
                    NONE => F
                  | SOME g => subface g vs) (dels nd)
End

(* Try to extend the node nd by the block b. *)
Definition consider_def:
  consider nrm uni adj vof key (n:num) (x:num) th l b nd (new, bad, memo) =
    let vt = FLAT nd in
      if ¬(b ≠ [] ∧ face_chk adj n b ∧ compat adj b vt) then (new, bad, memo)
      else
        let vs = b ++ vt in
        let bc = baryf vof vs in
          if ¬matched th l bc then ((b::nd)::new, bad, memo)
          else if has_bad bad key b nd vs then
            (new, mlmap$insert bad (key vs) vs, memo)
          else
            let p = nrm x l bc : mlstring in
              case mlmap$lookup memo p of
                SOME u =>
                  if u then ((b::nd)::new, bad, memo)
                  else (new, mlmap$insert bad (key vs) vs, memo)
              | NONE =>
                  let u = uni p in
                    if u then ((b::nd)::new, bad, mlmap$insert memo p u)
                    else (new, mlmap$insert bad (key vs) vs,
                          mlmap$insert memo p u)
End

(* One block: first alone, then, if that did not fail, on top of every node
   found so far, oldest first. *)
Definition round_def:
  round nrm uni adj vof key n x th l b (live, bad, memo) =
    case consider nrm uni adj vof key n x th l b [] ([], bad, memo) of
      (new1, bad1, memo1) =>
        if NULL new1 then (live, bad1, memo1)
        else
          case FOLDL (λst nd. consider nrm uni adj vof key n x th l b nd st)
                     (new1, bad1, memo1) (REVERSE live) of
            (new, bad2, memo2) => (new ++ live, bad2, memo2)
End

Definition lazy_slice_def:
  lazy_slice nrm uni adj vof key n x th l blocks memo =
    SND (SND (FOLDL (λst b. round nrm uni adj vof key n x th l b st)
                    ([], mlmap$empty mlstring$compare, memo) blocks))
End

(* blk x th l lists the blocks of the slice (x, l). *)
(* All slices of one KGB element. *)
Definition lazy_x_def:
  lazy_x nrm uni adj vof key blk n memo (x,th,ls) =
    let g = blk x th in
      FOLDL (λmemo l. lazy_slice nrm uni adj vof key n x th l (g l) memo)
            memo ls
End

Definition lazy_memo_def:
  lazy_memo nrm uni adj vof key blk n kgb =
    FOLDL (lazy_x nrm uni adj vof key blk n) (mlmap$empty mlstring$compare) kgb
End

Definition fast2_def:
  fast2 nrm uni adj vof key blk n kgb =
    MAP FST
      (FILTER SND
         (mlmap$toAscList (lazy_memo nrm uni adj vof key blk n kgb)))
End

(* ------------------------------------------------------------------------ *)
(* The assumption on the blocks                                              *)
(* ------------------------------------------------------------------------ *)

Definition subseq_def:
  subseq [] ys = T ∧
  subseq (x::xs) [] = F ∧
  subseq (x::xs) (y::ys) = ((x = y ∧ subseq xs ys) ∨ subseq (x::xs) ys)
End

(* Every face of a slice is a union of blocks of that slice. *)
Definition cover_ok_def:
  cover_ok blk kgb verts faces ⇔
    ∀x th ls l f.
      MEM (x:num,th,ls) kgb ∧ MEM l ls ∧ MEM f faces ∧
      matched th l (bary verts f) ⇒
      ∃bs. subseq bs (blk x th l) ∧ EVERY (λb. b ≠ []) bs ∧
           PERM (FLAT bs) (f:num list)
End

(* ------------------------------------------------------------------------ *)
(* Correctness of one slice                                                  *)
(* ------------------------------------------------------------------------ *)

Theorem face_chk_thm:
  ∀b. face_chk adj n b ⇔ cl_ok adj n b
Proof
  Induct
  >- simp[face_chk_def, cl_ok_def]
  \\ simp[face_chk_def]
  \\ gen_tac
  \\ simp[cl_ok_def, EVERY_MEM]
  \\ eq_tac \\ rw[] \\ gvs[] \\ metis_tac[]
QED

Theorem cl_ok_append:
  cl_ok adj n vt ⇒
  (face_chk adj n b ∧ compat adj b vt ⇔ cl_ok adj n (b ++ vt))
Proof
  simp[face_chk_thm, cl_ok_def, compat_def, ALL_DISTINCT_APPEND, EVERY_MEM]
  \\ strip_tac
  \\ eq_tac \\ rw[] \\ gvs[] \\ metis_tac[]
QED

Theorem sub_face:
  face_ok adj n f ∧ g ≠ [] ∧ ALL_DISTINCT g ∧ (∀i. MEM i g ⇒ MEM i f) ⇒
  face_ok adj n g
Proof
  rw[face_ok_def, cl_ok_def, EVERY_MEM]
QED

(* The faces of the slice (th, l). *)
Definition slf_def:
  slf adj vof n th l f ⇔ face_ok adj n f ∧ matched th l (baryf vof f)
End

Definition slice_hyp_def:
  slice_hyp nrm uni adj vof n (x:num) th l U ⇔
    (∀f g. slf adj vof n th l f ∧ slf adj vof n th l g ∧
           (∀i. MEM i g ⇒ MEM i f) ∧
           uni (nrm x l (baryf vof f) : mlstring) ⇒
           uni (nrm x l (baryf vof g))) ∧
    (∀f. slf adj vof n th l f ∧ uni (nrm x l (baryf vof f)) ⇒
         nrm x l (baryf vof f) ∈ U)
End

Definition st_ok_def:
  st_ok nrm uni adj vof n (x:num) th l U (live, bad, memo) ⇔
    memo_ok uni U memo ∧ map_ok bad ∧
    (∀k g. mlmap$lookup bad (k:mlstring) = SOME g ⇒
           slf adj vof n th l g ∧ ¬uni (nrm x l (baryf vof g))) ∧
    EVERY (λnd. face_ok adj n (FLAT nd) ∧
                (matched th l (baryf vof (FLAT nd)) ⇒
                 mlmap$lookup memo (nrm x l (baryf vof (FLAT nd))) = SOME T))
          live
End

Theorem st_ok_memo[local]:
  st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
  memo_ok uni U memo2 ∧ memo_le memo memo2 ⇒
  st_ok nrm uni adj vof n x th l U (live, bad, memo2)
Proof
  rw[st_ok_def, EVERY_MEM, memo_le_def] \\ res_tac \\ fs[]
QED

Theorem st_ok_bad[local]:
  st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
  slf adj vof n th l g ∧ ¬uni (nrm x l (baryf vof g)) ⇒
  st_ok nrm uni adj vof n x th l U (live, mlmap$insert bad k g, memo)
Proof
  rw[st_ok_def]
  >- simp[mlmapTheory.insert_thm]
  \\ gvs[mlmapTheory.lookup_insert]
  \\ pop_assum mp_tac \\ rw[] \\ gvs[] \\ res_tac
QED

Theorem st_ok_cons[local]:
  st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
  face_ok adj n (FLAT nd) ∧
  (matched th l (baryf vof (FLAT nd)) ⇒
   mlmap$lookup memo (nrm x l (baryf vof (FLAT nd))) = SOME T) ⇒
  st_ok nrm uni adj vof n x th l U (nd::live, bad, memo)
Proof
  rw[st_ok_def]
QED

Theorem st_ok_nil[local]:
  st_ok nrm uni adj vof n x th l U (live, bad, memo) ⇒
  st_ok nrm uni adj vof n x th l U ([], bad, memo)
Proof
  rw[st_ok_def] \\ res_tac
QED

Theorem st_ok_live[local]:
  st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
  st_ok nrm uni adj vof n x th l U (new, bad1, memo1) ∧
  memo_le memo memo1 ⇒
  st_ok nrm uni adj vof n x th l U (new ++ live, bad1, memo1)
Proof
  rw[st_ok_def, EVERY_MEM, memo_le_def] \\ res_tac \\ fs[]
QED

Theorem has_bad_thm[local]:
  has_bad bad key b nd vs ⇒
  ∃k g. mlmap$lookup bad k = SOME g ∧ subface g vs
Proof
  rw[has_bad_def, EXISTS_MEM]
  \\ every_case_tac \\ fs[]
  \\ metis_tac[]
QED

Theorem consider_thm:
  ∀b nd new bad memo new' bad' memo'.
    slice_hyp nrm uni adj vof n x th l U ∧
    st_ok nrm uni adj vof n x th l U (new, bad, memo) ∧
    cl_ok adj n (FLAT nd) ∧
    consider nrm uni adj vof key n x th l b nd (new, bad, memo) =
      (new', bad', memo') ⇒
    st_ok nrm uni adj vof n x th l U (new', bad', memo') ∧
    memo_le memo memo' ∧
    (new' = new ∨ new' = (b::nd)::new) ∧
    (b ≠ [] ∧ face_ok adj n (b ++ FLAT nd) ∧
     (matched th l (baryf vof (b ++ FLAT nd)) ⇒
      uni (nrm x l (baryf vof (b ++ FLAT nd)))) ⇒
     MEM (b::nd) new')
Proof
  rpt gen_tac \\ strip_tac
  \\ qpat_x_assum `consider _ _ _ _ _ _ _ _ _ _ _ _ = _` mp_tac
  \\ simp[consider_def]
  \\ IF_CASES_TAC
  >- (
    (* not a face *)
    strip_tac \\ gvs[] \\ strip_tac \\ gvs[face_ok_def]
    \\ metis_tac[cl_ok_append])
  \\ `face_ok adj n (b ++ FLAT nd)` by (
        fs[face_ok_def] \\ metis_tac[cl_ok_append])
  \\ IF_CASES_TAC
  >- (
    (* a face, but not of this slice *)
    strip_tac \\ gvs[] \\ irule st_ok_cons \\ simp[])
  \\ `slf adj vof n th l (b ++ FLAT nd)` by fs[slf_def]
  \\ IF_CASES_TAC
  >- (
    (* a face of the candidate is known not to be unitary *)
    drule has_bad_thm \\ strip_tac
    \\ `slf adj vof n th l g ∧ ¬uni (nrm x l (baryf vof g))` by (
          qpat_x_assum `st_ok _ _ _ _ _ _ _ _ _ _`
            (strip_assume_tac o SIMP_RULE (srw_ss()) [st_ok_def])
          \\ res_tac \\ simp[])
    \\ `¬uni (nrm x l (baryf vof (b ++ FLAT nd)))` by (
          strip_tac
          \\ fs[slice_hyp_def]
          \\ first_x_assum (qspecl_then [`b ++ FLAT nd`,`g`] mp_tac)
          \\ impl_tac >- (simp[] \\ fs[subface_def, EVERY_MEM])
          \\ simp[])
    \\ strip_tac \\ gvs[] \\ irule st_ok_bad \\ simp[])
  \\ qabbrev_tac `p = nrm x l (baryf vof (b ++ FLAT nd))`
  \\ Cases_on `mlmap$lookup memo p` \\ simp[]
  >- (
    (* not in the memo: ask the oracle *)
    `memo_ok uni U (mlmap$insert memo p (uni p)) ∧
     memo_le memo (mlmap$insert memo p (uni p)) ∧
     mlmap$lookup (mlmap$insert memo p (uni p)) p = SOME (uni p)` by (
          irule memo_insert \\ fs[st_ok_def, slice_hyp_def, Abbr `p`])
    \\ `st_ok nrm uni adj vof n x th l U
          (new, bad, mlmap$insert memo p (uni p))`
          by (irule st_ok_memo \\ metis_tac[])
    \\ IF_CASES_TAC \\ strip_tac \\ gvs[]
    >- (irule st_ok_cons \\ gvs[Abbr `p`])
    \\ irule st_ok_bad \\ gvs[Abbr `p`])
  (* already in the memo *)
  \\ rename1 `SOME u`
  \\ `u ⇔ uni p` by (fs[st_ok_def, memo_ok_def] \\ metis_tac[])
  \\ Cases_on `u` \\ simp[] \\ strip_tac \\ gvs[]
  >- (irule st_ok_cons \\ gvs[Abbr `p`])
  \\ irule st_ok_bad \\ gvs[Abbr `p`]
QED

Theorem consider_fold:
  slice_hyp nrm uni adj vof n x th l U ⇒
  ∀nds new bad memo new' bad' memo'.
    EVERY (λnd. face_ok adj n (FLAT nd)) nds ∧
    st_ok nrm uni adj vof n x th l U (new, bad, memo) ∧
    FOLDL (λst nd. consider nrm uni adj vof key n x th l b nd st)
          (new, bad, memo) nds = (new', bad', memo') ⇒
    st_ok nrm uni adj vof n x th l U (new', bad', memo') ∧
    memo_le memo memo' ∧
    (∀t. MEM t new ⇒ MEM t new') ∧
    ∀nd. MEM nd nds ∧ b ≠ [] ∧ face_ok adj n (b ++ FLAT nd) ∧
         (matched th l (baryf vof (b ++ FLAT nd)) ⇒
          uni (nrm x l (baryf vof (b ++ FLAT nd)))) ⇒
         MEM (b::nd) new'
Proof
  strip_tac
  \\ Induct
  >- (rw[] \\ gvs[])
  \\ rpt gen_tac \\ strip_tac
  \\ `∃new1 bad1 memo1.
        consider nrm uni adj vof key n x th l b h (new, bad, memo) =
        (new1, bad1, memo1)` by metis_tac[PAIR]
  \\ qspecl_then [`b`,`h`,`new`,`bad`,`memo`,`new1`,`bad1`,`memo1`] mp_tac
       consider_thm
  \\ impl_tac >- fs[face_ok_def]
  \\ strip_tac
  \\ first_x_assum (qspecl_then [`new1`,`bad1`,`memo1`,`new'`,`bad'`,`memo'`]
                      mp_tac)
  \\ (impl_tac >- gvs[])
  \\ strip_tac
  \\ (rpt conj_tac
      >- simp[]
      >- metis_tac[memo_le_trans]
      >- (rw[] \\ gvs[])
      \\ rw[] \\ gvs[])
QED

Theorem round_thm:
  ∀b live bad memo live' bad' memo'.
    slice_hyp nrm uni adj vof n x th l U ∧
    st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
    round nrm uni adj vof key n x th l b (live, bad, memo) =
      (live', bad', memo') ⇒
    st_ok nrm uni adj vof n x th l U (live', bad', memo') ∧
    memo_le memo memo' ∧
    (∀t. MEM t live ⇒ MEM t live') ∧
    ∀nd. (nd = [] ∨ MEM nd live) ∧ b ≠ [] ∧
         face_ok adj n b ∧
         (matched th l (baryf vof b) ⇒ uni (nrm x l (baryf vof b))) ∧
         face_ok adj n (b ++ FLAT nd) ∧
         (matched th l (baryf vof (b ++ FLAT nd)) ⇒
          uni (nrm x l (baryf vof (b ++ FLAT nd)))) ⇒
         MEM (b::nd) live'
Proof
  rpt gen_tac \\ strip_tac
  \\ `∃new1 bad1 memo1.
        consider nrm uni adj vof key n x th l b [] ([], bad, memo) =
        (new1, bad1, memo1)` by metis_tac[PAIR]
  \\ `st_ok nrm uni adj vof n x th l U ([], bad, memo)`
        by metis_tac[st_ok_nil]
  \\ qspecl_then [`b`,`[]`,`[]`,`bad`,`memo`,`new1`,`bad1`,`memo1`] mp_tac
       consider_thm
  \\ impl_tac >- simp[cl_ok_def]
  \\ simp[]
  \\ strip_tac
  \\ qpat_x_assum `round _ _ _ _ _ _ _ _ _ _ _ = _` mp_tac
  \\ asm_simp_tac (srw_ss()) [round_def]
  >- (
    (* the block alone failed *)
    strip_tac \\ gvs[] \\ metis_tac[st_ok_live, APPEND])
  \\ `∃new bad2 memo2.
        FOLDL (λst nd. consider nrm uni adj vof key n x th l b nd st)
              ([[b]], bad1, memo1) (REVERSE live) = (new, bad2, memo2)`
        by metis_tac[PAIR]
  \\ qpat_x_assum `consider _ _ _ _ _ _ _ _ _ _ _ _ = _` kall_tac
  \\ qpat_x_assum `FOLDL _ _ _ = _` (fn th => simp[th] \\ assume_tac th)
  \\ strip_tac
  \\ gvs[]
  \\ drule consider_fold
  \\ disch_then (qspecl_then [`key`,`b`,`REVERSE live`,`[[b]]`,`bad1`,`memo1`,
                              `new`,`bad'`,`memo'`] mp_tac)
  \\ impl_tac
  >- (qpat_x_assum `st_ok _ _ _ _ _ _ _ _ _ (live,_,_)` mp_tac
      \\ simp[st_ok_def, EVERY_REVERSE, EVERY_MEM])
  \\ strip_tac
  \\ `memo_le memo memo'` by metis_tac[memo_le_trans]
  \\ conj_tac >- metis_tac[st_ok_live]
  \\ rw[] \\ gvs[]
QED

Theorem subseq_nil[local]:
  subseq bs [] ⇔ bs = []
Proof
  Cases_on `bs` \\ simp[subseq_def]
QED

(* What closedness gives for a subset of a unitary face of the slice. *)
Theorem blk_sub[local]:
  slice_hyp nrm uni adj vof n x th l U ∧
  slf adj vof n th l f ∧ uni (nrm x l (baryf vof f)) ∧
  g ≠ [] ∧ ALL_DISTINCT g ∧ (∀i. MEM i g ⇒ MEM i f) ⇒
  face_ok adj n g ∧
  (matched th l (baryf vof g) ⇒ uni (nrm x l (baryf vof g)))
Proof
  (strip_tac
  \\ `face_ok adj n f` by fs[slf_def]
  \\ `face_ok adj n g` by metis_tac[sub_face]
  \\ simp[] \\ strip_tac
  \\ `slf adj vof n th l g` by simp[slf_def])
  \\ (qpat_x_assum `slice_hyp _ _ _ _ _ _ _ _ _`
       (strip_assume_tac o SIMP_RULE (srw_ss()) [slice_hyp_def]))
  \\ (metis_tac[])
QED

Theorem rev_cons_app[local]:
  REVERSE (h::bs) ++ nd = REVERSE bs ++ h::nd
Proof
  simp[]
QED

Theorem rounds_thm:
  slice_hyp nrm uni adj vof n x th l U ⇒
  ∀blocks live bad memo live' bad' memo'.
    st_ok nrm uni adj vof n x th l U (live, bad, memo) ∧
    FOLDL (λst b. round nrm uni adj vof key n x th l b st)
          (live, bad, memo) blocks = (live', bad', memo') ⇒
    st_ok nrm uni adj vof n x th l U (live', bad', memo') ∧
    memo_le memo memo' ∧
    (∀t. MEM t live ⇒ MEM t live') ∧
    ∀bs nd f.
      subseq bs blocks ∧ EVERY (λb. b ≠ []) bs ∧
      (nd = [] ∨ MEM nd live) ∧
      slf adj vof n th l f ∧ uni (nrm x l (baryf vof f)) ∧
      ALL_DISTINCT (FLAT (REVERSE bs ++ nd)) ∧
      (∀i. MEM i (FLAT (REVERSE bs ++ nd)) ⇒ MEM i f) ⇒
      REVERSE bs ++ nd = [] ∨ MEM (REVERSE bs ++ nd) live'
Proof
  strip_tac \\ Induct
  >- (rw[subseq_nil] \\ gvs[])
  \\ rpt gen_tac \\ strip_tac
  \\ `∃live1 bad1 memo1.
        round nrm uni adj vof key n x th l h (live, bad, memo) =
        (live1, bad1, memo1)` by metis_tac[PAIR]
  \\ qpat_x_assum `FOLDL _ _ (_::_) = _` mp_tac
  \\ asm_simp_tac bool_ss [FOLDL]
  \\ strip_tac
  \\ qspecl_then [`h`,`live`,`bad`,`memo`,`live1`,`bad1`,`memo1`] mp_tac
       round_thm
  \\ impl_tac >- simp[]
  \\ strip_tac
  \\ first_x_assum (qspecl_then [`live1`,`bad1`,`memo1`,`live'`,`bad'`,`memo'`]
                      mp_tac)
  \\ impl_tac >- simp[]
  \\ strip_tac
  \\ rpt conj_tac
  >- simp[]
  >- metis_tac[memo_le_trans]
  >- simp[]
  (* the hypotheses are kept as one assumption: stripping them would split
     the cases nd = [] and MEM nd live, which are treated alike *)
  \\ rpt gen_tac \\ disch_then assume_tac \\ Cases_on `bs`
  >- (
    first_x_assum (qspecl_then [`[]`,`nd`,`f`] mp_tac)
    \\ (impl_tac >- (fs[subseq_def] \\ metis_tac[]))
    \\ simp[])
  \\ rename1 `subseq (b0::bs') (h::blocks)`
  \\ Cases_on `subseq (b0::bs') blocks`
  >- (
    (* the block h is not taken *)
    first_x_assum (qspecl_then [`b0::bs'`,`nd`,`f`] mp_tac)
    \\ (impl_tac >- (asm_rewrite_tac[] \\ metis_tac[]))
    \\ rewrite_tac[])
  (* the block h is taken *)
  \\ `b0 = h ∧ subseq bs' blocks` by (
        qpat_x_assum `subseq (_::_) (_::_) ∧ _` mp_tac
        \\ asm_simp_tac (srw_ss()) [subseq_def])
  \\ pop_assum mp_tac \\ pop_assum SUBST_ALL_TAC \\ strip_tac
  \\ qpat_x_assum `subseq (_::_) (_::_) ∧ _`
       (assume_tac o REWRITE_RULE [rev_cons_app])
  \\ `h ≠ [] ∧ h ++ FLAT nd ≠ [] ∧ ALL_DISTINCT h ∧
      ALL_DISTINCT (h ++ FLAT nd) ∧
      (∀i. MEM i h ⇒ MEM i f) ∧ (∀i. MEM i (h ++ FLAT nd) ⇒ MEM i f) ∧
      slf adj vof n th l f ∧ uni (nrm x l (baryf vof f)) ∧
      EVERY (λb. b ≠ []) bs'` by (
        pop_assum mp_tac
        \\ simp_tac (srw_ss()) [ALL_DISTINCT_APPEND]
        \\ metis_tac[])
  \\ `face_ok adj n h ∧
      (matched th l (baryf vof h) ⇒ uni (nrm x l (baryf vof h)))` by (
        irule blk_sub \\ metis_tac[])
  \\ `face_ok adj n (h ++ FLAT nd) ∧
      (matched th l (baryf vof (h ++ FLAT nd)) ⇒
       uni (nrm x l (baryf vof (h ++ FLAT nd))))` by (
        irule blk_sub \\ metis_tac[])
  \\ `MEM (h::nd) live1` by (
        qpat_x_assum `∀nd. _ ⇒ MEM (h::nd) live1` irule
        \\ asm_rewrite_tac[] \\ metis_tac[])
  \\ first_x_assum (qspecl_then [`bs'`,`h::nd`,`f`] mp_tac)
  \\ rewrite_tac[rev_cons_app]
  \\ disch_then irule \\ asm_rewrite_tac[] \\ simp[]
QED

Theorem perm_flat_reverse[local]:
  ∀l. PERM (FLAT (REVERSE l)) (FLAT l)
Proof
  Induct \\ simp[FLAT_APPEND]
  \\ gen_tac
  \\ irule PERM_TRANS
  \\ qexists_tac `h ++ FLAT (REVERSE l)`
  \\ simp[PERM_APPEND, PERM_APPEND_IFF]
QED

Theorem baryf_perm:
  PERM f g ⇒ baryf vof f = baryf vof g
Proof
  rw[baryf_def]
  >- (irule vsum_perm \\ irule PERM_MAP \\ simp[])
  \\ metis_tac[PERM_LENGTH]
QED

Theorem lazy_slice_thm:
  slice_hyp nrm uni adj vof n x th l U ∧ memo_ok uni U memo ⇒
  memo_ok uni U (lazy_slice nrm uni adj vof key n x th l blocks memo) ∧
  memo_le memo (lazy_slice nrm uni adj vof key n x th l blocks memo) ∧
  ∀f bs. slf adj vof n th l f ∧ uni (nrm x l (baryf vof f)) ∧
         subseq bs blocks ∧ EVERY (λb. b ≠ []) bs ∧ PERM (FLAT bs) f ⇒
         mlmap$lookup (lazy_slice nrm uni adj vof key n x th l blocks memo)
           (nrm x l (baryf vof f)) = SOME T
Proof
  (strip_tac
  \\ simp[lazy_slice_def]
  \\ `∃live' bad' memo'.
        FOLDL (λst b. round nrm uni adj vof key n x th l b st)
              ([], mlmap$empty mlstring$compare, memo) blocks =
        (live', bad', memo')` by metis_tac[PAIR]
  \\ simp[]
  \\ drule rounds_thm
  \\ disch_then (qspecl_then [`key`,`blocks`,`[]`,
                              `mlmap$empty mlstring$compare`,`memo`,
                              `live'`,`bad'`,`memo'`] mp_tac))
  \\ (impl_tac
  >- simp[st_ok_def, mlmapTheory.empty_thm, mlstringTheory.TotOrd_compare,
          mlmapTheory.lookup_thm])
  \\ (strip_tac
  \\ conj_tac >- fs[st_ok_def]
  \\ simp[]
  \\ rpt strip_tac)
  \\ (`PERM (FLAT (REVERSE bs)) f` by metis_tac[perm_flat_reverse, PERM_TRANS]
  \\ `ALL_DISTINCT f ∧ f ≠ []` by fs[slf_def, face_ok_def, cl_ok_def]
  \\ `bs ≠ []` by (strip_tac \\ gvs[])
  \\ `ALL_DISTINCT (FLAT (REVERSE bs)) ∧ ∀i. MEM i (FLAT (REVERSE bs)) ⇒ MEM i f`
        by metis_tac[ALL_DISTINCT_PERM, PERM_MEM_EQ])
  \\ (first_x_assum (qspecl_then [`bs`,`[]`,`f`] mp_tac)
  \\ rewrite_tac[APPEND_NIL])
  \\ (impl_tac >- asm_rewrite_tac[])
  \\ (asm_simp_tac (srw_ss()) [] \\ strip_tac)
  \\ (`baryf vof (FLAT (REVERSE bs)) = baryf vof f` by metis_tac[baryf_perm]
  \\ `matched th l (baryf vof f)` by fs[slf_def]
  \\ qpat_x_assum `st_ok _ _ _ _ _ _ _ _ _ (live',_,_)`
       (strip_assume_tac o SIMP_RULE (srw_ss()) [st_ok_def, EVERY_MEM]))
  \\ (qpat_x_assum `∀nd. MEM nd live' ⇒ _` (qspec_then `REVERSE bs` mp_tac)
  \\ asm_simp_tac (srw_ss()) [])
QED

(* ------------------------------------------------------------------------ *)
(* Correctness of the lazy program                                           *)
(* ------------------------------------------------------------------------ *)

Theorem slf_canon[local]:
  slf adj (vget verts) (LENGTH verts) th l g ⇒
  ∃g'. MEM g' (faces_of adj (LENGTH verts)) ∧ PERM g g' ∧
       matched th l (bary verts g') ∧ bary verts g' = baryf (vget verts) g
Proof
  rw[slf_def]
  \\ drule face_canon \\ strip_tac
  \\ qexists_tac `f` \\ simp[]
  \\ metis_tac[bary_perm, baryf_vget]
QED

(* Closedness of the faces of the slice, in the form the search uses it. *)
Theorem slice_hyp_thm[local]:
  face_closed nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  MEM (x,th,ls) kgb ∧ MEM l ls ⇒
  slice_hyp nrm uni adj (vget verts) (LENGTH verts) x th l
    (U_ref nrm uni kgb verts (faces_of adj (LENGTH verts)))
Proof
  strip_tac
  \\ simp[slice_hyp_def]
  \\ conj_tac
  >- (
    rpt strip_tac
    \\ `∃f'. MEM f' (faces_of adj (LENGTH verts)) ∧ PERM f f' ∧
             matched th l (bary verts f') ∧
             bary verts f' = baryf (vget verts) f` by metis_tac[slf_canon]
    \\ `∃g'. MEM g' (faces_of adj (LENGTH verts)) ∧ PERM g g' ∧
             matched th l (bary verts g') ∧
             bary verts g' = baryf (vget verts) g` by metis_tac[slf_canon]
    \\ qpat_x_assum `face_closed _ _ _ _ _`
         (mp_tac o SIMP_RULE (srw_ss()) [face_closed_def])
    \\ disch_then (qspecl_then [`x`,`th`,`ls`,`l`,`f'`,`g'`] mp_tac)
    \\ impl_tac >- (asm_simp_tac (srw_ss()) [] \\ metis_tac[PERM_MEM_EQ])
    \\ asm_simp_tac (srw_ss()) [])
  \\ rpt strip_tac
  \\ `∃f'. MEM f' (faces_of adj (LENGTH verts)) ∧ PERM f f' ∧
           matched th l (bary verts f') ∧
           bary verts f' = baryf (vget verts) f` by metis_tac[slf_canon]
  \\ simp[U_ref_def]
  \\ qexistsl_tac [`x`,`th`,`ls`,`l`,`f'`]
  \\ asm_simp_tac (srw_ss()) []
QED

Theorem lazy_x_thm:
  face_closed nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  cover_ok blk kgb verts (faces_of adj (LENGTH verts)) ∧
  MEM (x,th,ls) kgb ∧
  memo_ok uni (U_ref nrm uni kgb verts (faces_of adj (LENGTH verts))) m ⇒
  memo_ok uni (U_ref nrm uni kgb verts (faces_of adj (LENGTH verts)))
    (lazy_x nrm uni adj (vget verts) key blk (LENGTH verts) m (x,th,ls)) ∧
  memo_le m
    (lazy_x nrm uni adj (vget verts) key blk (LENGTH verts) m (x,th,ls)) ∧
  ∀l f. MEM l ls ∧ MEM f (faces_of adj (LENGTH verts)) ∧
        matched th l (bary verts f) ∧ uni (nrm x l (bary verts f)) ⇒
        mlmap$lookup
          (lazy_x nrm uni adj (vget verts) key blk (LENGTH verts) m (x,th,ls))
          (nrm x l (bary verts f)) = SOME T
Proof
  strip_tac
  \\ qabbrev_tac `faces = faces_of adj (LENGTH verts)`
  \\ qabbrev_tac `U = U_ref nrm uni kgb verts faces`
  \\ qspecl_then
       [`memo_ok uni U`,
        `λmemo l. lazy_slice nrm uni adj (vget verts) key (LENGTH verts)
                    x th l (blk x th l) memo`,
        `λl p. ∃f. MEM f faces ∧ matched th l (bary verts f) ∧
                   p = nrm x l (bary verts f) ∧ uni p`,
        `ls`, `m`] mp_tac FOLDL_memo
  \\ impl_tac
  >- (
    asm_simp_tac (srw_ss()) []
    \\ rpt gen_tac \\ strip_tac
    \\ rename1 `MEM l ls`
    \\ `slice_hyp nrm uni adj (vget verts) (LENGTH verts) x th l U`
          by (unabbrev_all_tac \\ irule slice_hyp_thm \\ metis_tac[])
    \\ drule lazy_slice_thm
    \\ disch_then (qspecl_then [`m'`,`key`,`blk x th l`] mp_tac)
    \\ (impl_tac >- asm_rewrite_tac[])
    \\ strip_tac
    \\ asm_rewrite_tac[]
    \\ rpt strip_tac
    \\ rpt BasicProvers.VAR_EQ_TAC
    \\ qpat_x_assum `cover_ok _ _ _ _`
         (mp_tac o SIMP_RULE (srw_ss()) [cover_ok_def])
    \\ disch_then (qspecl_then [`x`,`th`,`ls`,`l`,`f`] mp_tac)
    \\ (impl_tac >- asm_rewrite_tac[])
    \\ strip_tac
    \\ `slf adj (vget verts) (LENGTH verts) th l f` by (
          fs[slf_def, baryf_vget, Abbr `faces`, MEM_faces_of])
    \\ first_x_assum (qspecl_then [`f`,`bs`] mp_tac)
    \\ asm_simp_tac (srw_ss()) [baryf_vget])
  \\ simp[lazy_x_def]
  \\ strip_tac
  \\ asm_rewrite_tac[]
  \\ rpt strip_tac
  \\ first_x_assum irule
  \\ qexists_tac `l` \\ asm_simp_tac (srw_ss()) []
  \\ qexists_tac `f` \\ asm_simp_tac (srw_ss()) []
QED

Theorem lazy_memo_thm:
  face_closed nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  cover_ok blk kgb verts (faces_of adj (LENGTH verts)) ⇒
  memo_ok uni (U_ref nrm uni kgb verts (faces_of adj (LENGTH verts)))
    (lazy_memo nrm uni adj (vget verts) key blk (LENGTH verts) kgb) ∧
  ∀p. p ∈ U_ref nrm uni kgb verts (faces_of adj (LENGTH verts)) ⇒
      mlmap$lookup
        (lazy_memo nrm uni adj (vget verts) key blk (LENGTH verts) kgb) p =
      SOME T
Proof
  strip_tac
  \\ qabbrev_tac `faces = faces_of adj (LENGTH verts)`
  \\ qabbrev_tac `U = U_ref nrm uni kgb verts faces`
  \\ rewrite_tac[lazy_memo_def]
  \\ qspecl_then
       [`memo_ok uni U`,
        `lazy_x nrm uni adj (vget verts) key blk (LENGTH verts)`,
        `λa p. ∃x th ls l f.
                 a = (x,th,ls) ∧ MEM l ls ∧ MEM f faces ∧
                 matched th l (bary verts f) ∧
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
    \\ qspecl_then [`x`,`verts`,`uni`,`th`,`nrm`,`m`,`ls`,`kgb`,`key`,`blk`,
                    `adj`] mp_tac (GEN_ALL lazy_x_thm)
    \\ (impl_tac >- (unabbrev_all_tac \\ asm_rewrite_tac[]))
    \\ unabbrev_all_tac
    \\ strip_tac
    \\ asm_simp_tac (srw_ss()) [PULL_EXISTS])
  \\ strip_tac
  \\ asm_rewrite_tac[]
  \\ rw[Abbr `U`, U_ref_def]
  \\ first_x_assum irule
  \\ qexists_tac `(x,th,ls)`
  \\ asm_simp_tac (srw_ss()) []
  \\ qexistsl_tac [`l`,`f`]
  \\ asm_simp_tac (srw_ss()) []
QED

Theorem fast2_correct:
  face_closed nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  cover_ok blk kgb verts (faces_of adj (LENGTH verts)) ⇒
  set (fast2 nrm uni adj (vget verts) key blk (LENGTH verts) kgb) =
    U_ref nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  SORTED key_lt (fast2 nrm uni adj (vget verts) key blk (LENGTH verts) kgb)
Proof
  strip_tac
  \\ drule_all lazy_memo_thm
  \\ disch_then (qspec_then `key` mp_tac)
  \\ qabbrev_tac
       `memo = lazy_memo nrm uni adj (vget verts) key blk (LENGTH verts) kgb`
  \\ strip_tac
  \\ fs[memo_ok_def]
  \\ simp[fast2_def]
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

(* The lazy program returns the same list as the slow program run on all
   faces. *)
Theorem fast2_eq_slow:
  face_closed nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  cover_ok blk kgb verts (faces_of adj (LENGTH verts)) ⇒
  fast2 nrm uni adj (vget verts) key blk (LENGTH verts) kgb =
  slow nrm uni kgb verts (faces_of adj (LENGTH verts))
Proof
  strip_tac
  \\ irule sorted_key_lt_eq
  \\ metis_tac[fast2_correct, slow_correct]
QED

(* ------------------------------------------------------------------------ *)
(* Auditing the assumption on the blocks                                     *)
(* ------------------------------------------------------------------------ *)

Definition cover_chk_def:
  cover_chk (bl:num list list) (f:num list) ⇔
    let vs = FLAT (FILTER (λb. b ≠ [] ∧ subface b f) bl) in
      ALL_DISTINCT vs ∧ EVERY (λi. MEM i vs) f
End

Definition cover_audit_def:
  cover_audit blk kgb verts faces =
    let fbs = MAP (λf. (f, bary verts f)) faces in
      EVERY (λ(x:num,th,ls).
               let g = blk x th in
                 EVERY (λl. let bl = g l in
                              EVERY (λ(f,b). matched th l b ⇒ cover_chk bl f)
                                    fbs) ls) kgb
End

Theorem subseq_cons[local]:
  ∀xs ys. subseq xs ys ⇒ subseq xs (y::ys)
Proof
  Cases \\ simp[subseq_def]
QED

Theorem subseq_filter[local]:
  ∀l. subseq (FILTER P l) l
Proof
  Induct \\ rw[subseq_def]
  \\ irule subseq_cons \\ simp[]
QED

Theorem cover_audit_thm:
  EVERY ALL_DISTINCT faces ∧ cover_audit blk kgb verts faces ⇒
  cover_ok blk kgb verts faces
Proof
  rw[cover_audit_def, cover_ok_def, EVERY_MEM, MEM_MAP, PULL_EXISTS,
     FORALL_PROD, cover_chk_def]
  \\ first_x_assum drule
  \\ disch_then (qspecl_then [`l`,`f`,`FST (bary verts f)`,
                              `SND (bary verts f)`] mp_tac)
  \\ (impl_tac >- asm_simp_tac (srw_ss()) [])
  \\ strip_tac
  \\ qexists_tac `FILTER (λb. b ≠ [] ∧ subface b f) (blk x th l)`
  \\ simp[subseq_filter, MEM_FILTER]
  \\ irule PERM_ALL_DISTINCT
  \\ `ALL_DISTINCT f` by metis_tac[]
  \\ asm_simp_tac (srw_ss()) []
  \\ gen_tac \\ eq_tac
  >- (simp[MEM_FLAT, MEM_FILTER, subface_def, EVERY_MEM] \\ metis_tac[])
  \\ metis_tac[]
QED

Theorem faces_of_distinct:
  EVERY ALL_DISTINCT (faces_of adj n)
Proof
  rw[EVERY_MEM, MEM_faces_of, face_ok_def, cl_ok_def]
QED

(* With both audits passed nothing is assumed. *)
Theorem audits_fast2_eq_slow:
  audit nrm uni kgb verts (faces_of adj (LENGTH verts)) ∧
  cover_audit blk kgb verts (faces_of adj (LENGTH verts)) ⇒
  fast2 nrm uni adj (vget verts) key blk (LENGTH verts) kgb =
  slow nrm uni kgb verts (faces_of adj (LENGTH verts))
Proof
  strip_tac
  \\ irule fast2_eq_slow
  \\ metis_tac[audit_thm, cover_audit_thm, faces_of_distinct]
QED

(* ------------------------------------------------------------------------ *)
(* Splitting the KGB table                                                   *)
(* ------------------------------------------------------------------------ *)

(* The reference set of a KGB table is the union of the reference sets of
   its parts, and both assumptions pass to the parts.  So the table can be
   cut into pieces that are run separately. *)
Theorem U_ref_append:
  U_ref nrm uni (k1 ++ k2) verts faces =
  U_ref nrm uni k1 verts faces ∪ U_ref nrm uni k2 verts faces
Proof
  rw[EXTENSION, U_ref_def] \\ metis_tac[]
QED

Theorem U_ref_flat:
  ∀parts. U_ref nrm uni (FLAT parts) verts faces =
          BIGUNION (set (MAP (λk. U_ref nrm uni k verts faces) parts))
Proof
  Induct
  >- rw[EXTENSION, U_ref_def]
  \\ simp[U_ref_append]
QED

Theorem face_closed_part:
  face_closed nrm uni kgb verts faces ∧ (∀e. MEM e k1 ⇒ MEM e kgb) ⇒
  face_closed nrm uni k1 verts faces
Proof
  rw[face_closed_def] \\ metis_tac[]
QED

Theorem cover_ok_part:
  cover_ok blk kgb verts faces ∧ (∀e. MEM e k1 ⇒ MEM e kgb) ⇒
  cover_ok blk k1 verts faces
Proof
  rw[cover_ok_def] \\ metis_tac[]
QED

Theorem fast2_parts:
  face_closed nrm uni (FLAT parts) verts (faces_of adj (LENGTH verts)) ∧
  cover_ok blk (FLAT parts) verts (faces_of adj (LENGTH verts)) ⇒
  BIGUNION
    (set (MAP (λk. set (fast2 nrm uni adj (vget verts) key blk
                          (LENGTH verts) k)) parts)) =
  U_ref nrm uni (FLAT parts) verts (faces_of adj (LENGTH verts))
Proof
  strip_tac
  \\ simp[U_ref_flat]
  \\ AP_TERM_TAC
  \\ simp[EXTENSION, MEM_MAP]
  \\ gen_tac
  \\ eq_tac \\ strip_tac
  \\ qexists_tac `k` \\ simp[]
  \\ `face_closed nrm uni k verts (faces_of adj (LENGTH verts)) ∧
      cover_ok blk k verts (faces_of adj (LENGTH verts))` by (
        conj_tac
        >- (irule face_closed_part \\ qexists_tac `FLAT parts`
            \\ simp[MEM_FLAT] \\ metis_tac[])
        \\ irule cover_ok_part \\ qexists_tac `FLAT parts`
        \\ simp[MEM_FLAT] \\ metis_tac[])
  \\ metis_tac[fast2_correct]
QED

(* ------------------------------------------------------------------------ *)
(* Adjacency of vertices                                                     *)
(* ------------------------------------------------------------------------ *)

(* The position of the rational number p/d on the line cut at the integers:
   2k for the integer k, 2k+1 for the open interval (k, k+1). *)
Definition cell_def:
  cell (d:int) (p:int) = 2 * (p / d) + (if p % d = 0 then 0 else 1)
End

Definition cellv_def:
  cellv d coroots (v:int list) = MAP (λa. cell d (vdot a v)) coroots
End

(* Two positions are separated when an integer lies strictly between them. *)
Definition sepc_def:
  sepc (a:int) (b:int) ⇔
    let lo = (if a ≤ b then a else b) in
    let hi = (if a ≤ b then b else a) in
      3 ≤ hi - lo ∨ (hi - lo = 2 ∧ lo % 2 ≠ 0)
End

Definition nosep_def:
  nosep [] (ys:int list) = T ∧
  nosep (x::xs) [] = T ∧
  nosep (x::xs) (y::ys) = (¬sepc x y ∧ nosep xs ys)
End

(* ------------------------------------------------------------------------ *)
(* Blocks                                                                    *)
(* ------------------------------------------------------------------------ *)

Definition iota_def:
  iota (i:num) 0 = [] ∧
  iota i (SUC k) = i :: iota (i + 1) k
End

Definition vsub_def:
  vsub [] (ys:int list) = [] ∧
  vsub (x::xs) [] = x :: xs ∧
  vsub (x::xs) (y::ys) = (x - y) :: vsub xs ys
End

(* The blocks of the slice (th, l): the vertices fixed by the affine
   involution  v |-> (1 + th) l - th v,  and the adjacent pairs of vertices
   swapped by it. *)
Definition blk_orbit_def:
  blk_orbit adj vof key2 vidx (n:num) (x:num) th =
    let pre = MAP (λi. let v = vof i in (i, v, MAP (λr. vdot r v) th))
                  (iota 0 n) in
      (λl. let c = th1 th l in
             FLAT (MAP (λ(i,v,tv).
                          if vadd v tv = c then [[i]]
                          else
                            let w = vsub c tv in
                              case mlmap$lookup vidx (key2 w : mlstring) of
                                NONE => []
                              | SOME j =>
                                  if i < j ∧ vof j = w ∧ adj i j ∧ adj j i
                                  then [[i; j]] else []) pre))
End

(* The fixed vertices only, found by a table that is built once per KGB
   element.  This is all there is when the affine involution cannot swap
   two vertices of a face (G2, F4, E8). *)
Definition grp_add_def:
  grp_add key2 th vof m (i:num) =
    let k = key2 (th1 th (vof i)) : mlstring in
      mlmap$insert m k
        (i :: (case mlmap$lookup m k of NONE => [] | SOME is => is))
End

Definition blk_fixed_def:
  blk_fixed vof key2 (n:num) (x:num) th =
    let grp = FOLDL (grp_add key2 th vof) (mlmap$empty mlstring$compare)
                    (iota 0 n) in
      (λl. let c = th1 th l in
             case mlmap$lookup grp (key2 c) of
               NONE => []
             | SOME is =>
                 MAP (λi. [i]) (FILTER (λi. th1 th (vof i) = c) (REVERSE is)))
End
