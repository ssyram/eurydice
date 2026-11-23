open Krml.Ast
open Krml.DeBruijn
module H = Krml.Helpers
module L = Logging
open Krml.PrintAst.Ops

(** Expand compiler check queries after constant-initializer inlining. A query inside a global
    initializer, including one copied from a shared const-fn, evaluates to true; runtime functions
    retain their recorded flag. Only the compiler marker is erased, never a user call's effects. *)
let lower_check_queries files =
  let callers = Hashtbl.create 31 in
  let collect =
    object
      inherit [_] iter as super
      method! visit_DFunction _ _ _ _ _ _ caller _ body = super#visit_expr_w caller body

      method! visit_EApp ((caller, _) as env) callee arguments =
        (match callee.node with
        | EQualified lid ->
            Hashtbl.replace callers lid
              (caller :: Option.value ~default:[] (Hashtbl.find_opt callers lid))
        | _ -> ());
        super#visit_EApp env callee arguments
    end
  in
  collect#visit_files Builtin.const_eval_check.name files;
  let dependent = ref (Krml.Idents.LidSet.singleton Builtin.const_eval_check.name) in
  let pending = Queue.create () in
  Queue.add Builtin.const_eval_check.name pending;
  while not (Queue.is_empty pending) do
    let callee = Queue.take pending in
    List.iter
      (fun caller ->
        if not (Krml.Idents.LidSet.mem caller !dependent) then begin
          dependent := Krml.Idents.LidSet.add caller !dependent;
          Queue.add caller pending
        end)
      (Option.value ~default:[] (Hashtbl.find_opt callers callee))
  done;
  let visitor =
    object (self)
      inherit [_] map as super

      method! visit_DGlobal _ flags name n typ body =
        DGlobal (flags, name, n, typ, self#visit_expr_w true body)

      method! visit_DFunction _ cc flags n_cgs n typ name arguments body =
        super#visit_DFunction false cc flags n_cgs n typ name arguments body

      method! visit_expr ((constant_context, _) as env) expression =
        let expression = super#visit_expr env expression in
        match expression.node with
        | EApp ({ node = EQualified lid; _ }, [ runtime ]) when lid = Builtin.const_eval_check.name
          ->
            if constant_context then
              { expression with node = EBool true }
            else
              runtime
        | EApp ({ node = EQualified lid; _ }, _)
          when constant_context && Krml.Idents.LidSet.mem lid !dependent ->
            failwith
              ("Cannot expand a const-eval-dependent initializer call: "
              ^ String.concat "." (fst lid @ [ snd lid ]))
        | _ -> expression
    end
  in
  visitor#visit_files false files

(* Target cleanups invoked from bin/main.ml *)

(** Discarding a unit result is evaluation, not erasure of the expression that produced it. After
    zero-sized datatype simplification, remove both ignore representations while preserving the
    argument's effects and source metadata. Non-unit ignores retain their normal lowering. *)
let remove_unit_ignores =
  object
    inherit [_] map as super

    method! visit_expr (((), _) as env) expression =
      let expression = super#visit_expr env expression in
      let retained =
        match expression.node with
        | EIgnore value when value.typ = TUnit -> Some value
        | EApp
            ( {
                node =
                  ETApp
                    ({ node = EQualified ([ "LowStar"; "Ignore" ], "ignore"); _ }, [], [], [ TUnit ]);
                _;
              },
              [ value ] )
          when value.typ = TUnit -> Some value
        | _ -> None
      in
      match retained with
      | Some value -> { value with meta = expression.meta @ value.meta }
      | None -> expression
  end

(** Layout queries for unit must precede its C placeholder representation. Datatype simplification
    also turns zero-sized aggregates into unit; their size is zero, not the size of a C pointer.
    Only fold a literal unit argument, so this cleanup never discards argument effects. *)
let reduce_unit_layout_queries =
  object
    inherit [_] map as super

    method! visit_expr (((), _) as env) expression =
      let expression = super#visit_expr env expression in
      match expression.node with
      | EApp
          ( { node = ETApp ({ node = EQualified ([ "Eurydice" ], name); _ }, [], [], [ TUnit ]); _ },
            [ { node = EUnit; _ } ] )
        when name = "sizeof" || name = "alignof" ->
          let value =
            with_type (TInt SizeT)
              (EConstant
                 ( SizeT,
                   if name = "sizeof" then
                     "0"
                   else
                     "1" ))
          in
          { expression with node = value.node }
      | _ -> expression
  end

(* A note on the various cleanup phases for arrays to preserve the semantics of Rust. Assume
   `struct S { y: [u32; 4] }`.
   ... pass by ref
   1. remove_array_repeats: [e; N] becomes bufcreate e N, or bufcreateL, depending on some
      heuristics -- see comments in this phase 
   2. remove_literals: let x = S { y: foo } --> let x; x.y := foo; x
      where the assignment has an array type -- this is either because foo would decay in C and as
      such cannot appear in the initializer; or because of foo if of a syntactic form that does not
      suit itself to becoming an initializer (e.g. is an if-then-else).
   3. remove_implicit_array_copies: handles x := e1 at array types, including nested array cases
   ... hoist

   Phase 2. performs a limited form of hoisting, There is an invariant that hoist cannot be more
   aggressive than 2., otherwise, there will be array copy-assignments that won't be compiled.
*)

(* In the initial value of a variable, is this a suitable expression to initialize something that
   has an array type (or a struct that may contain arrays)? *)
let rec is_suitable_array_initializer =
  let rec subarrays_only_literals e =
    (* Underneath an initializer list *)
    match e.node, e.typ with
    | _, TArray _ ->
        (* In the case of nested arrays *)
        begin match e.node with
        | EBufCreateL (_, es) ->
            (* We only allow sub-initializer lists *)
            List.for_all subarrays_only_literals es
        | _ ->
            (* Anything else (e.g. variable) is not copy-assignment in C *)
            false
        end
    | EFlat es, _ -> List.for_all subarrays_only_literals (List.map snd es)
    | _ ->
        (* If this is not a nested array, then anything goes *)
        true
  in
  function
  | EAny | EBufCreate _ -> true
  | EBufCreateL (_, es) -> List.for_all subarrays_only_literals es
  | EFlat es -> List.for_all subarrays_only_literals (List.map snd es)
  | _ -> false

(* A general phase that removes assignments at array types. Note that all array repeat expressions
   are desugared before this. We try to reduce all cases to the assignment case (e1 := e2). *)
let remove_implicit_array_copies =
  object (self)
    inherit [_] map as super

    (* Desugar `lhs := rhs in e2`, because `rhs` has an array type and `not (is_suitable_initializer rhs)`. *)
    method private remove_assign n lhs rhs e2 =
      (* Krml.KPrint.bprintf "remove_assign %a := %a\n" pexpr lhs pexpr rhs; *)
      let is_array = function
        | TArray _ -> true
        | _ -> false
      in

      (* What are we trying to assign? *)
      match rhs.node with
      | EBufCreateL (Stack, es) ->
          if List.for_all (( = ) (List.hd es)) es && not (is_array (List.hd es).typ) then
            (* We assign a list of elements that are all identical -- optimize *)
            let lift = Krml.DeBruijn.lift 1 in
            ELet
              ( H.sequence_binding (),
                H.with_unit (EBufFill (lhs, List.hd es, Krml.Helpers.mk_uint32 (List.length es))),
                lift e2 )
          else begin
            (* lhs := bufcreatel e1, e2, ... ~~> lhs[0] := e1, lhs[1] := e2, ...
               we possibly recurse if the type of elements is an array *)
            assert (List.length es = int_of_string (snd n));
            let lift = Krml.DeBruijn.lift in
            let rec nest lifting_index array_index es =
              match es with
              | [] -> lift lifting_index (self#visit_expr_w () e2)
              | e :: es -> (
                  let array_index_ =
                    with_type H.usize (EConstant (SizeT, string_of_int array_index))
                  in
                  let lhs_i =
                    with_type (H.assert_tbuf_or_tarray lhs.typ) (EBufRead (lhs, array_index_))
                  in
                  match e.typ with
                  | TArray (_, n) ->
                      with_type e2.typ
                        (self#remove_assign n (lift lifting_index lhs_i) (lift lifting_index e)
                           (nest lifting_index (array_index + 1) es))
                  | _ ->
                      with_type e2.typ
                        (ELet
                           ( H.sequence_binding (),
                             H.with_unit (EAssign (lift lifting_index lhs_i, lift lifting_index e)),
                             nest (lifting_index + 1) (array_index + 1) es )))
            in
            (nest 0 0 es).node
          end
      | _ ->
          (* Something else, e.g. a variable -- generate a memcpy *)
          let zero = Krml.(Helpers.zero Constant.SizeT) in
          let rhs = self#visit_expr_w () rhs in
          let lhs = self#visit_expr_w () lhs in
          ELet
            ( H.sequence_binding (),
              H.with_unit (EBufBlit (rhs, zero, lhs, zero, PreCleanup.expr_of_constant n)),
              lift 1 (self#visit_expr_w () e2) )

    method! visit_ELet (((), _) as env) b e1 e2 =
      match b.typ, e1.node with
      (* INVALID INITIALIZATION: let b = e1 in e2 -- explode into assignments, recursively *)
      | TArray (_, n), _ when not (is_suitable_array_initializer e1.node) ->
          (* let b = <uninitialized> in *)
          ELet
            ( b,
              H.any,
              (* b := *)
              with_type e2.typ
                (self#remove_assign n (with_type b.typ (EBound 0)) (Krml.DeBruijn.lift 1 e1)
                   (* e2 *)
                   (self#visit_expr env e2)) )
      (* COPY: let _ = lhs := rhs with lhs.typ == TArray _ ... *)
      | _, EAssign (lhs, rhs) when H.is_array lhs.typ ->
          let n =
            match lhs.typ with
            | TArray (_, n) -> n
            | _ -> failwith "impossible"
          in
          (* Fixpoint here for multi-dimensional arrays. *)
          self#remove_assign n lhs rhs (subst H.eunit 0 e2)
      | _ -> super#visit_ELet env b e1 e2

    method! visit_EAssign env lhs rhs =
      (* COPY: lhs := rhs with lhs.typ == TArray _ ... *)
      match lhs.typ with
      | TArray (_, n) -> self#remove_assign n lhs rhs H.eunit
      | _ -> super#visit_EAssign env lhs rhs
  end

let remove_array_temporaries =
  object (self)
    inherit [_] map as _super

    method! visit_ELet (((), _) as env) b e1 e2 =
      (* let x: TArray (t, n) = any;
         blit (src, 0, dst, 0, n); // same length
         x
         ~~>
         src
      *)
      match snd !(b.node.mark), b.typ, e1.node, e2.node with
      | ( AtMost 2,
          TArray (_, l),
          EAny,
          ESequence
            [
              {
                node =
                  EBufBlit
                    ( src,
                      { node = EConstant (_, "0"); _ },
                      { node = EBound 0; _ },
                      { node = EConstant (_, "0"); _ },
                      { node = EConstant l'; _ } );
                _;
              };
              { node = EBound 0; _ };
            ] )
        when l = l' -> (subst H.eunit 0 src).node
      | _ -> ELet (b, self#visit_expr env e1, self#visit_expr env e2)
  end

(* We remove array repeat expressions.

   Such expressions might occur in any position; we rewrite everything into a
   single form let x = [e; n] with a let-binding. (The later hoist phase is
   going to do this anyhow, so we might as well do it now for simplicity.)

   - If the array repeat is made up of zeroes, or array repeats made of zeroes,
     then we generate (complete) initializer lists that the subsequent code-gen
     in CStarToC will be able to emit as = { 0 } (note that this works because
     we ensure such expressions are let-bound.) We could expand and generate
     EBufCreateL nodes for *any* array repeat whose bounds are statically known,
     but that's generally a bad idea.
   - If the array repeat is of a /simple form/ (i.e., e is a scalar value), then
     we use the BufCreate node, to be emitted later on (also in CStarToC) as a
     zero-initializer, a memset, or a for-loop.
   - Barring that, we use a for-loop and recurse.

   This happens BEFORE remove_implicit_array_copies above. *)
let remove_array_repeats =
  object (self)
    inherit [_] map as super

    method! visit_EApp env e es =
      (* This is the case where the declaration is not in let-binding position. This happens with
         e.g. `fn init() -> ... { [0; 32] }`. *)
      match e.node, es with
      | ETApp ({ node = EQualified lid; _ }, [ _ ], _, [ _ ]), [ _ ]
        when lid = Builtin.array_repeat.name ->
          (* Same logic as below: if we can do something smart (like, only zeroes), then we expand,
             let the subsequent `hoist` phase lift this into a let-binding, and code-gen will optimize this into
             { 0 }. If we can't do something smart, we let-bind, and fall back onto the general case. *)
          begin try (self#expand_repeat (fst env) (with_type (snd env) (EApp (e, es)))).node
          with Not_found ->
            (self#visit_expr env
               (with_type (snd env)
                  (ELet
                     ( H.fresh_binder "repeat_expression" (snd env),
                       with_type (snd env) (EApp (e, es)),
                       with_type (snd env) (EBound 0) ))))
              .node
          end
      | _ -> super#visit_EApp env e es

    method private assert_length len =
      match len.node with
      | EConstant (_, s) -> int_of_string s
      | _ -> failwith "impossible"

    method private is_arr_typ t =
      match t with
      | TQualified ([ s1 ], s2) -> s1 = "Eurydice" && String.sub s2 0 3 = "arr"
      | _ -> false

    (* This function recursively expands nested repeat expressions as initializer lists
       (EBufCreateL) as long as the innermost initial value is a zero, otherwise, it throws
       Not_found. For instance:
       - [[0; 2]; 2] --> { {0, 0}, {0, 0} }.
       - [[1; 2]; 2] --> error -- better code quality with a BufCreate expression which will give
         rise to a for-loop initializer

       We override this behavior when we're already underneath a visit_DGlobal -- here, we've already
       committed to an initializer list (and Charon will suitably "fold" repeat expressions
       automatically for us), so we might as well expand.
       
    *)
    method private expand_repeat under_global e =
      match e.node with
      | EApp
          ( { node = ETApp ({ node = EQualified lid; _ }, [ len ], _, [ _ ]); _ },
            [ ({ node = EConstant (_, "0"); _ } as init) ] )
        when lid = Builtin.array_repeat.name ->
          (* [0; n] -> ok *)
          with_type e.typ @@ EBufCreateL (Stack, List.init (self#assert_length len) (fun _ -> init))
      | EApp
          ( { node = ETApp ({ node = EQualified lid; _ }, [ len ], _, [ _ ]); _ },
            [ ({ node = EConstant _; _ } as init) ] )
        when lid = Builtin.array_repeat.name && under_global ->
          (* [c; n] -> get translated when we are under DGlobal *)
          with_type e.typ @@ EBufCreate (Stack, init, Krml.Helpers.mk_sizet (self#assert_length len))
      | EApp ({ node = ETApp ({ node = EQualified lid; _ }, [ len ], _, [ _ ]); _ }, [ init ])
        when lid = Builtin.array_repeat.name ->
          (* [e; n] -> ok if e ok -- n is a constant here Rust has no VLAs *)
          let init = self#expand_repeat under_global init in
          with_type e.typ @@ EBufCreateL (Stack, List.init (self#assert_length len) (fun _ -> init))
      | EFlat [ (lido, e1) ] when lido = Some "data" && self#is_arr_typ e.typ ->
          (* { .data = e } -> ok if e ok *)
          let e1 = self#expand_repeat under_global e1 in
          with_type e.typ (EFlat [ lido, e1 ])
      | EBufCreateL (l, es) when under_global ->
          (* { e1, e2, ... en } -> get recursively expanded when are under DGlobal *)
          with_type e.typ @@ EBufCreateL (l, List.map (self#expand_repeat true) es)
      | _ ->
          if under_global then
            e
          else
            raise Not_found

    method! visit_DGlobal _env flags name n t e1 = super#visit_DGlobal true flags name n t e1

    method! visit_ELet ((under_global, _) as env) b e1 e2 =
      match e1.node with
      (* Nothing special here for EBufCreateL otherwise it breaks the invariant expected by
         remove_implicit_array_copies *)
      | EApp ({ node = ETApp ({ node = EQualified lid; _ }, [ len ], _, [ _ ]); _ }, [ init ])
        when lid = Builtin.array_repeat.name ->
          begin try
            (* Case 1 (only zeroes). *)
            let r = ELet (b, (self#expand_repeat under_global) e1, self#visit_expr env e2) in
            r
          with Not_found -> (
            match init.node with
            | EConstant _ ->
                (* Case 2. *)
                let e1 =
                  with_type e1.typ
                    (EBufCreate (Stack, init, Krml.Helpers.mk_sizet (self#assert_length len)))
                in
                ELet (b, e1, self#visit_expr env e2)
            | _ ->
                (* Case 3. *)

                (* let b = [ init; len ] *)
                let module H = Krml.Helpers in
                let len = self#visit_expr env len in
                let init = self#visit_expr env init in
                (* let b; *)
                ELet
                  ( b,
                    H.any,
                    (* let _ = *)
                    with_type e2.typ
                      (ELet
                         ( H.sequence_binding (),
                           (* for *)
                           H.with_unit
                             (EFor
                                ( Krml.Helpers.fresh_binder ~mut:true "i" H.usize,
                                  H.zero_usize (* i = 0 *),
                                  H.mk_lt_usize (Krml.DeBruijn.lift 2 len) (* i < len *),
                                  H.mk_incr_usize (* i++ *),
                                  let i = with_type H.usize (EBound 0) in
                                  let b = with_type b.typ (EBound 1) in
                                  let b_i =
                                    with_type (H.assert_tbuf_or_tarray b.typ) (EBufRead (b, i))
                                  in
                                  (* b[i] := init *)
                                  H.with_unit (EAssign (b_i, Krml.DeBruijn.lift 2 init)) )),
                           (* e2 *)
                           Krml.DeBruijn.lift 1 (self#visit_expr env e2) )) ))
          end
      | _ -> super#visit_ELet env b e1 e2
  end

let remove_array_from_fn files =
  let defs =
    Krml.Helpers.build_map files (fun tbl d ->
        match d with
        | DFunction (_, _, _, _, _, name, _, body) -> Hashtbl.add tbl name body
        | _ -> ())
  in
  begin
    object
      inherit [_] map as super

      method! visit_DFunction _ cc flags n_cgs n t name bs e =
        assert (n_cgs = 0 && n = 0);
        Hashtbl.add defs name e;
        super#visit_DFunction () cc flags n_cgs n t name bs e

      method! visit_EApp env e es =
        let e' = AstOfLlbc.re_polymorphize e in
        match e'.node with
        | ETApp
            ( { node = EQualified ([ "core"; "array" ], "from_fn"); _ },
              [ len ],
              ([ call_mut ] | [ call_mut; _ ]),
              [ t_elements; _t_captured_state ] ) ->
            L.log "Cleanup2" "%a %a" ptyp t_elements ptyp t_elements;
            (* By translating array into struct, we return a struct of array for [from_fn] here *)
            let state = Krml.KList.one es in
            let t_struct, _ = Krml.Helpers.flatten_arrow e.typ in
            let t_element, _ = Krml.Helpers.flatten_arrow call_mut.typ in
            let t_array =
              match len.node with
              | EConstant c -> TArray (t_element, c)
              | _ -> assert false
            in
            let x, dst_struct = H.mk_binding ~mut:true "arr_struct" t_struct in
            let dst = with_type t_array (EField (dst_struct, "data")) in
            let bindx = x, with_type t_struct EAny in
            let t_dst = H.assert_tbuf_or_tarray t_array in
            let for_assign =
              let lift1 = Krml.DeBruijn.lift 1 in
              with_type TUnit
                (EFor
                   ( Krml.Helpers.fresh_binder ~mut:true "i" H.usize,
                     H.zero_usize (* i: size_t = 0 *),
                     H.mk_lt_usize (Krml.DeBruijn.lift 1 len) (* i < len *),
                     H.mk_incr_usize (* i++ *),
                     let i = with_type H.usize (EBound 0) in
                     Krml.Helpers.with_unit
                       (EBufWrite
                          ( lift1 dst,
                            i,
                            with_type t_dst
                              (EApp
                                 ( call_mut,
                                   [
                                     with_type (TBuf (state.typ, false)) (EAddrOf (lift1 state));
                                     with_type (TInt SizeT) (EBound 0);
                                   ] )) )) ))
            in
            (H.nest [ bindx ] t_struct (with_type t_struct (ESequence [ for_assign; dst_struct ])))
              .node
        | ETApp
            ( { node = EQualified ("core" :: "array" :: _, "map"); _ },
              [ len ],
              ([ call_mut ] | [ call_mut; _ ]),
              ts ) ->
            let t_src, t_dst =
              match ts with
              | [ t_src; t_state; t_dst ] ->
                  assert (t_state = TUnit);
                  L.log "Cleanup2" "found array map from %a to %a" ptyp t_src ptyp t_dst;
                  t_src, t_dst
              | _ ->
                  failwith "TODO: unknown map closure shape; is it an array outparam? (see above)"
            in
            let e_src, e_state =
              match es with
              | [ e_src; e_state ] -> e_src, e_state
              | _ -> failwith "unknown shape of arguments to array map"
            in
            let len_c =
              match len.node with
              | EConstant c -> c
              | _ -> failwith "unable to get the const length for array map"
            in
            let lift1 = Krml.DeBruijn.lift 1 in
            let e_state = with_type (TBuf (e_state.typ, false)) (EAddrOf (lift1 e_state)) in
            let e_src = with_type (TArray (t_src, len_c)) (EField (e_src, "data")) in
            let t_dst_str, _ = Krml.Helpers.flatten_arrow e.typ in
            let t_dst_arr = TArray (t_dst, len_c) in
            let x, dst_struct = H.mk_binding ~mut:true "arr_mapped_str" t_dst_str in
            let e_dst = with_type t_dst_arr (EField (dst_struct, "data")) in
            let bindx = x, with_type t_dst_str EAny in
            let for_assign =
              with_type TUnit
                (EFor
                   ( Krml.Helpers.fresh_binder ~mut:true "i" H.usize,
                     H.zero_usize (* i = 0 *),
                     H.mk_lt_usize (Krml.DeBruijn.lift 1 len) (* i < len *),
                     H.mk_incr_usize (* i++ *),
                     let i = with_type H.usize (EBound 0) in
                     let e_src_i = with_type t_src (EBufRead (lift1 e_src, i)) in
                     Krml.Helpers.with_unit
                       (EBufWrite
                          ( lift1 e_dst,
                            i,
                            with_type t_dst (EApp (call_mut, [ lift1 e_state; e_src_i ])) )) ))
            in
            (H.nest [ bindx ] t_dst_str
               (with_type t_dst_str (ESequence [ for_assign; dst_struct ])))
              .node
        | _ -> super#visit_EApp env e es
    end
  end
    #visit_files
    () files

let remove_trivial_into =
  object (self)
    inherit [_] map as _super

    method! visit_EApp env e es =
      let e = self#visit_expr_w () e in
      let es = List.map (self#visit_expr env) es in
      match (AstOfLlbc.re_polymorphize e).node, es with
      | ( ETApp ({ node = EQualified ([ "core"; "convert"; _ ], "into"); _ }, [], _, [ t1; t2 ]),
          [ e1 ] )
        when t1 = t2 -> e1.node
      | ( ETApp
            ( { node = EQualified ([ "core"; "convert"; _ ], "into"); _ },
              [],
              _,
              [ TInt _; (TInt _ as t2) ] ),
          [ e1 ] ) -> ECast (e1, t2)
      | _ -> EApp (e, es)
  end

let remove_trivial_ite =
  object (self)
    inherit [_] map as super

    method! visit_EIfThenElse (((), _) as env) e1 e2 e3 =
      match e1.node with
      | EApp
          ( { node = EOp (Eq, _); _ },
            [ { node = EConstant (w1, c1); _ }; { node = EConstant (w2, c2); _ } ] )
        when w1 = w2 ->
          if int_of_string c1 = int_of_string c2 then
            (self#visit_expr env e2).node
          else
            (self#visit_expr env e3).node
      | EBool true -> (self#visit_expr env e2).node
      | EBool false -> (self#visit_expr env e3).node
      | _ -> super#visit_EIfThenElse env e1 e2 e3

    method! visit_ESwitch env scrut branches =
      let const_eq (w1, s1) (w2, s2) = w1 = w2 && int_of_string s1 = int_of_string s2 in
      let fits s (w' : K.width) =
        let s = Z.of_string s in
        match w' with
        | UInt8 -> Z.leq s (Z.of_string "0xff")
        | UInt16 -> Z.leq s (Z.of_string "0xffff")
        | UInt32 -> Z.leq s (Z.of_string "0xffffffff")
        | UInt64 -> Z.leq s (Z.of_string "0xffffffffffffffff")
        | _ -> false (* conservative decision *)
      in
      let normalize = function
        | ECast ({ node = EConstant (_, s); _ }, TInt w') when fits s w' -> EConstant (w', s)
        | c -> c
      in
      match normalize scrut.node with
      | EConstant c ->
          begin match
            List.find_opt
              (function
                | SConstant c', _ -> const_eq c c'
                | _ -> false)
              branches
          with
          | Some (_, b) -> (self#visit_expr env b).node
          | None ->
              begin match List.find_opt (fun (sv, _) -> sv = SWild) branches with
              | Some (_, b) -> (self#visit_expr env b).node
              | None ->
                  assert (snd env = TUnit);
                  EUnit
              end
          end
      | _ -> super#visit_ESwitch env scrut branches
  end

let mk_sequence_node = function
  | [] -> EUnit
  | [ e ] -> e.node
  | es -> ESequence es

(* Recover assertions that were split by earlier cleanup passes. In particular,
   an assertion followed by an early non-unit return can end up shaped like:

     (if cond then return e else ()); abort

   or the same pattern with the branches swapped. Rebuild this as:

     Eurydice.assert(cond); return e

   The non-unit return guard keeps this from treating explicit panic paths in
   unit-returning code as assertions.
*)
let recover_asserts_before_abort =
  let static_assert cond msg =
    with_type TUnit
      (EApp
         ( Builtin.static_assert_ref,
           [ cond; with_type Krml.Checker.c_string (EString (Option.value ~default:"" msg)) ] ))
  in
  let rec ends_with_nonunit_return e =
    match e.node with
    | EReturn e -> e.typ <> TUnit
    | ELet (_, _, e) -> ends_with_nonunit_return e
    | ESequence es -> List.length es > 0 && ends_with_nonunit_return (Krml.KList.last es)
    | _ -> false
  in
  let rec rewrite_before_abort abort e =
    match e.node with
    | EIfThenElse (cond, e_then, { node = EUnit; _ }) when ends_with_nonunit_return e_then ->
        Some { e with node = ESequence [ static_assert cond abort; e_then ] }
    | EIfThenElse (cond, { node = EUnit; _ }, e_else) when ends_with_nonunit_return e_else ->
        Some { e with node = ESequence [ static_assert (Krml.Helpers.mk_not cond) abort; e_else ] }
    | EIfThenElse (cond, e_then, e_else) -> (
        match rewrite_before_abort abort e_then, rewrite_before_abort abort e_else with
        | None, None -> None
        | e_then', e_else' ->
            Some
              {
                e with
                node =
                  EIfThenElse
                    ( cond,
                      Option.value ~default:e_then e_then',
                      Option.value ~default:e_else e_else' );
              })
    | ELet (b, e1, e2) ->
        Option.map (fun e2 -> { e with node = ELet (b, e1, e2) }) (rewrite_before_abort abort e2)
    | ESequence es -> (
        match List.rev es with
        | [] -> None
        | e_last :: rest ->
            Option.map
              (fun e_last -> { e with node = ESequence (List.rev (e_last :: rest)) })
              (rewrite_before_abort abort e_last))
    | _ -> None
  in
  object (self)
    inherit [_] map

    method! visit_ESequence (((), _) as env) es =
      let es = List.map (self#visit_expr env) es in
      match List.rev es with
      | ({ node = EAbort (_, msg); _ } as abort) :: previous :: rest -> (
          match rewrite_before_abort msg previous with
          | Some previous ->
              (* A nested rewrite need not cover every outer branch. Keep the original abort
                 until the terminal-code pass proves that the rewritten prefix cannot fall through. *)
              mk_sequence_node (List.rev (previous :: rest) @ [ abort ])
          | None -> ESequence es)
      | _ -> ESequence es
  end

(* Takes the prefix of the list until (and including) the first element that
   verifies the predicate. If there are none, this keeps the whole list. *)
let rec take_through pred = function
  | [] -> []
  | e :: es ->
      if pred e then
        [ e ]
      else
        e :: take_through pred es

(* If a `match` gets simplified, we can end up with code like `foo(); return;
   bar()`. This removes the unreachable `bar()`. *)
let remove_unreachable_after_terminal =
  let rec definitely_terminal e =
    match e.node with
    | EReturn _ | EAbort _ -> true
    | ELet (_, _, e) -> definitely_terminal e
    | ESequence es -> List.length es > 0 && definitely_terminal (Krml.KList.last es)
    | _ -> false
  in

  object (self)
    inherit [_] map

    method! visit_ESequence (((), _) as env) es =
      let es = List.map (self#visit_expr env) es in
      mk_sequence_node (take_through definitely_terminal es)
  end

let contains_array t =
  begin
    object (_self)
      inherit [_] reduce as _super
      method zero = false
      method plus = ( || )
      method! visit_TBuf _ _ _ = false
      method! visit_TArray _ _ _ = true
      method! visit_TCgArray _ _ _ = true
    end
  end
    #visit_expr_w
    () t

let must_explode e =
  (* Note that this visits the whole type (including the type of fields) *)
  contains_array e && not (is_suitable_array_initializer e.node)

let remove_literals tbl =
  object (_self)
    inherit [_] map as super_map
    inherit! Krml.Structs.remove_literals tbl as super_krml

    method! visit_ELet env b e1 e2 =
      if must_explode e1 then
        super_krml#visit_ELet env b e1 e2
      else
        super_map#visit_ELet env b e1 e2

    method! visit_EFlat (((), t) as env) fields =
      if must_explode (with_type t (EFlat fields)) then
        super_krml#visit_EFlat env fields
      else
        super_map#visit_EFlat env fields

    method! visit_DGlobal _env flags name n t body =
      (* No point: can't have let-bindings in globals *)
      DGlobal (flags, name, n, t, body)
  end

let remove_literals files =
  (remove_literals (Krml.Structs.build_remove_literals_map files))#visit_files () files

let build_macros (macros : Krml.Idents.LidSet.t ref) =
  object (_self)
    inherit [_] map as super

    method! visit_DGlobal env flags name n t body =
      (if List.mem Krml.Common.Macro flags then
         macros := Krml.Idents.LidSet.(union !macros (singleton name)));
      super#visit_DGlobal env flags name n t body
  end

let build_macros files =
  let map = ref Krml.Idents.LidSet.empty in
  let files = (build_macros map)#visit_files () files in
  files, !map

let rec ends_with pred e =
  match e.node with
  | EIfThenElse (_, e1, e2) -> ends_with pred e1 && ends_with pred e2
  | EMatch (_, _, es) -> List.for_all (fun (_, _, e) -> ends_with pred e) es
  | ELet (_, _, e) -> ends_with pred e
  | ESequence es -> ends_with pred (Krml.KList.last es)
  | _ -> pred e

let ends_with_continue =
  ends_with (fun n ->
      match n.node with
      | EContinue -> true
      | _ -> false)

let ends_with_return =
  ends_with (fun n ->
      match n.node with
      | EReturn _ -> true
      | _ -> false)

let width_of_int_name name : width =
  match name with
  | "<i8>" -> Int8
  | "<i16>" -> Int16
  | "<i32>" -> Int32
  | "<i64>" -> Int64
  | "<u8>" -> UInt8
  | "<u16>" -> UInt16
  | "<u32>" -> UInt32
  | "<u64>" -> UInt64
  | "<usize>" -> SizeT
  | _ -> invalid_arg name

let type_of_int_name name = TInt (width_of_int_name name)
let node_of_with_type e' = e'.node
let typ_of_with_type e' = e'.typ

let rest_of_let' e_let =
  match e_let with
  | ELet (_, _, e_rest) -> e_rest
  | _ -> assert false

let rest_of_let e_let' = e_let' |> node_of_with_type |> rest_of_let'

let body_of_while' e_while =
  match e_while with
  | EWhile (_, e_body) -> e_body
  | _ -> assert false

let body_of_while e_while' = e_while' |> node_of_with_type |> body_of_while'

let binder_of_let e_let =
  match e_let with
  | ELet (b, _, _) -> b
  | _ -> assert false

let typ_of_let e_let = e_let |> node_of_with_type |> binder_of_let |> typ_of_with_type

let resugar_loops =
  object(self)
  inherit [_] map as super

  method! visit_expr ((), _ as env) e =
    let open Krml.Helpers in
    let step_by = match e with
      (* Monomorphized Iterator::step_by keeps the range in its name, and the loop's
         option test and payload extraction are separate matches. *)
      | [%cremepat {|
        let iter = core::iter::traits::collect::?::into_iter::?iter_name(
          core::iter::traits::iterator::Iterator::step_by::?range_name(
            { start: ?e_start, end: ?e_end }, ?e_increment));
        while true {
          let x = core::iter::adapters::step_by::?::next::?next_name(&iter);
          match x { None -> break, Some ? -> ?e_unit };
          (let i = match x { Some ? -> ?e_i }; ?e_body)
        };
        ?rest..
      |}]
        when Krml.KString.starts_with iter_name "<core::iter::adapters::step_by::StepBy::"
             && Krml.KString.starts_with range_name "<core::ops::range::Range::"
             && range_name = next_name && e_unit.node = EUnit && e_i.node = EBound 0 ->
        let t1 = e_start.typ in
        let e_some_i = with_type (Builtin.mk_option t1)
          (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst eunit 1
          (Krml.DeBruijn.subst e_some_i 1 e_body) in
        Some (t1, e_start, e_end, e_increment, [e_body], rest)

      | [%cremepat {|
        let iter = core::iter::traits::collect::?::into_iter::?iter_name(
          core::iter::traits::iterator::Iterator::step_by::?range_name(
            { start: ?e_start, end: ?e_end }, ?e_increment));
        while true {
          let x = core::iter::adapters::step_by::?::next::?next_name(&iter);
          match x { None -> break, Some ? -> ?e_unit };
          (let i = match x { Some ? -> ?e_i }; ?e_body)
        }
      |}]
        when Krml.KString.starts_with iter_name "<core::iter::adapters::step_by::StepBy::"
             && Krml.KString.starts_with range_name "<core::ops::range::Range::"
             && range_name = next_name && e_unit.node = EUnit && e_i.node = EBound 0 ->
        let t1 = e_start.typ in
        let e_some_i = with_type (Builtin.mk_option t1)
          (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst eunit 1
          (Krml.DeBruijn.subst e_some_i 1 e_body) in
        Some (t1, e_start, e_end, e_increment, [e_body], [])

      | [%cremepat {|
        let iter = core::iter::traits::collect::?::into_iter::?iter_name(
          core::iter::traits::iterator::Iterator::step_by::?range_name(
            { start: ?e_start, end: ?e_end }, ?e_increment));
        while true {
          match (core::iter::adapters::step_by::?::next::?next_name(&iter)) {
            None -> break, Some ? -> ?e_body
          }
        };
        ?rest..
      |}]
        when Krml.KString.starts_with iter_name "<core::iter::adapters::step_by::StepBy::"
             && Krml.KString.starts_with range_name "<core::ops::range::Range::"
             && range_name = next_name ->
        Some (e_start.typ, e_start, e_end, e_increment, [e_body], rest)

      | [%cremepat {|
        let iter = core::iter::traits::collect::?::into_iter::?iter_name(
          core::iter::traits::iterator::Iterator::step_by::?range_name(
            { start: ?e_start, end: ?e_end }, ?e_increment));
        while true {
          match (core::iter::adapters::step_by::?::next::?next_name(&iter)) {
            None -> break, Some ? -> ?e_body
          }
        }
      |}]
        when Krml.KString.starts_with iter_name "<core::iter::adapters::step_by::StepBy::"
             && Krml.KString.starts_with range_name "<core::ops::range::Range::"
             && range_name = next_name ->
        Some (e_start.typ, e_start, e_end, e_increment, [e_body], [])

      (* Non-terminal position (step-by for-loop) *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          let x = core::iter::adapters::step_by::?::next<?, ?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          }
        };
        ?rest..
      |}] -> 
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst e_some_i 0 e_body in
        Some (t1, e_start, e_end, e_increment, [e_body], rest)

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          let x = core::iter::adapters::step_by::?::next<?, ?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        };
        ?rest..
      |}] -> 
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = List.map (Krml.DeBruijn.subst e_some_i 0) (e_body :: loop_rest) in
        Some (t1, e_start, e_end, e_increment, e_body, rest)

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          match (core::iter::adapters::step_by::?::next<?, ?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          }
        };
        ?rest..
      |}] -> Some (t1, e_start, e_end, e_increment, [e_body], rest)

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          match (core::iter::adapters::step_by::?::next<?, ?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        };
        ?rest..
      |}] -> Some (t1, e_start, e_end, e_increment, e_body :: loop_rest, rest)

      (* Terminal position (step-by for-loop) *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          let x = core::iter::adapters::step_by::?::next<?, ?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          }
        }
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst e_some_i 0 e_body in
        Some (t1, e_start, e_end, e_increment, [e_body], [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          let x = core::iter::adapters::step_by::?::next<?, ?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        }
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = List.map (Krml.DeBruijn.subst e_some_i 0) (e_body :: loop_rest) in
        Some (t1, e_start, e_end, e_increment, e_body, [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          match (core::iter::adapters::step_by::?::next<?, ?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          }
        }
      |}] -> Some (t1, e_start, e_end, e_increment, [e_body], [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter<
            core::iter::adapters::step_by::StepBy<core::ops::range::Range<?..>>,
            ?..
          >(core::iter::range::?::step_by<?..>(
            { start: ?e_start, end: ?e_end },
            ?e_increment
          ));
        while true {
          match (core::iter::adapters::step_by::?::next<?, ?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        }
      |}] -> Some (t1, e_start, e_end, e_increment, e_body :: loop_rest, [])

      | _ -> None
    in

    let range_iter = match e with
      (* Terminal position (regular range for-loop) *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?..>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          let x = core::iter::range::?::next<?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          }
        }
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst e_some_i 0 e_body in
        Some (t1, e_start, e_end, [e_body], [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?..>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          let x = core::iter::range::?::next<?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        }
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = List.map (Krml.DeBruijn.subst e_some_i 0) (e_body :: loop_rest) in
        Some (t1, e_start, e_end, e_body, [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?..>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          match (core::iter::range::?::next<?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          }
        }
      |}] -> Some (t1, e_start, e_end, [e_body], [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?..>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          match (core::iter::range::?::next<?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        }
      |}] -> Some (t1, e_start, e_end, e_body :: loop_rest, [])

      (* Non-terminal position (regular range for-loop) *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          let x = core::iter::range::?::next<?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          }
        };
        ?rest..
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst e_some_i 0 e_body in
        Some (t1, e_start, e_end, [e_body], rest)

      (* Non-terminal position (regular range for-loop) *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          let x = core::iter::range::?::next<?t1>(&iter);
          match x {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        };
        ?rest..
      |}] ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = List.map (Krml.DeBruijn.subst e_some_i 0) (e_body :: loop_rest) in
        Some (t1, e_start, e_end, e_body, rest)

      (* Special variant that appears in external crates -- TODO: do we need variants of all other
         patterns? *)
      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          let x = core::iter::range::?::next<?t1>(&iter);
          match x {
            None -> ?e2,
            Some ? -> ?e_body
          };
          abort
        }
      |}] when ends_with_return e2 && ends_with_continue e_body
      (* && x does not appear in e2 *) ->
        let e_some_i = with_type (Builtin.mk_option t1) (ECons ("Some", [with_type t1 (EBound 0)])) in
        let e_body = Krml.DeBruijn.subst e_some_i 0 e_body in
        Some (t1, e_start, e_end, [e_body], [])

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          match (core::iter::range::?::next<?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          }
        };
        ?rest..
      |}] -> Some (t1, e_start, e_end, [e_body], rest)

      | [%cremepat {|
        let iter =
          core::iter::traits::collect::?::into_iter
            <core::ops::range::Range<?>, ?..>
            ({ start: ?e_start, end: ?e_end });
        while true {
          match (core::iter::range::?::next<?t1>(&iter)) {
            None -> break,
            Some ? -> ?e_body
          };
          ?loop_rest..
        };
        ?rest..
      |}] -> Some (t1, e_start, e_end, e_body :: loop_rest, rest)
      
      | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        let x = core::iter::range::?::next::?t1_name(&iter);
        match x {
          None -> break,
          Some ? -> ?e_body
        }
      }
    |}] when Krml.KString.starts_with range_name "<core::ops::range::Range::" ->
      let w = width_of_int_name t1_name in
      let t1 = TInt w in
      let t_op = e |> rest_of_let |> body_of_while |> typ_of_let in 
      let e_some_i = with_type t_op (ECons ("Some", [with_type t1 (EBound 0)])) in
      let e_body_sub = Krml.DeBruijn.subst e_some_i 0 e_body in 
      Some (t1, e_start, e_end, [e_body_sub], [])

    | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        let x = core::iter::range::?::next::?t1_name(&iter);
        match x {
          None -> break,
          Some ? -> ?e_unit
        };
        (let i = match x {
           Some ? -> ?e_i
         };
         ?e_body)
      }
    |}]
      when Krml.KString.starts_with range_name "<core::ops::range::Range::"
           && e_unit.node = EUnit && e_i.node = EBound 0 ->
      let t1 = type_of_int_name t1_name in
      let e_some_i =
        with_type (Builtin.mk_option t1) (ECons ("Some", [ with_type t1 (EBound 0) ]))
      in
      (* Keep the new for-loop's `i` binder, but remove the temporary option and iterator. *)
      let e_body =
        Krml.DeBruijn.subst eunit 1 (Krml.DeBruijn.subst e_some_i 1 e_body)
      in
      Some (t1, e_start, e_end, [ e_body ], [])

      | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        match (core::iter::range::?::next::?t1_name(&iter)) {
          None -> break,
          Some ? -> ?e_body
        }
      }
    |}] when Krml.KString.starts_with range_name "<core::ops::range::Range::" ->
      let w = width_of_int_name t1_name in
      let t1 = TInt w in
      Some (t1, e_start, e_end, [e_body], [])

      (* Non-terminal position (regular range for-loop) *)
    | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        let x = core::iter::range::?::next::?t1_name(&iter);
        match x {
          None -> break,
          Some ? -> ?e_body
        }
      };
      ?rest..
    |}] when Krml.KString.starts_with range_name "<core::ops::range::Range::"->
      let open Krml.Helpers in
      let w = width_of_int_name t1_name in
      let t1 = TInt w in
      let t_op = e |> rest_of_let |> body_of_while |> typ_of_let in
      let e_some_i = with_type t_op (ECons ("Some", [with_type t1 (EBound 0)])) in
      let e_body_sub = Krml.DeBruijn.subst e_some_i 0 e_body in
      let rest_sub = List.map (fun e -> (Krml.DeBruijn.subst eunit 0 e)) rest in
      Some (t1, e_start, e_end, [e_body_sub], rest_sub)

    | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        let x = core::iter::range::?::next::?t1_name(&iter);
        match x {
          None -> break,
          Some ? -> ?e_unit
        };
        (let i = match x {
           Some ? -> ?e_i
         };
         ?e_body)
      };
      ?rest..
    |}]
      when Krml.KString.starts_with range_name "<core::ops::range::Range::"
           && e_unit.node = EUnit && e_i.node = EBound 0 ->
      let t1 = type_of_int_name t1_name in
      let e_some_i =
        with_type (Builtin.mk_option t1) (ECons ("Some", [ with_type t1 (EBound 0) ]))
      in
      (* Keep the new for-loop's `i` binder, but remove the temporary option and iterator. *)
      let e_body =
        Krml.DeBruijn.subst eunit 1 (Krml.DeBruijn.subst e_some_i 1 e_body)
      in
      Some (t1, e_start, e_end, [ e_body ], rest)

    (* Special variant that appears in external crates -- TODO: do we need variants of all other
       patterns? *)
    | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        let x = core::iter::range::?::next::?t1_name(&iter);
        match x {
          None -> ?e_rest,
          Some ? -> ?e_body
        };
        abort
      }
    |}] when Krml.KString.starts_with range_name "<core::ops::range::Range::" && ends_with_return e_rest && ends_with_continue e_body
    (* && x does not appear in e2 *) ->
      let open Krml.Helpers in
      let w = width_of_int_name t1_name in
      let t1 = TInt w in
      let t_op = e |> rest_of_let |> body_of_while |> typ_of_let in
      let e_some_i = with_type t_op (ECons ("Some", [with_type t1 (EBound 0)])) in
      let e_body_sub = Krml.DeBruijn.subst e_some_i 0 e_body in
      let e_rest_sub = Krml.DeBruijn.(subst eunit 0 (subst eunit 0 e_rest)) in
      Some (t1, e_start, e_end, [e_body_sub], [e_rest_sub])

    | [%cremepat {|
      let iter =
        core::iter::traits::collect::?::into_iter::?range_name
          ({ start: ?e_start, end: ?e_end });
      while true {
        match (core::iter::range::?::next::?t1_name(&iter)) {
          None -> break,
          Some ? -> ?e_body
        }
      };
      ?rest..
    |}] when Krml.KString.starts_with range_name "<core::ops::range::Range::" ->
      let open Krml.Helpers in
      let w = width_of_int_name t1_name in
      let t1 = TInt w in
      let rest_sub = List.map (fun e -> (Krml.DeBruijn.subst eunit 0 e)) rest in
      Some (t1, e_start, e_end, [e_body], rest_sub)

      | _ -> None
    in

    match step_by with
    | Some (t1, e_start, e_end, e_increment, e_body, rest) -> 
      let w = match t1 with TInt w -> w | _ -> assert false in
      with_type e.typ @@
        ESequence (
          with_type TUnit (EFor (
            fresh_binder ~mut:true "i" t1,
            e_start,
            mk_lt w (Krml.DeBruijn.lift 1 e_end),
            (* XXX seems like the increment is always size_t here ?! *)
            mk_incr_e w (with_type t1 (ECast (e_increment, t1))),
            with_type TUnit (ESequence (
              List.map (self#visit_expr env) e_body
            ))
          )) :: List.map (fun e -> self#visit_expr env (Krml.DeBruijn.subst eunit 0 e)) rest
      )
    | None -> begin match range_iter with
      | Some (t1, e_start, e_end, e_body, rest) -> 
        let w = match t1 with TInt w -> w | _ -> assert false in
        with_type e.typ @@ ESequence (
          with_type TUnit (EFor (
            fresh_binder ~mut:true "i" t1,
            e_start,
            mk_lt w (Krml.DeBruijn.lift 1 e_end),
            mk_incr w,
            with_type TUnit (ESequence (
              List.map (self#visit_expr env) e_body
            ))
          )) :: List.map (fun e -> self#visit_expr env (Krml.DeBruijn.subst eunit 0 e)) rest
        )
      | None -> super#visit_expr env e
    end

end
[@ocamlformat "disable"]

let improve_names files =
  let renamed = Hashtbl.create 41 in
  let allocated = Hashtbl.create 41 in
  object (_self)
    inherit [_] iter

    method! visit_DFunction _ _ _ _ _ _ ((m, n) as lid) _ _ =
      let trait_impl, m = List.partition (fun s -> s.[0] = '{') m in
      match trait_impl with
      | [ trait_impl ] ->
          let hash = Hashtbl.hash trait_impl in
          let n = Printf.sprintf "%s_%02x" n (hash land 0xFF) in
          Krml.Monomorphization.maybe_debug_hash hash
            (lazy PPrint.(string "trait impl:" ^/^ string trait_impl));
          let n = Krml.Idents.mk_fresh n (fun n -> Hashtbl.mem allocated (m, n)) in
          Hashtbl.add renamed lid ((m, n), trait_impl);
          Hashtbl.add allocated (m, n) ()
      | _ -> ()
  end
    #visit_files
    () files;
  (* Hashtbl.iter (fun k (v, _) -> *)
  (*   Krml.KPrint.bprintf "%a --> %a\n" plid k plid v *)
  (* ) renamed; *)
  (* TODO: are there other global maps like this whose lids need to be
     updated??? *)
  Krml.Options.static_header :=
    List.map
      (function
        | Krml.Bundle.Lid lid when Hashtbl.mem renamed lid ->
            Krml.Bundle.Lid (fst (Hashtbl.find renamed lid))
        | x -> x)
      !Krml.Options.static_header;
  let update_expr e =
    match e.node with
    | EQualified lid when Hashtbl.mem renamed lid ->
        { e with node = EQualified (fst (Hashtbl.find renamed lid)) }
    | _ -> e
  in
  let update_value _key value =
    match value with
    | name, cgs, ts, fn_ptrs ->
        let fn_ptrs = List.map update_expr fn_ptrs in
        Some (name, cgs, ts, fn_ptrs)
  in
  Hashtbl.filter_map_inplace update_value AstOfLlbc.lid_full_generic;
  Hashtbl.iter
    (fun from_lid (to_lid, _) ->
      if Krml.Idents.LidSet.mem from_lid !AstOfLlbc.public_function_roots then
        AstOfLlbc.public_function_roots :=
          Krml.Idents.LidSet.add to_lid !AstOfLlbc.public_function_roots)
    renamed;
  let lid_origins = Hashtbl.create 41 in
  Hashtbl.iter (fun from_lid (to_lid, _) -> Hashtbl.add lid_origins to_lid from_lid) renamed;
  let files =
    object (self)
      inherit [_] map

      method! visit_DFunction env cc flags n_cgs n t lid bs e =
        match Hashtbl.find_opt renamed lid with
        | Some (lid, trait_impl) ->
            let comment = Krml.KPrint.bsprintf "This function found in impl %s" trait_impl in
            DFunction
              (cc, flags @ [ Comment comment ], n_cgs, n, t, lid, bs, self#visit_expr_w env e)
        | None -> DFunction (cc, flags, n_cgs, n, t, lid, bs, self#visit_expr_w env e)

      method! visit_EQualified _ lid =
        EQualified
          (match Hashtbl.find_opt renamed lid with
          | Some (lid, _) -> lid
          | None -> lid)
    end
      #visit_files
      () files
  in
  lid_origins, files

let recognize_asserts =
  object (_self)
    inherit [_] map as super

    method! visit_EIfThenElse (((), _) as env) e1 e2 e3 =
      match e1.typ, e2.node, e3.node with
      | TBool, EUnit, EAbort (_, msg) ->
          (* if e1 then () else abort msg -->  static_assert(e1, msg) *)
          EApp
            ( Builtin.static_assert_ref,
              [ e1; with_type Krml.Checker.c_string (EString (Option.value ~default:"" msg)) ] )
      | TBool, EAbort (_, msg), EUnit ->
          (* if not (e1) then abort msg else ()  -->  static_assert(e1, msg) *)
          EApp
            ( Builtin.static_assert_ref,
              [
                Krml.Helpers.mk_not e1;
                with_type Krml.Checker.c_string (EString (Option.value ~default:"" msg));
              ] )
      | _ -> super#visit_EIfThenElse env e1 e2 e3
  end

(* Reconstructing for-loops from while nodes introduced by c_for!. *)

class iter_counting =
  object
    (* The environment [i] has type [int]. *)
    inherit [_] iter

    (* The environment [i] keeps track of how many binders have been
       entered. It is incremented at each binder. *)
    method! extend i (_ : binder) = i + 1
  end

(* De Bruijn index i is found in expression e *)
let found i e =
  let exception Found in
  let find =
    object
      inherit iter_counting

      method! visit_EBound (i, _) j =
        if i = j then
          raise Found
    end
  in
  try
    find#visit_expr_w i e;
    false
  with Found -> true

let smallest =
  object
    inherit [_] reduce
    method zero = max_int
    method plus x y = min x y
    method visit_EBound _ i = i
  end

let rec find_terminal_incr i e =
  if e.typ <> TUnit && e.typ <> TAny then
    Krml.Warn.failwith "e_then has type: %a\n" ptyp e.typ;
  let ( let* ) = Option.bind in
  let hoist e = Krml.DeBruijn.subst_n e (List.init i (fun _ -> Krml.Helpers.eunit)) in
  match e.node with
  | ELet (b, e1, e2) ->
      let* e2, e_incr = find_terminal_incr (i + 1) e2 in
      Some ({ e with node = ELet (b, e1, e2) }, e_incr)
  | ESequence es ->
      let es, e_incr = Krml.KList.split_at_last es in
      let nearest = smallest#visit_expr_w () e_incr in
      if nearest < i then
        None
      else
        Some ({ e with node = ESequence es }, hoist e_incr)
  | _ ->
      let nearest = smallest#visit_expr_w () e in
      if nearest < i then
        None
      else
        Some (Krml.Helpers.eunit, hoist e)

let reconstruct_for_loops =
  let no_control_flow (e : expr) =
    match e.node with
    | EWhile _ | EFor _ | ELet _ | EFun _ | EIfThenElse _ | ESequence _ | EMatch _ | ESwitch _ ->
        false
    | _ -> true
  in

  object (self)
    inherit [_] map as super

    method! visit_ELet (((), _) as env) b e1 e2 =
      match e1.node, e1.typ, e2.node with
      (* t x = e1; while (true) { if (e_cond) { ...;  e_incr } else { break; } *)
      | ( _,
          _,
          EWhile
            ( { node = EBool true; _ },
              { node = EIfThenElse (e_cond, e_then, { node = EBreak; _ }); _ } ) ) ->
          begin match find_terminal_incr 0 e_then with
          | Some (e_then, e_incr) when no_control_flow e_incr ->
              let e_then = self#visit_expr env e_then in
              EFor (b, e1, e_cond, e_incr, e_then)
          | _ -> super#visit_ELet env b e1 e2
          end
      (* let t x = e1 in
         let _ = while (true) { if (e_cond) { e_then; e_incr } else { break; } in
         e2
         ~~~>
         let _ = for (t x = e1; e_cond; e_incr) { e_then } in
         e2 *)
      | ( _,
          _,
          ELet
            ( _,
              {
                node =
                  EWhile
                    ( { node = EBool true; _ },
                      { node = EIfThenElse (e_cond, e_then, { node = EBreak; _ }); _ } );
                _;
              },
              e2' ) )
        when not (found 1 e2') ->
          begin match find_terminal_incr 0 e_then with
          | Some (e_then, e_incr) when no_control_flow e_incr ->
              let e_then = self#visit_expr env e_then in
              let e2 = self#visit_expr env e2' in
              let shift1 = Krml.(DeBruijn.subst Helpers.eunit 0) in
              ELet
                ( Krml.Helpers.sequence_binding (),
                  with_type TUnit (EFor (b, e1, e_cond, e_incr, e_then)),
                  shift1 e2 )
          | _ -> super#visit_ELet env b e1 e2
          end
      | _ -> super#visit_ELet env b e1 e2

    method! visit_EWhile env e1 e2 =
      (* while (true) { if (e_cond) { e_then } else { break } } ~~>
         while (e_cond) { e_then } *)
      match e1.node, e2.node with
      | EBool true, EIfThenElse (e_cond, e_then, { node = EBreak; _ }) ->
          EWhile (e_cond, self#visit_expr env e_then)
      | _ -> super#visit_EWhile env e1 e2

    (*     method! visit_DFunction _ cc flags n_cgs n t name bs e = *)
    (*       Krml.KPrint.bprintf "for-loop reconstruction: visiting %a\n" plid name; *)
    (*       super#visit_DFunction () cc flags n_cgs n t name bs e *)
  end

let remove_assign_return =
  object (self)
    inherit [_] map as super

    method! visit_ESequence (((), _) as env) es =
      match List.rev es with
      | { node = EReturn { node = EBound i; _ }; typ = t; _ }
        :: { node = EAssign ({ node = EBound i'; _ }, e); _ }
        :: es
        when i = i' ->
          ESequence (List.rev (with_type t (EReturn e) :: List.map (self#visit_expr env) es))
      | { node = EBound i; _ } :: { node = EAssign ({ node = EBound i'; _ }, e); _ } :: es
        when i = i' -> ESequence (List.rev (e :: List.map (self#visit_expr env) es))
      | _ -> super#visit_ESequence env es
  end

let is_slice_receiver_name s =
  Str.string_match (Str.regexp {|\{\[.*\]\}|}) s 0
  || Str.string_match (Str.regexp {|\{@Slice<.*>\}|}) s 0

let bonus_cleanups =
  let module B = Builtin in
  object (self)
    inherit [_] map as super
    method! extend env b = b.node.name :: env

    method! visit_lident _ lid =
      match lid with
      | [ "core"; "slice"; "{[T]}" ], "len" -> B.slice_len
      | [ "core"; "slice"; "{[T]}" ], "copy_from_slice" -> B.slice_copy
      | [ "core"; "slice"; "{[T]}" ], "split_at" -> B.slice_split_at
      | [ "core"; "slice"; "{[T]}" ], "split_at_mut" -> B.slice_split_at_mut
      | _ -> lid

    (* { f = e; ... }.f ~~> e

     scheduled late because we need all the let-inlining *)
    method! visit_EField env e f =
      match e.node with
      | EFlat fields -> (List.assoc (Some f) fields).node
      | _ -> EField (self#visit_expr env e, f)

    method! visit_ELet ((bs, _) as env) b e1 e2 =
      match e1.node, e1.typ, e2.node with
      (* let x; x := e; return x  -->  x*)
      | ( EAny,
          _,
          ESequence [ { node = EAssign ({ node = EBound 0; _ }, e3); _ }; { node = EBound 0; _ } ] )
        -> Krml.(DeBruijn.subst Helpers.eunit 0 e3).node
      (* let uu; memcpy(uu, ..., src, ...); e2  -->  let copy_of_src; ... *)
      | ( EAny,
          TArray (_, (_, n)),
          ESequence
            [
              {
                node =
                  EBufBlit
                    ( { node = EBound src; _ },
                      { node = EConstant (_, "0"); _ },
                      { node = EBound 0; _ },
                      { node = EConstant (_, "0"); _ },
                      { node = EConstant (_, n'); _ } );
                _;
              };
              _;
            ] )
        when n = n' && Krml.Helpers.is_uu b.node.name ->
          super#visit_ELet env
            {
              b with
              node = { b.node with name = "copy_of_" ^ List.nth bs (src - 1) };
              meta = [ CommentBefore "Passing arrays by value in Rust generates a copy in C" ];
            }
            e1 e2
      (* let uu = f(e); y = uu; e2  -->  let y = f(e); e2 *)
      | ( EApp ({ node = EQualified _; _ }, es),
          _,
          ESequence [ { node = EAssign (e2, { node = EBound 0; _ }); _ }; e3 ] )
        when Krml.Helpers.is_uu b.node.name && List.for_all Krml.Helpers.is_readonly_c_expression es
        ->
          ESequence
            [
              with_type TUnit (EAssign (Krml.DeBruijn.subst Krml.Helpers.eunit 0 e2, e1));
              self#visit_expr env (Krml.DeBruijn.subst Krml.Helpers.eunit 0 e3);
            ]
      | _ -> super#visit_ELet env b e1 e2
  end

let cosmetic =
  object (_self)
    inherit [_] map as super

    method! visit_expr _ e =
      match AstOfLlbc.re_polymorphize e with
      | [%cremepat {| core::slice::?impl::copy_from_slice<?t>(?dst, ?src) |}]
        when is_slice_receiver_name impl ->
          let dst = super#visit_expr_w () dst in
          let src = super#visit_expr_w () src in
          let src_const = not !Options.no_const in
          let dst_ptr = with_type (TBuf (t, false)) (EField (dst, "ptr")) in
          let src_ptr = with_type (TBuf (t, src_const)) (EField (src, "ptr")) in
          let len = with_type (TInt SizeT) (EField (dst, "meta")) in
          H.with_unit (EBufBlit (src_ptr, H.zero_usize, dst_ptr, H.zero_usize, len))
      | [%cremepat {| core::slice::?impl::len<?>(Eurydice::array_to_slice_shared[#?n]<?>(?)) |}]
        when is_slice_receiver_name impl -> n
      | [%cremepat {| core::slice::?impl::len<?>(Eurydice::array_to_slice_mut[#?n]<?>(?)) |}]
        when is_slice_receiver_name impl -> n
      | [%cremepat {| core::slice::?impl::len<?>(?e) |}] when is_slice_receiver_name impl ->
          with_type (TInt SizeT) (EField (e, "meta"))
      | [%cremepat {| Eurydice::slice_index_mut<?t>(?s, ?i) |}] ->
          with_type e.typ
            (EBufRead (with_type (TBuf (t, false)) (EField (super#visit_expr_w () s, "ptr")), i))
      | [%cremepat {| Eurydice::slice_index_shared<?t>(?s, ?i) |}] ->
          with_type e.typ
            (EBufRead (with_type (TBuf (t, true)) (EField (super#visit_expr_w () s, "ptr")), i))
      | _ -> super#visit_expr ((), e.typ) e
  end

(** Give a borrowed sole unit parameter stable local storage before C erases the parameter. All
    borrows share one object; ordinary unit uses and the function's zero-argument ABI remain
    unchanged. Non-unit and multi-argument functions need no such adaptation. *)
let materialize_borrowed_unit_parameters files =
  let open Krml in
  let materialize body =
    let borrowed = ref false in
    let rewrite =
      object
        inherit DeBruijn.map_counting as super

        method! visit_EAddrOf ((depth, _) as env) operand =
          match operand.node with
          | EBound index when operand.typ = TUnit && index = depth + 1 ->
              borrowed := true;
              EAddrOf (with_type TUnit (EBound depth))
          | _ -> super#visit_EAddrOf env operand
      end
    in
    let rewritten = rewrite#visit_expr_w 0 (DeBruijn.lift 1 body) in
    if not !borrowed then
      body
    else
      let binder = Helpers.fresh_binder ~mut:true "unit_parameter" TUnit in
      let initial = Helpers.eunit in
      with_type body.typ (ELet (binder, initial, rewritten))
  in
  List.map
    (fun (name, decls) ->
      ( name,
        List.map
          (function
            | DFunction (cc, flags, n_cgs, n, ret, lid, [ arg ], body) when arg.typ = TUnit ->
                DFunction (cc, flags, n_cgs, n, ret, lid, [ arg ], materialize body)
            | decl -> decl)
          decls ))
    files

(* This is a potentially tricky phase because if it's too aggressive, it'll
   generate a copy -- for instance, f(&x[3]) is not the same as let tmp = x[3];
   f(&tmp). Such cases might be hidden behind macros! (Like
   Eurydice_slice_index.) *)
let check_addrof =
  object (self)
    inherit [_] map

    method! visit_EAddrOf ((), t) e =
      (* see https://en.cppreference.com/w/c/language/operator_member_access *)
      match e.node with
      | EQualified _ (* case 1 *) | EBufRead _ (* case 4 *) -> EAddrOf (self#visit_expr_w () e)
      | EApp ({ node = EQualified lid; _ }, _)
      | EApp ({ node = ETApp ({ node = EQualified lid; _ }, _, _, _); _ }, _)
        when lid = Builtin.slice_index_shared.name
             || lid = Builtin.slice_index_mut.name
             || Krml.KString.starts_with (snd lid) "op_Bang_Star__" (* case 4, case 3 *) ->
          EAddrOf e
      | _ ->
          (* Recursively do for the internal expression first *)
          let e = self#visit_expr_w () e in
          if Krml.Structs.will_be_lvalue e then
            EAddrOf e
          else
            let b = Krml.Helpers.fresh_binder ~mut:true "lvalue" e.typ in
            let b =
              {
                b with
                Krml.Ast.meta = [ CommentBefore "original Rust expression is not an lvalue in C" ];
              }
            in
            ELet (b, e, with_type t (EAddrOf (with_type e.typ (EBound 0))))
  end

(* Aeneas requires hoisting loop bodies into separate functions. *)
let is_inline_loop lid = Krml.KString.exists (snd lid) "inner_loop"

let return_becomes_break =
  object
    inherit [_] Krml.Ast.map as super
    method! visit_EReturn _ _ = EBreak
    method! visit_EFor _ _ _ _ = failwith "nested loop in a loop body"

    method! visit_EApp env e es =
      match e.node with
      | EQualified lid when is_inline_loop lid -> failwith "nested loop in a loop body"
      | _ -> super#visit_EApp env e es
  end

let inline_loops =
  object
    inherit [_] Krml.Ast.map

    method! visit_DFunction () cc flags n_cgs n t name binders body =
      if is_inline_loop name then
        DFunction
          ( cc,
            [ Krml.Common.MustInline; MustDisappear ] @ flags,
            n_cgs,
            n,
            t,
            name,
            binders,
            return_becomes_break#visit_expr_w () body )
      else
        DFunction (cc, flags, n_cgs, n, t, name, binders, body)
  end

(** A better version of hoist (than [Krml.Simplify.hoist]), also work for [DGlobal]. *)
let hoist =
  object
    inherit Krml.Simplify.hoist as super

    method! visit_files loc files =
      (* Karamel's hoist fills [field_types] while visiting [DType]
         declarations, then consults it when hoisting struct literals. Eurydice
         also hoists [DGlobal] initializers, so collect those field types before
         the normal traversal without changing declaration order. *)
      List.iter
        (fun (_, decls) ->
          List.iter
            (function
              | DType (name, _, _, _, Flat fields) ->
                  List.iter
                    (function
                      | Some f, (t, _) -> Hashtbl.replace field_types (name, f) t
                      | _ -> ())
                    fields
              | DType (name, _, _, _, Union fields) ->
                  (* Union initializers need the same array-field information as
                     struct initializers when KaRaMeL hoists their operands. *)
                  List.iter (fun (f, t) -> Hashtbl.replace field_types (name, f) t) fields
              | _ -> ())
            decls)
        files;
      super#visit_files loc files

    method! visit_DGlobal loc flags name n ret expr =
      let loc = Krml.Loc.(InTop name :: loc) in
      let lhs, expr = Krml.Simplify.maybe_hoist_initializer field_types loc ret expr in
      let expr = H.nest lhs ret expr in
      DGlobal (flags, name, n, ret, expr)
  end

(** Also fix for [DGlobal] as [hoist] above *)
let fixup_hoist =
  object
    inherit [_] map

    method! visit_DFunction _ cc flags n_cgs n ret name binders expr =
      DFunction (cc, flags, n_cgs, n, ret, name, binders, Krml.Simplify.fixup_return_pos expr)

    method! visit_DGlobal () flags name n ret expr =
      DGlobal (flags, name, n, ret, Krml.Simplify.fixup_return_pos expr)
  end

(** For any [DGlobal], if the expression has any locals remaining We should let them also be
    globals, so to make the overall expr valid.

    I.e., we make: [T VAL = let v1 : T1 = e1 in let v2 : T2 = e2 in ... let vN : TN = eN in e;]
    become:
    [T1 VAL_local_1 = e1; T2 VAL_local_2 = e2[v1/VAL_local_1]; ... TN VAL_local_N =
     eN[v1/VAL_local_1; v2/VAL_local_2; ...; vN-1/VAL_local_(N-1)]; T VAL = e;]

    Notably, the locals should be renamed to avoid potential naming conflicts. *)
let globalize_global_locals lid_origins files =
  let mapper = function
    | DGlobal (flags, name, n_cgs, ty, expr) ->
        let global_name = name in
        let rec decompose_expr id info_acc expr =
          match expr.node with
          | ELet (_, e1, e2) ->
              let name =
                let lst, name = name in
                lst, name ^ "$local$" ^ string_of_int id
              in
              (* Replace the variable with the new globalised name. *)
              let e2 = subst Krml.Ast.(with_type e1.typ (EQualified name)) 0 e2 in
              decompose_expr (id + 1) ((name, e1) :: info_acc) e2
          | _ -> List.rev info_acc, expr
        in
        let info, expr = decompose_expr 0 [] expr in
        (* Make the new globals private if possible -- with exception that
       if it is a non-private macro, then the involved new globals should not be private *)
        let module NameSet = Krml.Idents.LidSet in
        let no_priv_names =
          if List.mem Krml.Common.Macro flags && not (List.mem Krml.Common.Private flags) then
            object
              inherit [_] reduce
              method private zero = NameSet.empty
              method private plus = NameSet.union
              method! visit_EQualified _ name = NameSet.singleton name
            end
              #visit_expr_w () expr
          else
            NameSet.empty
        in
        let make_decl (local_name, expr) =
          DeclOrder.add_origin lid_origins ~from_lid:global_name ~to_lid:local_name;
          let flags =
            if NameSet.mem local_name no_priv_names then
              []
            else
              [ Krml.Common.Private ]
          in
          DGlobal (flags, local_name, n_cgs, expr.typ, expr)
        in
        List.map make_decl info @ [ DGlobal (flags, name, n_cgs, ty, expr) ]
    | decl -> [ decl ]
  in
  List.map (fun (name, decls) -> name, List.concat_map mapper decls) files

(** Retain the struct boundary around a function pointer. Eliminating that boundary turns a function
    returning the wrapper into a curried arrow, losing the returned pointer's arity. A forward
    declaration uses the datatype compiler's existing non-elimination policy. *)
let preserve_function_pointer_wrappers files =
  List.map
    (fun (name, decls) ->
      ( name,
        List.concat_map
          (function
            | DType (lid, flags, 0, 0, Flat [ (_, (TArrow _, _)) ]) as decl ->
                [ DType (lid, flags, 0, 0, Forward Krml.Common.FStruct); decl ]
            | decl -> [ decl ])
          decls ))
    files

(** Record union names before datatype lowering creates unions for Rust enum payloads. *)
let union_names files =
  object
    inherit [_] reduce
    method private zero = Krml.Idents.LidSet.empty
    method private plus = Krml.Idents.LidSet.union

    method! visit_DType _ lid _ _ _ definition =
      match definition with
      | Union _ -> Krml.Idents.LidSet.singleton lid
      | _ -> Krml.Idents.LidSet.empty
  end
    #visit_files
    () files

(** Erase unit fields only from original Rust unions that also have a non-unit member. Unit writes
    have no bytes to store; a fresh unit constructor may choose zeroed inactive storage. Unit reads
    preserve place evaluation without loading bytes. Borrowing an erased member is rejected instead
    of inventing a physical field or silently changing pointer identity. *)
let erase_unit_union_fields rust_unions files =
  let open Krml in
  let exception Unknown_storage in
  let definitions =
    Helpers.build_map files (fun map -> function
      | DType (lid, _, 0, 0, definition) -> Hashtbl.replace map lid definition
      | _ -> ())
  in
  (* Build the actual retained C aggregate shape. A scalar {0} nested inside a union of
     structs triggers GCC's missing-braces warning even though it zeroes the storage. *)
  let rec inactive_storage seen typ =
    let make node = with_type typ node in
    match typ with
    | TInt width -> make (EConstant (width, "0"))
    | TBool -> make (EBool false)
    | TBuf _ -> make EBufNull
    | TUnit -> Helpers.eunit
    | TArray (element, (_, count)) ->
        make
          (EBufCreateL
             ( Eternal,
               if count = "0" then
                 []
               else
                 [ inactive_storage seen element ] ))
    | TQualified lid when not (List.mem lid seen) ->
        begin match Hashtbl.find_opt definitions lid with
        | Some definition -> inactive_definition (lid :: seen) typ definition
        | None -> raise Unknown_storage
        end
    | TAnonymous definition -> inactive_definition seen typ definition
    | _ -> raise Unknown_storage
  and inactive_definition seen typ = function
    | Abbrev target -> { (inactive_storage seen target) with typ }
    | Flat fields ->
        with_type typ
          (EFlat (List.map (fun (name, (field, _)) -> name, inactive_storage seen field) fields))
    | Union fields ->
        begin match List.filter (fun (_, typ) -> typ <> TUnit) fields with
        | (name, field) :: _ -> with_type typ (EFlat [ Some name, inactive_storage seen field ])
        | _ -> raise Unknown_storage
        end
    | Enum ((tag, _) :: _) -> with_type typ (EEnum tag)
    | _ -> raise Unknown_storage
  in
  let fields =
    Helpers.build_map files (fun map -> function
      | DType (lid, _, 0, 0, Union fields) when Idents.LidSet.mem lid rust_unions ->
          let units, stored = List.partition (fun (_, typ) -> typ = TUnit) fields in
          if units <> [] && stored <> [] then
            Hashtbl.add map lid (List.map fst units)
      | _ -> ())
  in
  let erased base field =
    match base.typ with
    | TQualified lid ->
        begin match Hashtbl.find_opt fields lid with
        | Some units -> List.mem field units
        | None -> false
        end
    | _ -> false
  in
  let discard_place base =
    let address = with_type (TBuf (base.typ, false)) (EAddrOf base) in
    Helpers.with_unit (EIgnore address)
  in
  object (self)
    inherit [_] map as super

    method! visit_DType env lid flags n_cgs n definition =
      let definition =
        match definition, Hashtbl.find_opt fields lid with
        | Union fields, Some units ->
            Union (List.filter (fun (name, _) -> not (List.mem name units)) fields)
        | _ -> definition
      in
      super#visit_DType env lid flags n_cgs n definition

    method! visit_expr (((), _) as env) e =
      match e.node with
      | EAssign ({ node = EField (base, field); _ }, value) when erased base field ->
          let base = self#visit_expr_w () base in
          let value = self#visit_expr_w () value in
          Helpers.with_unit
            (ESequence [ Helpers.with_unit (EIgnore value); discard_place base; Helpers.eunit ])
      | EAddrOf { node = EField (base, field); _ } when erased base field ->
          failwith "Borrowing an erased zero-sized union field is not supported"
      | EField (base, field) when erased base field ->
          Helpers.with_unit (ESequence [ discard_place (self#visit_expr_w () base); Helpers.eunit ])
      | EFlat [ (Some field, value) ] when erased e field ->
          let value = self#visit_expr_w () value in
          let initial =
            try inactive_storage [] e.typ
            with Unknown_storage ->
              (* Preserve the existing initializer for unexpanded or native member types. *)
              let zero = with_type (TInt UInt8) (EConstant (UInt8, "0")) in
              with_type e.typ (EFlat [ None, zero ])
          in
          if Helpers.is_readonly_c_expression value then
            initial
          else
            with_type e.typ (ESequence [ Helpers.with_unit (EIgnore value); initial ])
      | _ -> super#visit_expr env e
  end
    #visit_files
    () files

(* The elimination of single-field structs generates new types equations, which
   we need to substitute away. *)
let fixup_monomorphization_map map =
  (* Replace all occurences of lid, a struct that had a single field of type t,
     with t *)
  let replace =
    object (self)
      inherit [_] Krml.Ast.map

      method! visit_TQualified () lid =
        match Hashtbl.find_opt map lid with
        | Some (Krml.DataTypes.Eliminate t) -> self#visit_typ () t
        | _ -> TQualified lid
    end
  in
  (* Must convert the hashtbl keys to a list instead of a lazy sequence Seq,
     because this would result in modifying the hashtbl while accessing it. *)
  List.iter
    (fun ((lid, ts, cgs), v) ->
      let ts = List.map (replace#visit_typ ()) ts in
      Hashtbl.add Krml.MonomorphizationState.state (lid, ts, cgs) v)
    (List.of_seq (Hashtbl.to_seq Krml.MonomorphizationState.state))

(** After datatype erasure, a DST wrapper may become an unsized slice. Its fat reference already
    carries metadata, so the data-field pointer is still thin. Flatten the array-storage view to an
    element pointer before backend normalization can mistake it for a second fat reference.
    Array-view dereference/address pairs preserve their address without loading an element. *)
let flatten_unsized_storage_pointers =
  let slice = function
    | TApp (lid, [ _ ]) -> lid = Builtin.derefed_slice
    | _ -> false
  in
  let storage_pointer = function
    | TBuf (base, _) -> slice base
    | _ -> false
  in
  let zero = function
    | { node = EConstant (_, "0") | EZeroForDeref _; _ } -> true
    | _ -> false
  in
  object (self)
    inherit [_] map as super

    method! visit_TBuf () base const =
      match base with
      | TApp (lid, [ element ]) when lid = Builtin.derefed_slice ->
          TBuf (self#visit_typ () element, const)
      | _ -> super#visit_TBuf () base const

    method! visit_expr (((), _) as env) expression =
      let retained =
        match expression.node with
        | EAddrOf { node = EBufRead (pointer, index); typ; _ }
          when slice typ && storage_pointer pointer.typ && zero index -> Some pointer
        | EBufRead (pointer, index)
          when slice expression.typ && storage_pointer pointer.typ && zero index -> Some pointer
        | _ -> None
      in
      match retained with
      | Some pointer ->
          let pointer = self#visit_expr env pointer in
          { pointer with meta = expression.meta @ pointer.meta }
      | None -> super#visit_expr env expression
  end

(* Hoist comments to be attached to the nearest statement *)
let float_comments files =
  let comments = ref [] in
  let prepend c = comments := c :: !comments in
  let flush () =
    let r = List.rev !comments in
    comments := [];
    List.map (fun x -> CommentBefore x) r
  in
  let filter_meta meta =
    meta
    |> List.filter (function
      | CommentBefore c ->
          prepend c;
          false
      | _ -> true)
    |> List.filter (function
      | CommentAfter c ->
          prepend c;
          false
      | _ -> true)
  in
  object (self)
    inherit [_] map as super

    method! visit_expr env e =
      let e = super#visit_expr env e in
      { e with meta = filter_meta e.meta }

    method private process_block e =
      let float_one e =
        let e = self#visit_expr_w () e in
        { e with meta = flush () }
      in
      match e.node with
      | ELet (b, e1, e2) ->
          let e1 = self#visit_expr_w () e1 in
          let e1 = { e1 with meta = filter_meta e1.meta } in
          let b = { b with meta = filter_meta b.meta } in
          let meta = flush () in
          { e with node = ELet (b, e1, self#process_block e2); meta }
      | ESequence es ->
          let es = List.map float_one es in
          { e with node = ESequence es; meta = filter_meta e.meta }
      | _ -> float_one e

    method! visit_EFor env b e1 e2 e3 e4 =
      let e4 = self#process_block e4 in
      EFor (b, self#visit_expr env e1, self#visit_expr env e2, self#visit_expr env e3, e4)

    method! visit_EWhile env e1 e2 =
      let e2 = self#process_block e2 in
      EWhile (self#visit_expr env e1, e2)

    method! visit_EIfThenElse env e1 e2 e3 =
      let e2 = self#process_block e2 in
      let e3 = self#process_block e3 in
      EIfThenElse (self#visit_expr env e1, e2, e3)

    method! visit_ESwitch env e bs =
      let bs = List.map (fun (c, e) -> c, self#process_block e) bs in
      ESwitch (self#visit_expr env e, bs)

    method! visit_DFunction _ cc flags n_cgs n t name bs e =
      DFunction (cc, flags, n_cgs, n, t, name, bs, self#process_block e)
  end
    #visit_files
    () files

(* When krml is used with the F* frontend, all operations on signed integers
   must fit in the destination type -- no overflow allowed!

   When krml is used with the Rust frontend (here), overflow on signed integer
   types is UB, except for left-shift which *is* defined (provided the places we
   shift by do not exceed the width of the type, like in C).

   We rely on the invariant that for signed integer arithmetic, every
   subexpression may be as `int` as long as the representation is consistent
   (i.e. the sign-extended version of the original value).
   - add, mul, div: cannot overflow in Rust (panic)
   - right-shift: ok (sign-extension in practice even though
     implementation-defined)
   - left-shift: must cast to unsigned to avoid UB, then cast back to signed to
     clamp extra high bytes

   *)
let rewrite_signed_shifts files =
  let open Krml.Constant in
  object (self)
    inherit [_] map as super

    method! visit_EApp env e es =
      match e.node, es with
      | EOp (BShiftL, TInt w), [ e1; e2 ] when is_signed w ->
          let unsigned_w = unsigned_of_signed w in
          (* No point in casting to uint16 or uint8: this will be promoted to
              `int` once in C, which AstToCStar defeats by casting to (uint32_t)
              -- we simply anticipate this fact and cast straight to uint32_t. *)
          let unsigned_w =
            match unsigned_w with
            | UInt8 | UInt16 -> UInt32
            | _ -> unsigned_w
          in
          let e1 = self#visit_expr env e1 in
          let e2 = self#visit_expr env e2 in
          (* Note that in C, casting to a signed type is implementation-defined
              (yay). We assume all implementations rely on two's complement. *)
          let e1_unsigned = with_type (TInt unsigned_w) (ECast (e1, TInt unsigned_w)) in
          let op_type = H.fold_arrow [ TInt unsigned_w; e2.typ ] (TInt unsigned_w) in
          let shift =
            with_type (TInt unsigned_w)
              (EApp (with_type op_type (EOp (BShiftL, TInt unsigned_w)), [ e1_unsigned; e2 ]))
          in
          ECast (shift, TInt w)
      | _ -> super#visit_EApp env e es
  end
    #visit_files
    () files

(* Now that we have the allocation scheme of data types, we can eliminate the Eurydice_discriminant
   placeholder *)
let remove_discriminant_reads (map : Krml.DataTypes.map) files =
  let lookup_tag_lid lid =
    let open Krml.DataTypes in
    match Hashtbl.find (fst3 map) lid with
    | exception Not_found -> `Direct (* was compiled straight to an enum via AstOfLlbc *)
    | ToEnum -> `Direct
    | ToTaggedUnion branches | ToFlatTaggedUnion branches ->
        let tags = List.map (fun (cons, _) -> cons, None) branches in
        `TagField (Hashtbl.find (snd3 map) tags)
    | _ ->
        failwith "TODO: compile discriminant read for something that no longer has a discriminant"
  in
  object (_self)
    inherit [_] map as super

    method! visit_expr (((), _) as env) e =
      match e with
      | [%cremepat {| Eurydice::discriminant<?, ?u>(?e) |}] -> (
          match lookup_tag_lid (H.assert_tlid e.typ) with
          | `Direct -> with_type u (ECast (e, u))
          | `TagField tag_lid ->
              with_type u (ECast (with_type (TQualified tag_lid) (EField (e, "tag")), u)))
      | _ -> super#visit_expr env e
  end
    #visit_files
    () files

(* Remove the unused DType declarations *)

(** Expand available expression-bodied functions only inside global initializers. Preserve runtime
    function bodies and escaping function pointers. Imperative bodies and recursive cycles remain
    calls, so this pass never pretends to evaluate loops or synthesize missing external bodies. *)
let inline_global_initializer_calls files =
  let empty_array = Builtin.empty_array.name in
  let open Krml in
  (* Re-express early returns in a candidate template, not in its runtime declaration.
     Continuations stay in their original scope and execute on fallthrough paths only. *)
  let rec value_body expression continuation =
    match expression.node with
    | EReturn value -> value
    | ESequence expressions ->
        let rec sequence = function
          | [] -> Option.value ~default:Helpers.eunit continuation
          | [ last ] -> value_body last continuation
          | first :: rest -> value_body first (Some (sequence rest))
        in
        sequence expressions
    | EIfThenElse (condition, yes, no) ->
        let yes = value_body yes continuation and no = value_body no continuation in
        with_type yes.typ (EIfThenElse (condition, yes, no))
    | EMatch (flavor, scrutinee, branches) ->
        let branches =
          List.map
            (fun (binders, pattern, body) ->
              let continuation = Option.map (DeBruijn.lift (List.length binders)) continuation in
              binders, pattern, value_body body continuation)
            branches
        in
        let typ =
          match branches with
          | (_, _, body) :: _ -> body.typ
          | [] -> expression.typ
        in
        with_type typ (EMatch (flavor, scrutinee, branches))
    | ELet (binder, initial, body) ->
        let body = value_body body (Option.map (DeBruijn.lift 1) continuation) in
        with_type body.typ (ELet (binder, initial, body))
    | _ ->
        begin match continuation with
        | None -> expression
        | Some next ->
            if Helpers.is_readonly_c_expression expression then
              next
            else
              with_type next.typ (ESequence [ Helpers.with_unit (EIgnore expression); next ])
        end
  in
  (* Discard stores to local bookkeeping variables that are never read or borrowed. This only
     normalizes the candidate body used for constant expansion, not the runtime function. *)
  let without_unread_local_writes =
    object (self)
      inherit [_] map

      method! visit_ELet ((), _) binder initial body =
        let initial = self#visit_expr_w () initial in
        let body = self#visit_expr_w () body in
        let reads =
          object (reader)
            inherit [_] reduce as super
            method private zero = false
            method private plus = ( || )
            method! extend depth _ = depth + 1
            method! visit_EBound (depth, _) index = depth = index

            method! visit_EAssign ((depth, _) as env) lhs rhs =
              match lhs.node with
              | EBound index when index = depth -> reader#visit_expr_w depth rhs
              | _ -> super#visit_EAssign env lhs rhs
          end
        in
        if reads#visit_expr_w 0 body then
          ELet (binder, initial, body)
        else
          let remove_writes =
            object (writer)
              inherit DeBruijn.map_counting as super

              method! visit_EAssign ((depth, _) as env) lhs rhs =
                match lhs.node with
                | EBound index when index = depth ->
                    let rhs = writer#visit_expr_w depth rhs in
                    if Helpers.is_readonly_c_expression rhs then
                      EUnit
                    else
                      EIgnore rhs
                | _ -> super#visit_EAssign env lhs rhs
            end
          in
          let body = DeBruijn.subst Helpers.eunit 0 (remove_writes#visit_expr_w 0 body) in
          if Helpers.is_readonly_c_expression initial then
            body.node
          else
            ESequence [ Helpers.with_unit (EIgnore initial); body ]
    end
  in
  let imperative =
    object
      inherit [_] reduce as super
      method private zero = false
      method private plus = ( || )

      method! visit_expr env e =
        match e.node with
        | EAssign _
        | EBufWrite _
        | EBufBlit _
        | EBufCreate _
        | EWhile _
        | EFor _
        | EReturn _
        | EBreak
        | EContinue
        | EAny -> true
        (* A conditional abort is a value-level terminal branch, not a stateful computation.
           Keep it in the expanded template so a failed precondition cannot become success. *)
        | _ -> super#visit_expr env e
    end
  in
  let bodies =
    Helpers.build_map files (fun map -> function
      | DFunction (_, _, 0, 0, _, lid, binders, body) ->
          let body = value_body body None in
          let body = without_unread_local_writes#visit_expr_w () body in
          if not (imperative#visit_expr_w () body) then
            Hashtbl.add map lid (List.length binders, body)
      | _ -> ())
  in
  let constant_globals =
    Helpers.build_map files (fun map -> function
      | DGlobal (flags, lid, 0, _, body)
        when List.exists
               (function
                 | Common.Const _ | Common.Macro -> true
                 | _ -> false)
               flags -> Hashtbl.add map lid body
      | _ -> ())
  in
  (* Observe a closed, side-effect-free byte slice, without changing any storage address. This
     deliberately does not evaluate arbitrary calls, pointer casts, mutations or unchecked reads. *)
  let rec closed_view bindings fuel active e =
    if fuel = 0 then
      None
    else
      let recurse = closed_view bindings (fuel - 1) active in
      match e.node with
      | EConstant _ | EBool _ | EUnit -> Some e
      | EApp
          ( { node = ETApp ({ node = EQualified lid; _ }, [], [], [ TInt UInt8 ]); _ },
            [ { node = EUnit; _ } ] )
        when lid = empty_array ->
          let data = with_type (TArray (TInt UInt8, (SizeT, "0"))) (EBufCreateL (Stack, [])) in
          Some { e with node = EFlat [ Some "data", data ] }
      | EBound index -> Option.join (List.nth_opt bindings index)
      | EQualified lid when not (Idents.LidSet.mem lid active) ->
          Option.bind
            (Hashtbl.find_opt constant_globals lid)
            (closed_view [] (fuel - 1) (Idents.LidSet.add lid active))
      | ELet (_, initial, body) ->
          Option.bind (recurse initial) (fun value -> recurse (DeBruijn.subst value 0 body))
      | EFlat fields ->
          let rec all = function
            | [] -> Some []
            | (name, value) :: rest ->
                Option.bind (recurse value) (fun value ->
                    Option.map (fun rest -> (name, value) :: rest) (all rest))
          in
          Option.map (fun fields -> { e with node = EFlat fields }) (all fields)
      | EField (base, field) ->
          Option.bind (recurse base) (fun base ->
              match base.node with
              | EFlat fields -> List.assoc_opt (Some field) fields
              | _ -> None)
      | EAddrOf base -> Option.map (fun base -> { e with node = EAddrOf base }) (recurse base)
      | EBufRead (base, { node = EConstant (_, "0") | EZeroForDeref _; _ }) ->
          Option.bind (recurse base) (fun base ->
              match base.node with
              | EAddrOf value when value.typ = e.typ -> Some value
              | _ -> None)
      | EBufCreateL (Stack, values) ->
          if
            List.for_all
              (fun value ->
                match value.node with
                | EConstant (UInt8, byte) -> (
                    try
                      let byte = int_of_string byte in
                      byte >= 0 && byte <= 255
                    with Failure _ -> false)
                | _ -> false)
              values
          then
            Some e
          else
            None
      | _ -> None
  in
  let closed_ascii bindings slice =
    Option.bind (closed_view bindings 100 Idents.LidSet.empty slice) (fun slice ->
        match slice.node with
        | EFlat fields ->
            begin match List.assoc_opt (Some "ptr") fields, List.assoc_opt (Some "meta") fields with
            | ( Some { node = EBufCreateL (_, bytes); _ },
                Some { node = EConstant (SizeT, length); _ } ) -> (
                try
                  let length = int_of_string length in
                  if length < 0 || length > List.length bytes then
                    None
                  else
                    Some
                      (List.mapi
                         (fun index byte ->
                           if index >= length then
                             true
                           else
                             match
                               byte.node
                             with
                             | EConstant (UInt8, byte) -> int_of_string byte < 128
                             | _ -> false)
                         bytes
                      |> List.for_all Fun.id)
                with Failure _ -> None)
            | _ -> None
            end
        | _ -> None)
  in
  let visitor =
    object (self)
      inherit [_] map as super
      method! extend (active, bindings) _ = active, None :: bindings

      method! visit_ELet ((active, bindings), _) binder initial body =
        let initial = self#visit_expr_w (active, bindings) initial in
        let borrowed =
          object
            inherit [_] reduce
            method private zero = false
            method private plus = ( || )
            method! extend depth _ = depth + 1
            method! visit_EAddrOf (depth, _) operand = DeBruijn.occurs depth operand
          end
        in
        let observed =
          if imperative#visit_expr_w () body || borrowed#visit_expr_w 0 body then
            None
          else
            closed_view bindings 100 Idents.LidSet.empty initial
        in
        ELet (binder, initial, self#visit_expr_w (active, observed :: bindings) body)

      method! visit_expr (((active, bindings), _) as env) e =
        let e = super#visit_expr env e in
        match e.node with
        | EApp ({ node = EQualified lid; _ }, arguments) when not (Idents.LidSet.mem lid active) ->
            let ascii =
              match lid, arguments with
              | ([ "core"; "slice"; "ascii" ], "is_ascii"), [ slice ] -> closed_ascii bindings slice
              | _ -> None
            in
            begin match ascii, Hashtbl.find_opt bodies lid with
            | Some result, _ -> { e with node = EBool result }
            | None, Some (arity, body) when List.length arguments = arity ->
                (* Pure constant expressions may be duplicated. A temporary global for such an
                   argument would itself turn a valid C constant expression into a variable read. *)
                let body =
                  if List.for_all Helpers.is_readonly_c_expression arguments then
                    DeBruijn.subst_n body arguments
                  else
                    Helpers.safe_substitution arguments body e.typ
                in
                self#visit_expr_w (Idents.LidSet.add lid active, bindings) body
            | _ -> e
            end
        | _ -> e
    end
  in
  List.map
    (fun (name, decls) ->
      ( name,
        List.map
          (function
            | DGlobal (flags, lid, n, typ, body) ->
                (* Charon initializer bodies can themselves contain early returns, without a
                   helper call to expand. Give them the same value/continuation normalization. *)
                let body = value_body body None in
                DGlobal (flags, lid, n, typ, visitor#visit_expr_w (Idents.LidSet.empty, []) body)
            | decl -> decl)
          decls ))
    files

(** Inline immutable global values inside other initializers, where C does not consider a const
    object read a constant expression. Preserve address expressions and leave cycles unresolved. *)
let inline_global_initializer_values files =
  let open Krml in
  (* A closed literal has no variable data reads or allocations whose identity could change.
     Function names denote constant addresses; storage-backed buffer literals are not copied. *)
  let rec literal e =
    match e.node with
    | EConstant _ | EBool _ | EUnit | EString _ | EEnum _ | EBufNull | EOp _ -> true
    | EQualified _ ->
        begin match e.typ with
        | TArrow _ -> true
        | _ -> false
        end
    | ECast (value, _) -> literal value
    | EFlat fields -> List.for_all (fun (_, value) -> literal value) fields
    | ETuple values -> List.for_all literal values
    | EBufCreateL (_, values) when Helpers.is_array e.typ -> List.for_all literal values
    | EApp ({ node = EOp (op, _); _ }, values) when Constant.is_pure_op op ->
        List.for_all literal values
    | _ -> false
  in
  let needs_storage =
    object
      inherit [_] reduce as super
      method private zero = false
      method private plus = ( || )
      method! extend depth _ = depth + 1
      method! visit_EAddrOf (depth, _) operand = DeBruijn.occurs depth operand
      method! visit_EAssign _ _ _ = true
      method! visit_EBufWrite _ _ _ _ = true
      method! visit_EBufBlit _ _ _ _ _ _ = true
      method! visit_EBufFill _ _ _ _ = true
      method! visit_EWhile _ _ _ = true
      method! visit_EFor _ _ _ _ _ _ = true

      method! visit_EApp env callee args =
        match callee.node with
        | EOp ((Assign | PreIncr | PreDecr | PostIncr | PostDecr), _) -> true
        | _ -> super#visit_EApp env callee args
    end
  in
  let values =
    Helpers.build_map files (fun map -> function
      | DGlobal (flags, lid, 0, _, body)
        when List.exists
               (function
                 | Common.Const _ | Common.Macro -> true
                 | _ -> false)
               flags -> Hashtbl.add map lid body
      | _ -> ())
  in
  let visitor =
    object (self)
      inherit [_] map as super

      (* Preserve the identity of named storage, while still evaluating value expressions
         inside an addressed compound literal. Indices are values, not lvalue roots. *)
      method private visit_address active e =
        let node =
          match e.node with
          | EQualified _ | EBound _ -> e.node
          | EField (base, field) -> EField (self#visit_address active base, field)
          | EBufRead (base, index) ->
              EBufRead (self#visit_address active base, self#visit_expr_w active index)
          | _ -> (self#visit_expr_w active e).node
        in
        { e with node }

      method! visit_expr ((active, _) as env) e =
        match e.node with
        | EAddrOf operand -> { e with node = EAddrOf (self#visit_address active operand) }
        | EQualified lid when not (Idents.LidSet.mem lid active) ->
            begin match Hashtbl.find_opt values lid with
            | Some body -> self#visit_expr_w (Idents.LidSet.add lid active) body
            | None -> e
            end
        | _ ->
            let e = super#visit_expr env e in
            begin match e.node with
            | ELet (_, initial, body)
              when literal initial && not (needs_storage#visit_expr_w 0 body) ->
                self#visit_expr env (DeBruijn.subst initial 0 body)
            | _ -> e
            end
    end
  in
  List.map
    (fun (name, decls) ->
      ( name,
        List.map
          (function
            | DGlobal (flags, lid, n, typ, body) when not (List.mem Common.Macro flags) ->
                DGlobal (flags, lid, n, typ, visitor#visit_expr_w (Idents.LidSet.singleton lid) body)
            | decl -> decl)
          decls ))
    files

(** Materialize only closed, pure, pointer-free global values before imperative hoisting. Local
    addresses may be observed to copy a value, but must not escape or be compared. Unknown calls,
    writes, aborts, heap allocations and unsupported reinterpretations leave the initializer intact.
    Byte-array wrappers can be read as equally long fieldless-enum arrays if every byte is a known
    valid discriminant; construct the typed values instead of emitting an aliasing struct read. *)
let materialize_global_constants files =
  let definitions =
    Krml.Helpers.build_map files (fun map -> function
      | DType (lid, _, 0, 0, definition) -> Hashtbl.replace map lid definition
      | _ -> ())
  in
  let globals =
    Krml.Helpers.build_map files (fun map -> function
      | DGlobal (flags, lid, 0, _, body)
        when List.exists
               (function
                 | Krml.Common.Const _ | Macro -> true
                 | _ -> false)
               flags -> Hashtbl.replace map lid body
      | _ -> ())
  in
  let cases ty =
    match ty with
    | TQualified lid -> (
        match Hashtbl.find_opt definitions lid with
        | Some (Enum cases) -> Some cases
        | _ -> None)
    | _ -> None
  in
  let enum_number ty tag =
    Option.bind (cases ty) (fun cases ->
        let rec find next = function
          | [] -> None
          | (name, value) :: rest ->
              let value = Option.value ~default:next value in
              if name = tag then
                Some value
              else
                find (Z.succ value) rest
        in
        find Z.zero cases)
  in
  let enum_byte ty number =
    Option.bind (cases ty) (fun cases ->
        let rec find next = function
          | [] -> None
          | (tag, value) :: rest ->
              let value = Option.value ~default:next value in
              if Z.equal value number then
                Some (with_type ty (EEnum tag))
              else
                find (Z.succ value) rest
        in
        find Z.zero cases)
  in
  let array_field = function
    | TQualified lid -> (
        match Hashtbl.find_opt definitions lid with
        | Some (Flat [ (Some field, ((TArray _ as ty), _)) ]) -> Some (field, ty)
        | _ -> None)
    | _ -> None
  in
  let repack target source =
    if source.typ = target then
      Some source
    else
      match
        array_field source.typ, array_field target, source.node
      with
      | ( Some (source_name, TArray (TInt UInt8, (_, length))),
          Some (target_name, (TArray (element, (_, count)) as array)),
          EFlat [ (Some field, { node = EBufCreateL (Stack, bytes); _ }) ] )
        when source_name = field && length = count -> (
          let rec convert = function
            | [] -> Some []
            | { node = EConstant (UInt8, byte); _ } :: rest -> (
                try
                  let number = Z.of_string byte in
                  if Z.sign number < 0 || Z.gt number (Z.of_int 255) then
                    None
                  else
                    Option.bind (enum_byte element number) (fun value ->
                        Option.map (fun rest -> value :: rest) (convert rest))
                with Invalid_argument _ -> None)
            | _ -> None
          in
          try
            if not (Z.equal (Z.of_int (List.length bytes)) (Z.of_string length)) then
              None
            else
              Option.map
                (fun values ->
                  with_type target
                    (EFlat [ Some target_name, with_type array (EBufCreateL (Stack, values)) ]))
                (convert bytes)
          with Invalid_argument _ -> None)
      | _ -> None
  in
  let remaining = ref 0 in
  let rec evaluate active bindings e =
    decr remaining;
    if !remaining < 0 then
      None
    else
      let eval = evaluate active bindings in
      let all values =
        let rec loop acc = function
          | [] -> Some (List.rev acc)
          | value :: rest -> Option.bind (eval value) (fun value -> loop (value :: acc) rest)
        in
        loop [] values
      in
      let result =
        match e.node with
        | EConstant _ | EBool _ | EEnum _ | EUnit -> Some e
        | EBound index -> List.nth_opt bindings index
        | EQualified lid when not (Krml.Idents.LidSet.mem lid active) ->
            Option.bind (Hashtbl.find_opt globals lid)
              (evaluate (Krml.Idents.LidSet.add lid active) [])
        | ELet (_, initial, body) ->
            Option.bind (eval initial) (fun initial -> evaluate active (initial :: bindings) body)
        | EIfThenElse (condition, yes, no) ->
            Option.bind (eval condition) (fun condition ->
                match condition.node with
                | EBool true -> eval yes
                | EBool false -> eval no
                | _ -> None)
        | EFlat fields ->
            Option.map
              (fun values ->
                {
                  e with
                  node = EFlat (List.map2 (fun (name, _) value -> name, value) fields values);
                })
              (all (List.map snd fields))
        | EBufCreateL (Stack, values) ->
            Option.map (fun values -> { e with node = EBufCreateL (Stack, values) }) (all values)
        | EField (base, field) ->
            Option.bind (eval base) (fun base ->
                match base.node with
                | EFlat fields -> List.assoc_opt (Some field) fields
                | _ -> None)
        | EAddrOf value -> Option.map (fun value -> { e with node = EAddrOf value }) (eval value)
        | ECast (value, target) ->
            Option.bind (eval value) (fun value ->
                match value.typ, target with
                | TBuf _, TBuf _ -> Some { e with node = ECast (value, target) }
                | _ when value.typ = target -> Some value
                | _ -> None)
        | EBufRead (pointer, { node = EZeroForDeref _ | EConstant (_, "0"); _ }) ->
            Option.bind (eval pointer) (fun pointer ->
                let rec storage pointer =
                  match pointer.node with
                  | EAddrOf value -> Some value
                  | ECast (value, _) -> storage value
                  | _ -> None
                in
                Option.bind (storage pointer) (repack e.typ))
        | EApp
            ( ({ node = EOp ((Eq | Neq), _) | EPolyComp ((PEq | PNeq), _); _ } as comparison),
              [ left; right ] ) ->
            Option.bind (eval left) (fun left ->
                Option.bind (eval right) (fun right ->
                    let equal =
                      match left.node, right.node with
                      | EEnum a, EEnum b when left.typ = right.typ ->
                          Option.bind (enum_number left.typ a) (fun a ->
                              Option.map (Z.equal a) (enum_number right.typ b))
                      | EConstant (width, a), EConstant (other, b) when width = other -> (
                          try Some (Z.equal (Z.of_string a) (Z.of_string b))
                          with Invalid_argument _ -> None)
                      | EBool a, EBool b -> Some (a = b)
                      | _ -> None
                    in
                    let negate =
                      match comparison.node with
                      | EOp (Neq, _) | EPolyComp (PNeq, _) -> true
                      | _ -> false
                    in
                    Option.map
                      (fun equal ->
                        {
                          e with
                          node =
                            EBool
                              (if negate then
                                 not equal
                               else
                                 equal);
                        })
                      equal))
        | _ -> None
      in
      result
  in
  let rec literal e =
    match e.node with
    | EConstant _ | EBool _ | EEnum _ | EUnit -> true
    | EFlat fields -> List.for_all (fun (_, value) -> literal value) fields
    | EBufCreateL (Stack, values) -> List.for_all literal values
    | _ -> false
  in
  List.map
    (fun (name, declarations) ->
      ( name,
        List.map
          (function
            | DGlobal (flags, lid, 0, typ, body) as declaration -> (
                (* Bound analysis work; exhausting the budget leaves the original initializer intact. *)
                remaining := 100000;
                match evaluate (Krml.Idents.LidSet.singleton lid) [] body with
                | Some value when literal value && value.typ = typ ->
                    DGlobal (flags, lid, 0, typ, value)
                | _ -> declaration)
            | declaration -> declaration)
          declarations ))
    files

let drop_unused_type files =
  let open Krml in
  let seen = Hashtbl.create 41 in

  let body_of_lid = Helpers.build_map files (fun map d -> Hashtbl.add map (lid_of_decl d) d) in

  let visitor =
    object (self)
      inherit [_] iter as super
      method! visit_EQualified (before, _) lid = self#discover before lid
      method! visit_EString (before, _) _ = self#discover before ([ "Prims" ], "string")
      method! visit_TQualified before lid = self#discover before lid

      method! visit_TApp before lid ts =
        self#discover before lid;
        List.iter (self#visit_typ before) ts

      method private discover before lid =
        if not (Hashtbl.mem seen lid) then begin
          Hashtbl.add seen lid ();
          if Options.debug "reachability" then
            KPrint.bprintf "REACHABILITY: %a is used (via: %s) \n" plid lid
              (String.concat " <- " (List.map (fun lid -> KPrint.bsprintf "%a" plid lid) before));

          if Hashtbl.mem body_of_lid lid then
            ignore (super#visit_decl (lid :: before) (Hashtbl.find body_of_lid lid))
        end
    end
  in
  visitor#visit_files [] files;
  filter_decls
    (fun d ->
      match d with
      | DType (lid, _flags, _, _, _) ->
          if Hashtbl.mem seen lid then
            Some d
          else
            None
      | _ -> Some d)
    files

let drop_unused_monoed_func files =
  let open Krml in
  let seen = Hashtbl.create 41 in

  let body_of_lid = Helpers.build_map files (fun map d -> Hashtbl.add map (lid_of_decl d) d) in

  let visitor =
    object (self)
      inherit [_] iter as super
      method! visit_EQualified (before, _) lid = self#discover before lid
      method! visit_TQualified before lid = self#discover before lid

      method! visit_TApp before lid ts =
        self#discover before lid;
        List.iter (self#visit_typ before) ts

      method private discover before lid =
        if not (Hashtbl.mem seen lid) then begin
          Hashtbl.add seen lid ();
          if Options.debug "reachability" then
            KPrint.bprintf "REACHABILITY: %a is used (via: %s) \n" plid lid
              (String.concat " <- " (List.map (fun lid -> KPrint.bsprintf "%a" plid lid) before));

          if Hashtbl.mem body_of_lid lid then
            ignore (super#visit_decl (lid :: before) (Hashtbl.find body_of_lid lid))
        end
    end
  in
  visitor#visit_files [] files;
  filter_decls
    (fun d ->
      match d with
      | DFunction (_, _, _, _, _, lid, _, _) ->
          L.log "Cleanup2" "[Drop] visiting function %a \n" plid lid;
          if Hashtbl.mem seen lid || Idents.LidSet.mem lid !AstOfLlbc.public_function_roots then
            Some d
          else
            begin try
              let _name, cgs, ts, fn_ptrs = Hashtbl.find AstOfLlbc.lid_full_generic lid in
              if cgs = [] && ts = [] && fn_ptrs = [] then
                Some d
              else begin
                L.log "Cleanup2" "[Drop] function %a droped as unused monoed func \n" plid lid;
                None
              end
            with Not_found ->
              begin
                L.log "Cleanup2" "[Drop] function %a droped as unmapped func \n" plid lid;
                None
              end
            end
      | DExternal (_, _, _, _, lid, _, _) ->
          L.log "Cleanup2" "[Drop] visiting function %a \n" plid lid;
          if Hashtbl.mem seen lid then
            Some d
          else
            begin try
              let _name, cgs, ts, fn_ptrs = Hashtbl.find AstOfLlbc.lid_full_generic lid in
              if cgs = [] && ts = [] && fn_ptrs = [] then
                Some d
              else begin
                L.log "Cleanup2" "[Drop] function %a droped as unused monoed func \n" plid lid;
                None
              end
            with Not_found ->
              begin
                L.log "Cleanup2" "[Drop] function %a droped as unmapped func \n" plid lid;
                None
              end
            end
      | _ -> Some d)
    files

let remove_empty_structs files =
  let open Krml.Idents in
  let empty_structs =
    object
      inherit [_] reduce
      method zero = LidSet.empty
      method plus = LidSet.union

      method! visit_DType _ lid _ _ _ def =
        if def = Flat [] then
          LidSet.singleton lid
        else
          LidSet.empty
    end
      #visit_files
      () files
  in

  let files =
    List.map
      (fun (f, decls) ->
        f, List.filter (fun d -> not (LidSet.mem (lid_of_decl d) empty_structs)) decls)
      files
  in

  let erase_obj =
    object
      inherit [_] map as super

      method! visit_TApp _ lid ts =
        if LidSet.mem lid empty_structs then
          TUnit
        else
          super#visit_TApp () lid ts

      method! visit_TCgApp _ t cg =
        let lid, _, _ = flatten_tapp (TCgApp (t, cg)) in
        if LidSet.mem lid empty_structs then
          TUnit
        else
          super#visit_TCgApp () t cg

      method! visit_TQualified _ lid =
        if LidSet.mem lid empty_structs then
          TUnit
        else
          TQualified lid

      method! visit_EFlat env fields =
        if fields = [] then begin
          EUnit
        end
        else
          super#visit_EFlat env fields
    end
  in
  let update_value _key value =
    match value with
    | name, cgs, ts, fn_ptrs ->
        let cgs = List.map (erase_obj#visit_expr_w ()) cgs in
        let ts = List.map (erase_obj#visit_typ ()) ts in
        let fn_ptrs = List.map (erase_obj#visit_expr_w ()) fn_ptrs in
        Some (name, cgs, ts, fn_ptrs)
  in
  Hashtbl.filter_map_inplace update_value AstOfLlbc.lid_full_generic;
  erase_obj#visit_files () files
