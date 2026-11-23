(* C for Charon *)
module C = struct
  include Charon.GAst
  include Charon.LlbcAst
  include Charon.Types
  include Charon.TypesUtils
  include Charon.Expressions
  include Charon.Values
  include Charon.GAstUtils

  (* Fails if the variable is bound *)
  let expect_free_var = function
    | Free id -> id
    | Bound _ -> failwith "Found unexpected bound variable"

  let tsubst cgs ts ty =
    begin
      object
        inherit [_] map_ty
        method! visit_TVar _ v = TypeVarId.nth ts (expect_free_var v)
        method! visit_CVar _ v = ConstGenericVarId.nth cgs (expect_free_var v)
        method visit_'r _ x = x
      end
    end
      #visit_ty
      () ty
end

module LidMap = Krml.Idents.LidMap
module K = Krml.Ast
module L = Logging
open Krml.PrintAst.Ops

let fail fmt =
  let b = Buffer.create 256 in
  Printf.kbprintf (fun b -> failwith (Buffer.contents b)) b fmt

(** Environment *)

(* The various kinds of binders we insert in the expression scope. Usually come
   in this order, the first three being only ever inserted upon entering a function
   definition. *)
type var_id =
  | TraitClauseMethod of {
      clause_id : C.trait_ref_kind;
      method_id : C.trait_method_id;
      item_name : string;
      pretty_name : string;
      ts : K.type_scheme;
    }
  | TraitClauseConstant of {
      clause_id : C.trait_ref_kind;
      const_id : C.assoc_const_id;
      item_name : string;
      pretty_name : string;
    }
  | ConstGenericVar of C.const_generic_var_id
  | Var of C.local_id * C.ety (* the ety aids code-generation, sometimes *)

type env = {
  (* Lookup functions to resolve various id's into actual declarations. *)
  get_nth_function : C.FunDeclId.id -> C.fun_decl;
  get_nth_type : C.TypeDeclId.id -> C.type_decl;
  get_nth_global : C.GlobalDeclId.id -> C.global_decl;
  get_nth_trait_impl : C.TraitImplId.id -> C.trait_impl;
  get_nth_trait_decl : C.TraitDeclId.id -> C.trait_decl;
  crate : C.crate;
  (* Needed by the name matching logic *)
  name_ctx : Charon.NameMatcher.ctx;
  generic_params : C.generic_params;
  (* We have three lists of binders, which allow us to go from a Rust variable
     to a corresponding krml AST variable; everything is in De Bruijn, so
     looking up a variable is essentially List.nth. To understand why we have
     three lists here, we review the binding structure of the target (krml) AST.

     The target AST has three binding scopes: cg vars, type vars and expression
     vars. Type vars and type expressions are standard and have their own
     scopes, and corresponding variable nodes (TBound for type variables, Bound
     for expression variables). Const-generic variables are more complicted,
     because they appear in *both* types and expressions; there is a *third*
     scope of cg variables, with the following behavior:
     - in types, CgVar and TCgArray contain DeBruijn indices referring to the cg
       scope (standard), while
     - in expressions, there is no ECgVar, so we repeat cg vars at the beginning
       of the expression scope, and we rely on a regular EBound node to refer to
       cg variables (trick). This trick avoids a combinatorial explosion of
       substitution functions and makes sure all 60+ existing passes of krml do
       *not* need to be aware of the addition of const-generics (except for
       monomorphization, of course).
     In short, the third scope for cg variables only applies for CgVar and
     TCgArray; for expressions, cg variables masquerade as expression variables
     and live as the first N variables of that scope.

     To implement this, we rely on the corresponding three lists of binders,
     with the additional caveat that push_cg_binder pushes in both cg_binders
     and binders (see rationale above).

     Example: fn f<const N: usize, T: Copy>(x: [T; N]) -> usize { N }
     Upon entering the body of f, we have:
     - cg_binders: [ N, usize ]
     - type_binders: [ T ]
     - binders: [ `Cg (N, usize); `Clause (T: Copy, "copy"); `Var (x: [T; N]) ]

     After translation, we get:
     DFunction (..., 1 (* one type var *), 2 (* one cg var *), [
       "N": TInt usize;
       "x": TCgArray (TBound 0, 0); (* types use the cg scope *)
     ], EBound 2 (* expressions refer to the copy of the cg var as an expression var *)
  *)
  cg_binders : (C.const_generic_var_id * K.typ) list;
  type_binders : C.type_var_id list;
  binders : (var_id * K.typ) list;
  (* For printing. *)
  format_env : Charon.Print.fmt_env;
  (* For picking pretty names *)
  crate_name : string;
}

let debug env =
  L.log "DebugEnv" "\n# Debug Env";
  List.iteri
    (fun i v ->
      L.log "DebugEnv" "type_binders[%d]: %s\n" i (Charon.Print.type_var_id_to_pretty_string v))
    env.type_binders

(* Environment: types *)

let findi p l =
  let rec findi i l =
    match l with
    | hd :: tl ->
        if p hd then
          i, hd
        else
          findi (i + 1) tl
    | [] -> raise Not_found
  in
  findi 0 l

let fst3 (x, _, _) = x
let snd3 (_, x, _) = x
let thd3 (_, _, x) = x

(* Suitable in types -- in expressions, use lookup_cg_in_expressions. *)
let lookup_cg_in_types env v1 =
  let i, (_, t) = findi (fun (v2, _) -> v1 = v2) env.cg_binders in
  i, t

let lookup_typ env (v1 : C.type_var_id) =
  let i, _ = findi (( = ) v1) env.type_binders in
  i

let push_type_binder env (t : C.type_param) =
  { env with type_binders = t.index :: env.type_binders }

let push_type_binders env (ts : C.type_param list) = List.fold_left push_type_binder env ts

(** Helpers: types *)

let with_any = K.(with_type TAny)
let is_dst_ref lid = Builtin.(lid = dst_ref_mut || lid = dst_ref_shared)

let assert_slice (t : K.typ) =
  match t with
  | TApp (lid, [ t; u ]) when is_dst_ref lid && u = TInt SizeT -> t
  | _ -> fail "Not a slice: %a" ptyp t

(* Charon changed its pretty-printer. To avoid huge output changes we patch names back up. *)
let trait_clause_name = Str.regexp "\\(^\\|[^@]\\)TraitClause"
let restore_old_trait_clause_names = Str.global_replace trait_clause_name "\\1@TraitClause"

let suffixed_integer =
  Str.regexp
    "\\(^\\|[^A-Za-z0-9_]\\)\\([0-9]+\\)\\(usize\\|isize\\|u8\\|u16\\|u32\\|u64\\|u128\\|i8\\|i16\\|i32\\|i64\\|i128\\)\\([^A-Za-z0-9_]\\|$\\)"

let restore_old_integer_const_names = Str.global_replace suffixed_integer "\\1\\2 : \\3\\4"

let restore_old_pretty_name s =
  s |> restore_old_trait_clause_names |> restore_old_integer_const_names

let string_of_path_elem (env : env) (p : Charon.Types.path_elem) : string =
  match p with
  | PeBuiltin (b, d) ->
      (* use this to not have braces in the string *)
      let ident = Charon.TypesUtils.builtin_path_elem_ident b in
      if d = Charon.Types.Disambiguator.zero then
        ident
      else
        ident ^ "#" ^ Charon.Types.Disambiguator.to_string d
  | _ -> restore_old_pretty_name (Charon.Print.path_elem_to_string env.format_env p)

let string_of_name env ps = String.concat "::" (List.map (string_of_path_elem env) ps)

let variant_field_name i (field : C.field) =
  if field.is_positional then
    "f" ^ string_of_int i
  else
    field.field_name

let is_enum (env : env) (id : C.type_decl_id) : bool =
  let decl = env.get_nth_type id in
  match decl.C.kind with
  | Enum branches -> List.for_all (fun v -> v.C.fields = []) branches
  | _ -> false

let mk_enum_case lid c = fst lid @ [ snd lid ], c

(* Helpers: traits finding & matching *)

module RustNames = struct
  open Charon.NameMatcher

  let config =
    {
      map_vars_to_vars = false;
      match_with_trait_decl_refs = true;
      (* use_trait_decl_refs = true; *)
      (* match_mono = true; *)
    }

  let vec = parse_pattern "alloc::vec::Vec<@>"
  let vec_global = parse_pattern "alloc::vec::Vec<@, alloc::alloc::Global>"
  let range = parse_pattern "core::ops::range::Range<@>"
  let option = parse_pattern "core::option::Option<@>"
  let assert_failed = parse_pattern "core::panicking::assert_failed"

  (* Just to have a uniform view of the table of distinguished declarations *)
  let builtin_of_function decl : Builtin.builtin =
    match decl with
    | Krml.Ast.DFunction (_, _, n_cgs, n_type_args, ret_t, name, binders, _) ->
        if n_cgs > List.length binders then
          Krml.Warn.fatal_error "n_cgs=%d, but List.length binders=%d for %a\n" n_cgs
            (List.length binders) Krml.PrintAst.Ops.plid name;
        let cg_args, rest = Krml.KList.split n_cgs binders in
        {
          name;
          typ = Krml.Helpers.fold_arrow (List.map (fun (x : Krml.Ast.binder) -> x.typ) rest) ret_t;
          n_type_args;
          cg_args = List.map (fun (x : Krml.Ast.binder) -> x.typ) cg_args;
          arg_names = List.map (fun (x : Krml.Ast.binder) -> x.node.name) rest;
        }
    | _ -> failwith "impossible"

  let known_builtins no_const =
    let ( || ) no_const_variant default =
      if no_const then
        no_const_variant
      else
        default
    in
    [
    (* slices *)
    (* slices: mono *)
    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I>}::index<'_, @, core::ops::range::Range<usize>>", builtin_of_function Builtin.(slice_subslice_mono_func_mut || slice_subslice_mono_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I>}::index_mut<'_, @, core::ops::range::Range<usize>>", builtin_of_function Builtin.slice_subslice_mono_func_mut;
    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I>}::index<'_, @, core::ops::range::RangeTo<usize>>", builtin_of_function Builtin.(slice_subslice_to_mono_func_mut || slice_subslice_to_mono_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I>}::index_mut<'_, @, core::ops::range::RangeTo<usize>>", builtin_of_function Builtin.slice_subslice_to_mono_func_mut;
    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I>}::index<'_, @, core::ops::range::RangeFrom<usize>>", builtin_of_function Builtin.(slice_subslice_from_mono_func_mut || slice_subslice_from_mono_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I>}::index_mut<'_, @, core::ops::range::RangeFrom<usize>>", builtin_of_function Builtin.slice_subslice_from_mono_func_mut;

    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I, @Clause2_Output>}::index<'_, @, core::ops::range::Range<usize>, [@]>", builtin_of_function Builtin.(slice_subslice_func_mut || slice_subslice_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I, @Clause2_Output>}::index_mut<'_, @, core::ops::range::Range<usize>, [@]>", builtin_of_function Builtin.slice_subslice_func_mut;
    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I, @Clause2_Output>}::index<'_, @, core::ops::range::RangeTo<usize>, [@]>", builtin_of_function Builtin.(slice_subslice_to_func_mut || slice_subslice_to_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I, @Clause2_Output>}::index_mut<'_, @, core::ops::range::RangeTo<usize>, [@]>", builtin_of_function Builtin.slice_subslice_to_func_mut;
    parse_pattern "core::slice::index::{core::ops::index::Index<[@T], @I, @Clause2_Output>}::index<'_, @, core::ops::range::RangeFrom<usize>, [@]>", builtin_of_function Builtin.(slice_subslice_from_func_mut || slice_subslice_from_func_shared);
    parse_pattern "core::slice::index::{core::ops::index::IndexMut<[@T], @I, @Clause2_Output>}::index_mut<'_, @, core::ops::range::RangeFrom<usize>, [@]>", builtin_of_function Builtin.slice_subslice_from_func_mut;

    (* arrays *)
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I, @Clause2_Clause0_Output>}::index<'_, @, core::ops::range::Range<usize>, [@], @>", builtin_of_function Builtin.(array_to_subslice_func_mut || array_to_subslice_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I, @Clause2_Clause0_Output>}::index_mut<'_, @, core::ops::range::Range<usize>, [@], @>", builtin_of_function Builtin.array_to_subslice_func_mut;
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I, @Clause2_Clause0_Output>}::index<'_, @, core::ops::range::RangeTo<usize>, [@], @>", builtin_of_function Builtin.(array_to_subslice_to_func_mut || array_to_subslice_to_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I, @Clause2_Clause0_Output>}::index_mut<'_, @, core::ops::range::RangeTo<usize>, [@], @>", builtin_of_function Builtin.array_to_subslice_to_func_mut;
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I, @Clause2_Clause0_Output>}::index<'_, @, core::ops::range::RangeFrom<usize>, [@], @>", builtin_of_function Builtin.(array_to_subslice_from_func_mut || array_to_subslice_from_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I, @Clause2_Clause0_Output>}::index_mut<'_, @, core::ops::range::RangeFrom<usize>, [@], @>", builtin_of_function Builtin.array_to_subslice_from_func_mut;

    (* arrays: mono *)
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I>}::index<'_, @, core::ops::range::Range<usize>, @>", builtin_of_function Builtin.(array_to_subslice_mono_func_mut || array_to_subslice_mono_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I>}::index_mut<'_, @, core::ops::range::Range<usize>, @>", builtin_of_function Builtin.array_to_subslice_mono_func_mut;
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I>}::index<'_, @, core::ops::range::RangeTo<usize>, @>", builtin_of_function Builtin.(array_to_subslice_to_mono_func_mut || array_to_subslice_to_mono_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I>}::index_mut<'_, @, core::ops::range::RangeTo<usize>, @>", builtin_of_function Builtin.array_to_subslice_to_mono_func_mut;
    parse_pattern "core::array::{core::ops::index::Index<[@T; @N], @I>}::index<'_, @, core::ops::range::RangeFrom<usize>, @>", builtin_of_function Builtin.(array_to_subslice_from_mono_func_mut || array_to_subslice_from_mono_func_shared);
    parse_pattern "core::array::{core::ops::index::IndexMut<[@T; @N], @I>}::index_mut<'_, @, core::ops::range::RangeFrom<usize>, @>", builtin_of_function Builtin.array_to_subslice_from_mono_func_mut;

    (* slices <-> arrays *)
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U, @Clause2_Error>}::try_into<&'_ [@T], [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_array;
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U, @Clause2_Error>}::try_into<&'_ mut [@T], [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_array;
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U, @Clause2_Error>}::try_into<&'_ [@T], &'_ [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_ref_array;
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U, @Clause2_Error>}::try_into<&'_ mut [@T], &'_ mut [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_ref_array;

    (* slices <-> arrays: mono *)
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U>}::try_into<&'_ [@T], [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_array;
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U>}::try_into<&'_ [@T], &'_ [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_ref_array;
    parse_pattern "core::convert::{core::convert::TryInto<@T, @U>}::try_into<&'_ mut [@T], &'_ mut [@T; @], core::array::TryFromSliceError>", Builtin.slice_to_ref_array;

    (* iterators XXX are any of these used? *)
    parse_pattern "core::iter::traits::collect::IntoIterator<[@; @]>::into_iter", Builtin.array_into_iter;

    (* bitwise & arithmetic operations *)
    parse_pattern "core::ops::bit::BitAnd<&'_ u8, u8>::bitand", Builtin.bitand_pv_u8;
    parse_pattern "core::ops::bit::Shr<&'_ u8, i32>::shr", Builtin.shr_pv_u8;

    (* misc *)
    parse_pattern "core::core_arch::x86::sse2::_mm_loadu_si128", Builtin.sse2_loadu_si128;
    parse_pattern "core::core_arch::x86::sse2::_mm_or_si128", Builtin.sse2_or_si128;
    parse_pattern "core::core_arch::x86::sse2::_mm_movemask_epi8", Builtin.sse2_movemask_epi8;
    parse_pattern "core::cmp::Ord<u32>::min", Builtin.min_u32;
    parse_pattern "core::cmp::Ord::min<u32>", Builtin.min_u32;
    parse_pattern "core::cmp::Ord<usize>::min", Builtin.min_usize;
    parse_pattern "core::cmp::Ord::min<usize>", Builtin.min_usize;
    parse_pattern "core::hint::black_box<@T>", Builtin.black_box;
    parse_pattern "core::intrinsics::raw_eq<@T>", Builtin.raw_eq;
    parse_pattern "core::intrinsics::raw_eq<'_, '_, @T>", Builtin.raw_eq;
    parse_pattern "core::intrinsics::assume", Builtin.assume;
    parse_pattern "core::hint::assert_unchecked", Builtin.assume;

    (* boxes *)
    parse_pattern "alloc::boxed::{alloc::boxed::Box<@T>}::new<@>", Builtin.box_new;
    parse_pattern "alloc::boxed::{Box}::new<@T>", Builtin.box_new;
  ]
  [@ocamlformat "disable"]

  let from_u16 = parse_pattern "core::convert::From<u16, @U>::from"
  let from_u32 = parse_pattern "core::convert::From<u32, @U>::from"
  let from_u64 = parse_pattern "core::convert::From<u64, @U>::from"
  let from_u128 = parse_pattern "core::convert::From<u128, @U>::from"
  let from_i16 = parse_pattern "core::convert::From<i16, @U>::from"
  let from_i32 = parse_pattern "core::convert::From<i32, @U>::from"
  let from_i64 = parse_pattern "core::convert::From<i64, @U>::from"
  let from_i128 = parse_pattern "core::convert::From<i128, @U>::from"
  let from = parse_pattern "core::convert::From<@T, @U>::from"
  let into_u16 = parse_pattern "core::convert::Into<@U, u16>::into"
  let into_u32 = parse_pattern "core::convert::Into<@U, u32>::into"
  let into_u64 = parse_pattern "core::convert::Into<@U, u64>::into"
  let into_u128 = parse_pattern "core::convert::Into<@U, u128>::into"
  let into_i16 = parse_pattern "core::convert::Into<@U, i16>::into"
  let into_i32 = parse_pattern "core::convert::Into<@U, i32>::into"
  let into_i64 = parse_pattern "core::convert::Into<@U, i64>::into"
  let into_i128 = parse_pattern "core::convert::Into<@U, i128>::into"
  let into = parse_pattern "core::convert::Into<@U, @T>::into"

  let is_vec env id builtin generics =
    match_pattern_with_type_decl_id env.name_ctx config (mk_empty_maps ()) vec id builtin generics
    || match_pattern_with_type_decl_id env.name_ctx config (mk_empty_maps ()) vec_global id builtin
         generics

  let is_range env = match_pattern_with_type_decl_id env.name_ctx config (mk_empty_maps ()) range
  let is_option env = match_pattern_with_type_decl_id env.name_ctx config (mk_empty_maps ()) option

  (** Recognize the compiler's SSE2 integer vector independently of its opaque extraction layout. *)
  let is_m128i env id =
    Charon.NameMatcher.match_name env.name_ctx config
      (parse_pattern "core::core_arch::x86::__m128i")
      (env.get_nth_type id).item_meta.name
end

let string_of_pattern pattern = Charon.NameMatcher.(pattern_to_string { tgt = TkPattern } pattern)

let pattern_of_fn_ptr env fn_ptr =
  Charon.NameMatcher.(
    fn_ptr_to_pattern env.name_ctx
      { tgt = TkPattern; use_trait_decl_refs = true }
      Charon.TypesUtils.empty_generic_params fn_ptr)

let pattern_of_name env name =
  Charon.NameMatcher.(
    name_to_pattern env.name_ctx { tgt = TkPattern; use_trait_decl_refs = true } name)

(** Render a declaration name for an error without relying on pruned generic type metadata. Prefer
    the usual pattern, then the crate printer, and finally a raw name when either lookup fails. *)
let diagnostic_name env name =
  try string_of_pattern (pattern_of_name env name)
  with _ -> ( try string_of_name env name with _ -> C.show_name name)

(** Render a function reference for diagnostics. Mono names may retain pruned generic declarations;
    fall back to the crate's name printer in that case, without weakening actual call lookup. *)
let string_of_fn_ptr env fn_ptr =
  try string_of_pattern (pattern_of_fn_ptr env fn_ptr)
  with _ -> Charon.Print.fn_ptr_to_string env.format_env fn_ptr

(** Translation of types *)

let width_of_integer_type (t : Charon.Types.integer_type) : K.width =
  match t with
  | Signed Isize -> PtrdiffT
  | Signed I8 -> Int8
  | Signed I16 -> Int16
  | Signed I32 -> Int32
  | Signed I64 -> Int64
  | Signed I128 ->
      failwith "Internal error: `i128` should not be handled in `width_of_integer_type`."
  | Unsigned Usize -> SizeT
  | Unsigned U8 -> UInt8
  | Unsigned U16 -> UInt16
  | Unsigned U32 -> UInt32
  | Unsigned U64 -> UInt64
  | Unsigned U128 ->
      failwith "Internal error: `u128` should not be handled in `width_of_integer_type`."

let constant_of_integer_value value =
  let w = width_of_integer_type (Charon.Scalars.get_ty value) in
  w, Z.to_string (Charon.Scalars.get_val value)

let assert_cg_integer : C.constant_expr -> C.integer_value = function
  | { kind = C.CInteger n; _ } -> n
  | cg -> failwith ("Unsupported: non-constant const generic: " ^ C.show_constant_expr cg)

let cg_of_const_generic env (cg : C.constant_expr) =
  match cg.kind with
  | C.CVar var -> K.CgVar (fst (lookup_cg_in_types env (C.expect_free_var var)))
  | C.CInteger value -> CgConst (constant_of_integer_value value)
  | _ -> failwith ("cg_of_const_generic: " ^ Charon.Print.constant_expr_to_string env.format_env cg)

let float_width float_ty : K.width =
  match float_ty with
  | C.F32 -> Float32
  | C.F64 -> Float64
  | C.F16 | C.F128 -> failwith "TODO: f16 & f128 are not supported."

let typ_of_scalar_ty (_env : env) (ty : Charon.Types.scalar_type) : K.typ =
  match ty with
  | TBool -> K.TBool
  | TChar -> Builtin.char_t
  | TFloat f -> K.TInt (float_width f)
  | TInteger (Signed C.I128) -> Builtin.int128_t
  | TInteger (Unsigned C.U128) -> Builtin.uint128_t
  | TInteger ty -> K.TInt (width_of_integer_type ty)

let const_of_ref_kind kind =
  if !Options.no_const then
    false
  else
    match
      kind
    with
    | C.RMut -> false
    | C.RShared -> true

let const_of_borrow_kind bk =
  if !Options.no_const then
    false
  else
    match
      bk
    with
    | C.BShared -> true
    | C.BShallow -> true
    | _ -> false

let const_of_tbuf b =
  if !Options.no_const then
    false
  else
    match
      b
    with
    | K.TBuf (_, const) -> const
    | _ -> failwith "not a tbuf"

(* e: Eurydice_dst<t> *)
let mk_dst_deref _env t e =
  (* ptr_field: t* *)
  let const =
    match e.K.typ with
    | K.TApp (lid, _) when lid = Builtin.dst_ref_shared -> true
    | K.TApp (lid, _) when lid = Builtin.dst_ref_mut -> false
    | _ -> failwith "Expected a shared or mutable DST reference"
  in
  let ptr_field = K.(with_type (TBuf (t, const)) (EField (e, "ptr"))) in
  K.(with_type t (EBufRead (ptr_field, Krml.Helpers.zero_usize)))

let struct_field_name i (field : C.field) =
  match field.is_positional, i with
  | false, _ -> field.field_name
  | true, 0 -> "fst"
  | true, 1 -> "snd"
  | true, 2 -> "thd"
  | true, _ -> Printf.sprintf "field%d" i

let lookup_field env typ_id field_id =
  let ty_decl = env.get_nth_type typ_id in
  let fields =
    match ty_decl.kind with
    | Struct fields | Union fields -> fields
    | _ -> failwith "not a struct or union"
  in
  let i = C.FieldId.to_int field_id in
  let field = List.nth fields i in
  struct_field_name i field

let is_var v2 v1 =
  match v2 with
  | Var (v2, _) -> v2 = v1
  | _ -> false

let assert_var = function
  | Var (v2, ty) -> v2, ty
  | _ -> assert false

let assert_trait_clause_method = function
  | TraitClauseMethod { ts; _ } -> ts
  | _ -> assert false

(* Regular binders *)

let lookup env v1 =
  let i, (_, t) = findi (fun (v2, _) -> is_var v2 v1) env.binders in
  i, t

let lookup_with_original_type env v1 =
  let i, (v, t) = findi (fun (v2, _) -> is_var v2 v1) env.binders in
  let _, ty = assert_var v in
  i, t, ty

(* Const generic binders *)

let lookup_cg_in_expressions (env : env) (v1 : C.const_generic_var_id) =
  let i, (_, t) = findi (fun (v2, _) -> v2 = ConstGenericVar v1) env.binders in
  i, t

let expression_of_cg_var_id env v =
  let i, t = lookup_cg_in_expressions env v in
  K.(with_type t (EBound i))

let expression_of_var_id (env : env) (v : C.local_id) : K.expr =
  let i, t = lookup env v in
  K.(with_type t (EBound i))

(** Assume here the maximum length is 128-bit -- will throw away the larger if larger. This is a
    helper function to split a 128-bit integer into two 64-bit integers and is not assumed to be
    used in other contexts. Returns the **expr** pair (high64bits, low64bits) *)
let split_128bit (value : Z.t) =
  let mask128 = Z.sub (Z.shift_left Z.one 128) Z.one in
  let mask64 = Z.sub (Z.shift_left Z.one 64) Z.one in
  (* Always truncate to 128 bits using bitwise AND *)
  let value = Z.logand value mask128 in
  (* Extract low 64 bits *)
  let low64 = Z.logand mask64 value in
  (* Shift right without sign extension (use logical shift) *)
  let high64 = Z.shift_right value 64 in
  let to_expr_u64bits v =
    let print_Z z = Z.format "%#x" z in
    K.with_type (K.TInt UInt64) @@ K.EConstant (UInt64, print_Z v)
  in
  to_expr_u64bits high64, to_expr_u64bits low64

let expression_of_int128_t (value : Z.t) =
  let i128_max = Z.sub (Z.shift_left Z.one 127) Z.one in
  if value > i128_max then
    failwith "value is larger than the maximum value of i128";
  let i128_min = Z.neg (Z.shift_left Z.one 127) in
  if value < i128_min then
    failwith "value is smaller than the minimum value of i128";
  let high64, low64 = split_128bit value in
  K.(with_type Builtin.int128_t (EApp (Builtin.(get_128_op ("i", "from_bits")), [ high64; low64 ])))

let expression_of_uint128_t (value : Z.t) =
  let u128_max = Z.sub (Z.shift_left Z.one 128) Z.one in
  if value > u128_max then
    failwith "value is larger than the maximum value of u128";
  let high64, low64 = split_128bit value in
  K.(
    with_type Builtin.uint128_t (EApp (Builtin.(get_128_op ("u", "from_bits")), [ high64; low64 ])))

let expression_of_integer_value integer : K.expr =
  let int_ty = Charon.Scalars.get_ty integer in
  let value = Charon.Scalars.get_val integer in
  match int_ty with
  | C.Signed C.I128 -> expression_of_int128_t value
  | C.Unsigned C.U128 -> expression_of_uint128_t value
  | _ ->
      let w = width_of_integer_type int_ty in
      K.(with_type (TInt w) (EConstant (constant_of_integer_value integer)))

(* name::<A, B, C, N> -> (name, [N], [A, B, C]) *)
let lid_full_generic = Hashtbl.create 41

(* Public, non-generic normal functions explicitly selected as Charon extraction roots. *)
let public_function_roots = ref Krml.Idents.LidSet.empty

(* Sized backing types for constants whose Rust type has an unsized tail. *)
let constant_storage_types = Hashtbl.create 17
let constant_storage_decls = ref []

(* Foreign linkage statics denote a symbol address, not an object holding that address. *)
let extern_symbol_constant (constant : C.constant_expr) =
  match constant.kind with
  | C.CCast ({ kind = C.CExternSymbol name; _ }, C.CastTransmute destination)
    when destination = constant.ty -> Some name
  | _ -> None

(* Native optional function declarations, shared by all value reads within one crate. *)
let weak_symbol_functions = Hashtbl.create 7

(* Each closed Rust type owns a static identity object within the translated crate. Keys retain
   nominal Rust types and bound lifetimes, not their possibly identical erased C layouts. *)
let type_identity_objects = Hashtbl.create 7

(* Typed callback-table views of otherwise untyped, provenance-bearing CTFE allocations. *)
let provenance_global_storage : (C.global_decl_id, C.constant_expr) Hashtbl.t = Hashtbl.create 7

(* Given the result type, const generics, and type arguments, return the original type such that
   After applying the const generics and type arguments, we get the result type.
*)
let ty_re_polymorphize res_ty cgs ty_args =
  let n_cgs = List.length cgs in
  let n = List.length ty_args in
  if n = 0 && n_cgs = 0 then
    res_ty
  else
    match
      res_ty
    with
    | K.TPoly (ts, t) ->
        (* If already polymorphic, conservatively widen the scheme by
           prepending new binders. This is a best–effort reconstruction. *)
        K.TPoly ({ K.n = ts.n + n; n_cgs = ts.n_cgs + n_cgs }, t)
    | _ -> K.TPoly ({ K.n; n_cgs }, res_ty)

(** Recover the generic call head for pattern matching, without rewriting argument values. Captured
    arguments remain executable expressions referring to their actual monomorphic implementations;
    recursively rewriting them can introduce undefined generic functions. *)
let rec re_polymorphize expr =
  let node =
    match expr.K.node with
    | K.EQualified full_name ->
        begin match Hashtbl.find_opt lid_full_generic full_name with
        | Some (name, cgs, ts, fn_ptrs) when cgs <> [] || ts <> [] ->
            K.ETApp
              ( K.with_type (ty_re_polymorphize expr.typ cgs ts) (K.EQualified name),
                cgs,
                fn_ptrs,
                ts )
        | _ -> expr.node
        end
    | K.EApp (callee, arguments) -> K.EApp (re_polymorphize callee, arguments)
    | K.ETApp (callee, cgs, fn_ptrs, ts) -> K.ETApp (re_polymorphize callee, cgs, fn_ptrs, ts)
    | _ -> expr.node
  in
  { expr with node }

(* get the charon name without the last PeMonomorphized, used for match blocklist *)
let pure_c_name (name : C.name) =
  let pre, last = Krml.KList.split_at_last name in
  match last with
  | PeInstantiated _args -> pre
  | _ -> name

(** Recognize the standard assertion failure function independently of monomorphized arguments. This
    mirrors Charon's panic reconstruction when an instantiated name remains a regular call. *)
let is_assert_failed (env : env) (name : C.name) =
  Charon.NameMatcher.match_name env.name_ctx RustNames.config RustNames.assert_failed
    (pure_c_name name)

(** Match a callable's own name even when Charon hides its source trait. Optional matching via that
    trait requires its declaration; retain it unchanged whenever the metadata is present. Missing
    callees and other malformed references still use the normal error path. *)
let match_fn_ptr (env : env) pattern (pointer : C.fn_ptr) =
  let config =
    match pointer.kind with
    | C.Fun id ->
        begin match (env.get_nth_function id).src with
        | C.TraitImplFun (_, trait_ref, _, _)
          when not (C.TraitDeclId.Map.mem trait_ref.id env.crate.trait_decls) ->
            { RustNames.config with match_with_trait_decl_refs = false }
        | _ -> RustNames.config
        end
    | _ -> RustNames.config
  in
  Charon.NameMatcher.match_fn_ptr env.name_ctx config pattern pointer

(* get the trait_refs from mono. charon name, used in lookup_fun *)
let trait_refs_c_name (name : C.name) : C.poly_trait_ref list =
  let _pre, last = Krml.KList.split_at_last name in
  match last with
  | PeInstantiated args -> args.binder_value.trait_refs
  | _ -> []

let pure_lid_of_name (env : env) (name : Charon.Types.name) : K.lident =
  let prefix, name = Krml.KList.split_at_last name in
  List.map (string_of_path_elem env) prefix, string_of_path_elem env name

let update_lid_full_generic_fnptrs (full_name : K.lident) (fn_ptrs : K.expr list) =
  L.log "AstOfLlbc" "[re-poly] trying to update the fn_ptrs of %a to %a" plid full_name pexprs
    fn_ptrs;
  try
    let name, cgs, ts, _ = Hashtbl.find lid_full_generic full_name in
    L.log "AstOfLlbc" "[re-poly] updated the fn_ptrs of %a to %a" plid full_name pexprs fn_ptrs;
    Hashtbl.replace lid_full_generic full_name (name, cgs, ts, fn_ptrs)
  with Not_found -> failwith "update_lid_full_generic_fnptrs: not found"

let mk_expr_arr_struct (expr_array : K.expr) = K.EFlat [ Some "data", expr_array ]

(** Erase all lifetimes, including body regions, when testing whether a cast changes only lifetime
    annotations. Other type structure and reference mutability remain significant. *)
let erase_cast_regions =
  object
    inherit [_] C.map_ty
    method! visit_region _ _ = C.RErased
  end
    #visit_ty ()

(** Only lower byte equality when padding-free Rust scalar/array values keep their C representation.
    Unknown generic and nominal types are rejected rather than guessed. *)
let rec supports_raw_eq = function
  | C.TScalar (C.TInteger _ | C.TBool | C.TChar) -> true
  | C.TArray (ty, _, _) -> supports_raw_eq ty
  | _ -> false

(** A vtable type is actually just a struct type, this function takes out the hinted ID of the
    vtable struct from the dynamic predicate and then translate it, returns a reference to the
    struct type itself.

    Notably, a dynamic predicate is of the form:
    [dyn Trait<TraitArgs, AssocTy=T, ...> + AutoTraits + 'a]. Namely, it has the arguments to the
    unique non-auto trait and the assignments to each associated types as the **principal trait**
    [Trait<...>], and then some additional auto-traits having no methods and finally a region
    constraint. Here we care only about the principal trait. *)
let rec vtable_typ_of_dyn_pred (env : env) (pred : C.dyn_predicate) : K.typ =
  let binder_params = pred.binder.binder_params in
  match binder_params.trait_clauses with
  | [] -> failwith "DynTrait has empty clause! Please report this to Charon."
  (* As guaranteed by Rustc and hence Charon, the first clause must be the principal trait *)
  | principal_clause :: _ -> (
      let tref = principal_clause.trait in
      let decl = env.get_nth_trait_decl tref.binder_value.id in
      match decl.vtable with
      | None ->
          failwith "Fetching vtable from a trait without vtable! Please report this to Charon."
      | Some ty_ref
        when (env.get_nth_type ty_ref.id).generics.types = []
             && (env.get_nth_type ty_ref.id).generics.const_generics = []
             && ty_ref.generics.types = []
             && ty_ref.generics.const_generics = [] ->
          (* Mono vtables erase method signatures and all trait type arguments. Use their actual
             declaration, not the polymorphic trait's parameter count. *)
          typ_of_ty env (C.TAdt ty_ref)
      | Some ty_ref ->
          (* The ty_ref here is of the form: `{vtable}<TraitParams, AssocTys>` *)
          (* Hence we need to firstly substitute `TraitParams` with the actual types provided by the dynamic predicate's `TraitArgs` *)
          (* And then substitute `AssocTys` with the actual types provided by the dynamic predicate's assignments to these associated types *)
          (* The trait ref is guaranteed to be with empty binding values in the principal clause *)
          (* Yet, we will need to move shift the internal DeBruijn indices with `extract_from_binder` *)
          let tref = Charon.Substitute.(extract_from_binder trait_decl_ref_substitute tref) in
          (* First step: get the `TraitArgs` *)
          let base_args =
            let generics = tref.generics in
            { generics with types = List.tl generics.types }
          in
          (* Second step: find from the assignments of assoc tys *)
          let assoc_tys =
            let base_removal = fun l -> snd (Krml.KList.split (List.length base_args.types) l) in
            let find_assoc_ty_arg = function
              | C.TTraitType (tref, type_id, _) ->
                  (* We match by the trait-ID and the assoc-ty id, which is unique *)
                  let target_id = tref.trait_decl_ref.id in
                  let assoc_ty_assns = binder_params.trait_type_constraints in
                  let finder (binded_assn : C.trait_type_constraint C.region_binder) =
                    let assn =
                      Charon.Substitute.(
                        extract_from_binder trait_type_constraint_substitute binded_assn)
                    in
                    if assn.trait_ref.trait_decl_ref.id = target_id && assn.type_id = type_id then
                      Some assn.ty
                    else
                      None
                  in
                  begin match List.find_map finder assoc_ty_assns with
                  | Some ty -> ty
                  | None ->
                      let name = Charon.GAstUtils.get_assoc_type_name env.crate target_id type_id in
                      fail "Could not find associated type assignment for associated type %s" name
                  end
              | _ ->
                  failwith
                    "This should not happen: the rest of the generic types in a vtable-ref in a \
                     trait-decl should all be referring to associated types."
            in
            ty_ref.generics.types
            (* Remove the base param types from it, leaving the associated types params *)
            |> base_removal
            (* For each assoc type param, find the corresponding arg from the dyn predicate *)
            |> List.map find_assoc_ty_arg
          in
          let args = { base_args with types = base_args.types @ assoc_tys } in
          let ty_args_ref = { ty_ref with generics = args } in
          typ_of_ty env (C.TAdt ty_args_ref))

(* This functions takes a Charon type, and returns the associated metadata as a krml type,
   or None if there is no metadata *)
and metadata_typ_of_ty (env : env) (ty : Charon.Types.ty) : K.typ option =
  match ty with
  | C.TAdt ty_decl_ref -> begin
      let decl = env.get_nth_type ty_decl_ref.id in
      match decl.ptr_metadata with
      | C.NoMetadata -> None
      | C.Length -> Some Krml.Helpers.usize
      | C.VTable ty_ref ->
          let ty_ref = { ty_ref with generics = ty_decl_ref.generics } in
          Some (K.TBuf (typ_of_ty env (C.TAdt ty_ref), false))
      | C.InheritFrom (C.TVar (C.Free var)) ->
          let ty = List.nth ty_decl_ref.generics.types (C.TypeVarId.to_int var) in
          metadata_typ_of_ty env ty
      | C.InheritFrom _ ->
          failwith
            "Eurydice does not handle PtrMetadata inheritance, please consider using monomorphized \
             LLBC"
    end
  | C.TArray _ -> None
  | C.TSlice _ -> Some Krml.Helpers.usize
  | C.TVar _ ->
      (* TEMPORARY:  this needs to be enabled once the monomorphization PR lands --
    for now, there are still polymorphic type definitions of the form type
    Foo<T: ?Sized> = ... in the AST (those will be monomorphized away, eventually) *)
      let _var_is_sized (clause : C.trait_param) =
        let trait = clause.trait.binder_value in
        match trait.generics.types with
        | [] -> failwith "Unexpected empty `Self` from trait clause."
        (* The variable here in C.TVar should be free variable, hence no need to adjust the DB id. *)
        | self :: _ ->
            self = ty
            &&
            let decl = env.get_nth_trait_decl trait.id in
            (* It has the Sized marker, which is of lang_item "sized" *)
            decl.item_meta.lang_item = Some RustcLangItemSized
      in
      let var_is_sized =
        true
        (*List.exists var_is_sized env.generic_params.trait_clauses*)
      in
      if var_is_sized then
        None
      else
        failwith
          "Eurydice does not handle taking metadata from non-Sized type vars, please consider \
           using monomorphized LLBC."
  | C.TPattern (ty, _) -> metadata_typ_of_ty env ty
  | C.TTraitType _ ->
      failwith
        "Eurydice does not handle taking metadata from assoc types, please consider using \
         monomorphized LLBC."
  (* The metadata of a &dyn Trait object is a pointer to its vtable *)
  | C.TDynTrait pred -> Some (K.TBuf (vtable_typ_of_dyn_pred env pred, false))
  | C.TScalar _ | C.TRef (_, _, _) | C.TRawPtr (_, _) | C.TFnPtr _ | C.TFnDef _ | C.TNever -> None
  (* The metadata must not have ptr metadata as they must be Sized. *)
  | C.TPtrMetadata _ -> None
  | C.TError _ -> failwith "Error types to fetch metadata"

(* Translate Charon type &T as a krml type -- this handles special cases
 where address-taking in Rust creates a DST, which we represent as instances
  of the dst_ref type. There are many such cases: slices, &str, etc. *)
and ptr_typ_of_ty (env : env) ~const (ty : Charon.Types.ty) : K.typ =
  (* Handle special cases first *)
  match ty with
  (* Special case to handle slice : &[T] *)
  | TSlice (t, _) -> Builtin.mk_slice ~const (typ_of_ty env t)
  (* Special case to handle &str *)
  | TAdt { builtin = Some TStr; _ } -> Builtin.str_t ~const
  (* Special case to handle DynTrait *)
  | TDynTrait pred ->
      Builtin.mk_dst_ref ~const Builtin.c_void_t (K.TBuf (vtable_typ_of_dyn_pred env pred, false))
  (* General case, all &T is turned to either thin T* or fat Eurydice::DstRef<T,Meta> *)
  | _ -> (
      let typ = typ_of_ty env ty in
      match metadata_typ_of_ty env ty with
      | None -> K.TBuf (typ, const)
      | Some meta -> Builtin.mk_dst_ref ~const typ meta)

and insert_lid_full_generic (env : env) (full_name : K.lident) (name : Charon.Types.name) =
  let item_name, generic =
    let pre, last = Krml.KList.split_at_last name in
    match last with
    | PeInstantiated args -> pure_lid_of_name env pre, (args.binder_value : C.generic_args)
    | _ -> full_name, { C.types = []; regions = []; const_generics = []; trait_refs = [] }
  in
  (* A bare dyn Trait is not a sized value type. Keep its concrete monomorphic
     name rather than reconstructing a fictitious by-value generic argument.
     References and raw pointers still use the ordinary typed vtable path. *)
  let rec unsized_trait_argument = function
    | C.TDynTrait _ -> true
    | C.TPattern (ty, _) -> unsized_trait_argument ty
    | _ -> false
  in
  if List.exists unsized_trait_argument generic.types then
    Hashtbl.replace lid_full_generic full_name (full_name, [], [], [])
  else begin
    let cgs, tys =
      ( List.map (expression_of_const_generic env) generic.const_generics,
        List.map (typ_of_ty env) generic.types )
    in
    if not (Hashtbl.mem lid_full_generic full_name) then
      L.log "AstOfLlbc" "mono name : %a\n repolyed name : %a with cgs %a and tys %a " plid full_name
        plid item_name pexprs cgs ptyps tys;
    Hashtbl.add lid_full_generic full_name (item_name, cgs, tys, [])
  end

and lid_of_name (env : env) (name : Charon.Types.name) : K.lident =
  let lid = pure_lid_of_name env name in
  insert_lid_full_generic env lid name;
  lid

and lid_of_type_decl_id (env : env) (id : C.type_decl_id) =
  let { C.item_meta; _ } = env.get_nth_type id in
  lid_of_name env item_meta.name

and typ_of_ty (env : env) (ty : Charon.Types.ty) : K.typ =
  match ty with
  | TVar var -> K.TBound (lookup_typ env (C.expect_free_var var))
  | TScalar t -> typ_of_scalar_ty env t
  (* C doesn't have an empty type. It's fine to pretend it's unit. *)
  | TNever -> TUnit
  | TDynTrait _ -> failwith "TODO: dyn Trait"
  | TAdt { id; builtin = None; _ } when RustNames.is_m128i env id -> Builtin.m128i
  | TAdt ({ builtin = Some TBox; _ } as tref) ->
      let ({ C.types; _ } : C.generic_args) =
        Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref
      in
      let t =
        match types with
        | [ t ] -> t
        | [ t; C.TAdt allocator ]
          when Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
                 (Charon.NameMatcher.mk_empty_maps ())
                 (Charon.NameMatcher.parse_pattern "alloc::alloc::Global")
                 allocator.id allocator.builtin allocator.generics -> t
        | _ -> failwith "Box should have one type argument"
      in
      ptr_typ_of_ty ~const:false env t
  | TRef (_, t, rk) | TRawPtr (t, rk) ->
      let const = const_of_ref_kind rk in
      ptr_typ_of_ty env ~const t
  | TAdt { id; generics; builtin } when RustNames.is_vec env id builtin generics ->
      (* Recover Vec's element argument from the instantiated declaration name. *)
      let generics =
        match List.rev (env.get_nth_type id).item_meta.name with
        | PeInstantiated binder :: _ -> Charon.Substitute.instantiate_name_generics binder generics
        | _ -> generics
      in
      begin match generics.types with
      | [ t ] | [ t; _ ] -> Builtin.mk_vec (typ_of_ty env t)
      | _ -> failwith "Expected one element type for Vec"
      end
  | TAdt ({ builtin = Some TTuple; _ } as tref) ->
      let ({ C.types = args; const_generics; _ } : C.generic_args) =
        Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref
      in
      assert (const_generics = []);
      begin match args with
      | [] -> TUnit
      | [ t ] -> typ_of_ty env t (* charon issue #205 *)
      | _ -> TTuple (List.map (typ_of_ty env) args)
      end
  | TAdt { id; generics = { types = args; const_generics = generic_args; _ }; builtin = None } ->
      let ts = List.map (typ_of_ty env) args in
      let cgs = List.map (cg_of_const_generic env) generic_args in
      let lid = lid_of_type_decl_id env id in
      K.fold_tapp (lid, ts, cgs)
  | TArray (t, cg, _) -> typ_of_struct_arr env t cg
  | TSlice (t, _) ->
      (* Appears in instantiations of patterns and generics, so we translate it to a placeholder. *)
      TApp (Builtin.derefed_slice, [ typ_of_ty env t ])
  | TAdt { builtin = Some TStr; _ } -> Builtin.deref_str_t
  | TTraitType _ -> failwith ("TODO: TraitTypes " ^ Charon.Print.ty_to_string env.format_env ty)
  | TFnPtr fn_sig ->
      if fn_sig.binder_value.is_variadic then
        failwith "Variadic function pointers are not supported; use direct external C calls";
      let { C.inputs = ts; output = t; _ } = fn_sig.binder_value in
      let typs = List.map (typ_of_ty env) ts in
      let typs =
        match typs with
        | [] -> [ K.TUnit ]
        | typs -> typs
      in
      begin match typ_of_ty env t with
      | TArrow _ ->
          failwith
            "Function pointer `fn` currying is not supported, consider using `&'static dyn Fn` \
             instead."
      | typ -> Krml.Helpers.fold_arrow typs typ
      end
  | TFnDef bound_fn_ref ->
      begin match Charon.Substitute.lookup_fndef_sig env.crate bound_fn_ref with
      | None -> failwith "Missing function declaration"
      | Some fn_sig -> typ_of_ty env (TFnPtr fn_sig)
      end
  | TPattern (ty, _) -> typ_of_ty env ty
  | TPtrMetadata _ ->
      failwith
        "The type-level computation `PtrMetadata(t)` should be handled by Charon, consider using \
         monomorphised LLBC."
  | TError _ -> failwith "Found type error in charon's output"

and typ_of_struct_arr (env : env) (t : C.ty) (cg : C.constant_expr) : K.typ =
  let typ_t = typ_of_ty env t in
  let cg = cg_of_const_generic env cg in
  Builtin.mk_arr typ_t cg

and expression_of_constant_value env (constant : C.constant_expr_kind) : K.expr =
  match constant with
  | CInteger value -> expression_of_integer_value value
  | CBool b -> K.(with_type TBool (EBool b))
  | CStr s ->
      (* A [str] value (not [&str]): only appears in globals, which are then borrowed with their
         length as metadata. *)
      K.(with_type Krml.Checker.c_string (EString s))
  | CChar c -> K.(with_type Builtin.char_t (EConstant (UInt32, string_of_int @@ Uchar.to_int c)))
  | CByteStr lst ->
      let str = List.map (Printf.sprintf "%#x") lst |> String.concat "" in
      K.(with_type Krml.Checker.c_string (EString str))
  | CFloat { C.float_ty; float_value; float_bits = _ } ->
      let w = float_width float_ty in
      K.(with_type (TInt w) (EConstant (w, float_value)))
  | CSizeOf ty ->
      let ty = typ_of_ty env ty in
      K.(
        with_type (TInt SizeT)
          (EApp (Builtin.(expr_of_builtin_t sizeof [ ty ]), [ Krml.Helpers.eunit ])))
  | CAlignOf ty ->
      let ty = typ_of_ty env ty in
      K.(
        with_type (TInt SizeT)
          (EApp (Builtin.(expr_of_builtin_t alignof [ ty ]), [ Krml.Helpers.eunit ])))
  | constant -> failwith ("Unsupported constant value: " ^ C.show_constant_expr_kind constant)

and expression_of_const_generic env (cg : C.constant_expr) =
  match cg.kind with
  | C.CVar var -> expression_of_cg_var_id env (C.expect_free_var var)
  | _ -> expression_of_typed_constant env cg

(** Translate a typed aggregate constant, retaining its concrete storage length. Slice tails get
    sized backing fields; the original DST type is restored when the global place is borrowed.
    Unsupported aggregate kinds are rejected rather than given an invented representation. *)
and expression_of_typed_constant env (constant : C.constant_expr) : K.expr =
  match constant.kind, constant.ty with
  | CTypeId rust_type, TAdt reference
    when (env.get_nth_type reference.id).item_meta.lang_item = Some C.RustcLangItemTypeId ->
      let closed =
        object
          inherit [_] C.iter_ty
          method visit_'r _ _ = ()
          method! visit_TVar _ _ = failwith "TypeId requires a closed Rust type"
          method! visit_CVar _ _ = failwith "TypeId requires closed const arguments"
        end
      in
      closed#visit_ty () rust_type;
      let name =
        match Hashtbl.find_opt type_identity_objects rust_type with
        | Some name -> name
        | None ->
            let name =
              ( [ "Eurydice" ],
                "type_identity_" ^ string_of_int (Hashtbl.length type_identity_objects) )
            in
            Hashtbl.add type_identity_objects rust_type name;
            name
      in
      begin match (env.get_nth_type reference.id).kind with
      | C.Struct [ field ] ->
          begin match field.field_ty with
          | C.TArray ((C.TRawPtr _ as element), { kind = C.CInteger count; _ }, _) ->
              let count = Z.to_int (Charon.Scalars.get_val count) in
              if count <= 0 || count > 16 then
                failwith "Unsupported TypeId pointer-array representation";
              let token_type = K.TBuf (K.TInt UInt8, false) in
              let token = K.with_type token_type (K.EQualified name) in
              let address = K.with_type (K.TBuf (token_type, true)) (K.EAddrOf token) in
              let element = typ_of_ty env element in
              let pointer = K.with_type element (K.ECast (address, element)) in
              let array =
                K.with_type
                  (K.TArray (element, (SizeT, string_of_int count)))
                  (K.EBufCreateL (Stack, List.init count (fun _ -> pointer)))
              in
              let storage = K.with_type (typ_of_ty env field.field_ty) (mk_expr_arr_struct array) in
              K.with_type (typ_of_ty env constant.ty)
                (K.EFlat [ Some (struct_field_name 0 field), storage ])
          | _ -> failwith "TypeId requires its extracted raw-pointer array field"
          end
      | _ -> failwith "TypeId requires its extracted single-field struct"
      end
  | CCast ({ kind = CExternSymbol symbol; _ }, CastTransmute destination), TAdt option
    when destination = constant.ty
         && (env.get_nth_type option.id).item_meta.lang_item = Some C.RustcLangItemOption ->
      let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls option in
      let signature =
        match arguments.types with
        | [ (TFnPtr signature as ty) ]
          when signature.binder_value.abi = C.AbiC && not signature.binder_value.is_variadic ->
            typ_of_ty env ty
        | _ -> failwith "External symbol constants require Option<non-variadic extern C fn>"
      in
      let generic =
        object
          inherit [_] K.reduce
          method private zero = false
          method private plus = ( || )
          method! visit_TBound _ _ = true
          method! visit_CgVar _ _ = true
        end
      in
      if generic#visit_typ () signature then
        failwith "External symbol constants require a closed function signature";
      let key = symbol, signature in
      let name =
        match Hashtbl.find_opt weak_symbol_functions key with
        | Some name -> name
        | None ->
            let name =
              ( [ "Eurydice"; "extern_symbol" ],
                "weak_" ^ Digest.to_hex (Digest.string (Marshal.to_string key [])) )
            in
            Hashtbl.add weak_symbol_functions key name;
            name
      in
      let pointer = K.with_type signature (K.EQualified name) in
      let erased = K.TArrow (K.TUnit, K.TUnit) in
      let address = K.with_type erased (K.ECast (pointer, erased)) in
      let null = K.with_type erased K.EBufNull in
      let absent =
        K.with_type K.TBool
          (K.EApp (Builtin.expr_of_builtin Builtin.function_pointer_equal, [ address; null ]))
      in
      let output = typ_of_ty env constant.ty in
      K.with_type output
        (K.EIfThenElse
           ( absent,
             K.with_type output (K.ECons ("None", [])),
             K.with_type output (K.ECons ("Some", [ pointer ])) ))
  | CRawMemory (_ :: _ as bytes), TAdt reference
    when (env.get_nth_type reference.id).item_meta.lang_item = Some C.RustcLangItemMaybeUninit
         && List.for_all (( = ) C.Uninit) bytes ->
      let declaration = env.get_nth_type reference.id in
      let matching_layout (_, (layout : C.layout)) =
        match layout.size.chosen with
        | Some (C.SizeExprConstant { kind = C.CInteger count; _ }) ->
            Z.equal (Charon.Scalars.get_val count) (Z.of_int (List.length bytes))
        | _ -> false
      in
      if declaration.layout = [] || not (List.for_all matching_layout declaration.layout) then
        failwith "Uninitialized MaybeUninit constant requires a matching known storage size";
      begin match declaration.kind with
      | C.Union fields ->
          let member =
            List.find_opt
              (fun (_, (field : C.field)) ->
                let field_type =
                  C.tsubst
                    (List.map
                       (fun (constant : C.constant_expr) -> constant.kind)
                       reference.generics.const_generics)
                    reference.generics.types field.field_ty
                in
                typ_of_ty env field_type = K.TUnit)
              (List.mapi (fun index field -> index, field) fields)
          in
          begin match member with
          | Some (index, field) ->
              (* Initialize the valid unit union member, never an uninitialized T payload. *)
              K.with_type (typ_of_ty env constant.ty)
                (K.EFlat [ Some (struct_field_name index field), Krml.Helpers.eunit ])
          | None -> failwith "MaybeUninit constant requires an extracted unit union member"
          end
      | _ -> failwith "MaybeUninit constant requires its extracted union definition"
      end
  | CRawMemory (_ :: _ as bytes), TAdt reference
    when (env.get_nth_type reference.id).item_meta.lang_item = Some C.RustcLangItemMaybeUninit
         && List.for_all
              (function
                | C.Value _ -> true
                | _ -> false)
              bytes ->
      (* CTFE need not remember a union's active field. Reconstruct only integer storage and
         transparent standard wrappers, never reinterpret arbitrary aggregate layouts or pointers. *)
      let target =
        match env.crate.target_information with
        | (_, target) :: rest
          when List.for_all
                 (fun (_, (other : C.target_info)) ->
                   other.target_pointer_size = target.target_pointer_size
                   && other.is_little_endian = target.is_little_endian)
                 rest -> target
        | _ -> failwith "Initialized raw storage requires a consistent target representation"
      in
      let integer_bytes integer =
        match integer with
        | C.Signed C.Isize | C.Unsigned C.Usize -> target.target_pointer_size
        | _ -> Krml.Constant.bytes_of_width (width_of_integer_type integer)
      in
      let transparent_field (reference : C.type_decl_ref) =
        let declaration = env.get_nth_type reference.C.id in
        match declaration.item_meta.lang_item, declaration.kind with
        | (Some C.RustcLangItemManuallyDrop | Some C.RustcLangItemMaybeDangling), C.Struct [ field ]
          ->
            begin match
              Charon.Substitute.type_decl_get_instantiated_field_types declaration None
                reference.generics
            with
            | [ ty ] -> struct_field_name 0 field, ty
            | _ -> failwith "Raw storage wrapper requires one instantiated field"
            end
        | _ -> failwith "Unsupported initialized raw storage wrapper"
      in
      let rec size = function
        | C.TScalar (C.TInteger (Signed I128 | Unsigned U128)) ->
            failwith "Initialized raw i128 storage is not supported"
        | C.TScalar (C.TInteger integer) -> integer_bytes integer
        | C.TArray (element, { kind = C.CInteger count; _ }, _) ->
            let count = Charon.Scalars.get_val count in
            let bytes = Z.mul count (Z.of_int (size element)) in
            if Z.sign bytes < 0 || not (Z.fits_int bytes) then
              failwith "Initialized raw array size exceeds supported storage";
            Z.to_int bytes
        | C.TAdt reference -> size (snd (transparent_field reference))
        | _ -> failwith "Initialized raw storage requires integers or integer arrays"
      in
      let rec decode ty bytes =
        if size ty <> List.length bytes then
          failwith "Initialized raw storage size does not match its payload";
        match ty with
        | C.TScalar (C.TInteger integer) ->
            let bytes =
              if target.is_little_endian then
                List.rev bytes
              else
                bytes
            in
            let value =
              List.fold_left
                (fun word -> function
                  | C.Value byte when byte >= 0 && byte <= 255 ->
                      Z.add (Z.shift_left word 8) (Z.of_int byte)
                  | _ -> failwith "Initialized raw storage requires concrete bytes")
                Z.zero bytes
            in
            let bits = 8 * integer_bytes integer in
            let value =
              if Charon.Scalars.integer_type_is_signed integer && Z.testbit value (bits - 1) then
                Z.sub value (Z.shift_left Z.one bits)
              else
                value
            in
            begin match
              Charon.Scalars.mk_integer_value target.target_pointer_size integer value
            with
            | Ok value -> expression_of_integer_value value
            | Error () -> failwith "Initialized raw integer is out of range"
            end
        | C.TArray (element, { kind = C.CInteger count; _ }, _) ->
            let count = Z.to_int (Charon.Scalars.get_val count) in
            let rec elements count bytes =
              if count = 0 then
                []
              else
                let initial, rest = Krml.KList.split (size element) bytes in
                decode element initial :: elements (count - 1) rest
            in
            let array =
              K.with_type
                (K.TArray (typ_of_ty env element, (SizeT, string_of_int count)))
                (K.EBufCreateL (Stack, elements count bytes))
            in
            K.with_type (typ_of_ty env ty) (mk_expr_arr_struct array)
        | C.TAdt reference ->
            let field, inner = transparent_field reference in
            K.with_type (typ_of_ty env ty) (K.EFlat [ Some field, decode inner bytes ])
        | _ -> failwith "Unsupported initialized raw payload"
      in
      let declaration = env.get_nth_type reference.id in
      if
        declaration.layout = []
        || not
             (List.for_all
                (fun (_, (layout : C.layout)) ->
                  match layout.size.chosen with
                  | Some (C.SizeExprConstant { kind = C.CInteger count; _ }) ->
                      Z.equal (Charon.Scalars.get_val count) (Z.of_int (List.length bytes))
                  | _ -> false)
                declaration.layout)
      then
        failwith "Initialized MaybeUninit requires a matching known Rust storage size";
      begin match declaration.kind with
      | C.Union fields ->
          let types =
            Charon.Substitute.type_decl_get_instantiated_field_types declaration None
              reference.generics
          in
          begin match
            List.mapi (fun index field -> index, field, List.nth types index) fields
            |> List.find_opt (fun (_, _, ty) -> typ_of_ty env ty <> K.TUnit)
          with
          | Some (index, field, ty) ->
              K.with_type (typ_of_ty env constant.ty)
                (K.EFlat [ Some (struct_field_name index field), decode ty bytes ])
          | None -> failwith "Initialized MaybeUninit requires its extracted value field"
          end
      | _ -> failwith "Initialized MaybeUninit requires its extracted union definition"
      end
  | CRawMemory [], ty ->
      begin match empty_memory_constant env [] ty with
      | Some value -> value
      | None -> failwith "Empty raw memory requires a known inhabited zero-sized aggregate"
      end
  | CFnPtr ({ kind = Fun id; generics } as pointer), TFnPtr _ ->
      (* Closed mono function references need no dictionary or generic application. Builtin macros
         can have a different ABI and must not be materialized as native function addresses. *)
      let declaration = env.get_nth_function id in
      if
        generics.types <> [] || generics.const_generics <> [] || generics.trait_refs <> []
        || declaration.generics.types <> []
        || declaration.generics.const_generics <> []
        || declaration.generics.trait_clauses <> []
        || List.exists
             (fun (pattern, _) -> match_fn_ptr env pattern pointer)
             (RustNames.known_builtins !Options.no_const)
      then
        failwith "Constant function pointers require a closed native function signature";
      K.with_type (typ_of_ty env constant.ty)
        (K.EQualified (lid_of_name env declaration.item_meta.name))
  | CCast (({ kind = CFnPtr _; _ } as function_pointer), CastRawPtr (TRawPtr _ as destination)), _
    when destination = constant.ty ->
      (* Charon stores erased mono vtable shims as raw pointers and restores their exact call-site
         signature before dispatch. Retain the address; never call through the erased type. *)
      let pointer = expression_of_typed_constant env function_pointer in
      let output = typ_of_ty env destination in
      K.with_type output (K.ECast (pointer, output))
  | ( CPtr
        ( pointer_kind,
          { global_place_kind = GlobalPlaceGlobal (ProvGlobal { id; generics }); _ },
          None ),
      TRawPtr (target, target_kind) )
    when pointer_kind = target_kind && generics.types = [] && generics.const_generics = []
         && generics.trait_refs = []
         && metadata_typ_of_ty env target = None ->
      let global = env.get_nth_global id in
      if
        Option.is_some (Charon.GAstUtils.init_fun_id_of_global global)
        || Option.is_some (extern_symbol_constant global.value)
        || erase_cast_regions target <> erase_cast_regions global.ty
      then
        failwith "Constant pointer requires directly addressable matching global storage";
      let storage =
        let ty =
          match Hashtbl.find_opt provenance_global_storage id with
          | Some value -> value.C.ty
          | None -> global.ty
        in
        K.with_type (typ_of_ty env ty) (K.EQualified (lid_of_name env global.item_meta.name))
      in
      let address = K.with_type (K.TBuf (storage.typ, true)) (K.EAddrOf storage) in
      let output = typ_of_ty env constant.ty in
      if output = address.typ then
        address
      else
        K.with_type output (K.ECast (address, output))
  | CCast (source, CastRawPtr destination), _ when destination = constant.ty ->
      let source = expression_of_typed_constant env source in
      let output = typ_of_ty env destination in
      begin match source.typ, output with
      | K.TBuf _, K.TBuf _ ->
          if source.typ = output then
            source
          else
            K.with_type output (K.ECast (source, output))
      | _ -> failwith "Constant object pointer casts require thin source and destination pointers"
      end
  | ( CRef
        ( { global_place_kind = GlobalPlaceGlobal (ProvGlobal { id; generics }); _ },
          Some (MetaLength length) ),
      TRef (_, TSlice (element, _), RShared) )
    when generics.types = [] && generics.const_generics = [] && generics.trait_refs = [] ->
      let global = env.get_nth_global id in
      let storage =
        match global.ty, length.kind with
        | TArray (source, { kind = CInteger capacity; _ }, _), CInteger count
          when erase_cast_regions source = erase_cast_regions element
               && Z.sign (Charon.Scalars.get_val count) >= 0
               && Z.leq (Charon.Scalars.get_val count) (Charon.Scalars.get_val capacity)
               && Option.is_none (Charon.GAstUtils.init_fun_id_of_global global) ->
            K.with_type (typ_of_ty env global.ty)
              (K.EQualified (lid_of_name env global.item_meta.name))
        | _ -> failwith "Constant slice reference requires defined matching array storage"
      in
      (* The array wrapper contains only its data field, at offset zero. Preserve the global's
         address and explicit metadata; do not copy storage into a temporary compound literal. *)
      let address = K.with_type (K.TBuf (storage.typ, true)) (K.EAddrOf storage) in
      let pointer_type = K.TBuf (typ_of_ty env element, true) in
      let pointer = K.with_type pointer_type (K.ECast (address, pointer_type)) in
      K.with_type (typ_of_ty env constant.ty)
        (K.EFlat [ Some "ptr", pointer; Some "meta", expression_of_typed_constant env length ])
  | ( CRef ({ global_place_kind = GlobalPlaceGlobal (ProvGlobal { id; generics }); _ }, None),
      TRef (_, target, RShared) )
    when generics.types = [] && generics.const_generics = [] && generics.trait_refs = []
         && metadata_typ_of_ty env target = None ->
      (* Shared thin references to defined globals retain address identity. DST metadata, projected
         provenance, generic globals and initializer-function storage are not guessed here. *)
      let global = env.get_nth_global id in
      if
        Option.is_some (Charon.GAstUtils.init_fun_id_of_global global)
        || Option.is_some (extern_symbol_constant global.value)
        || erase_cast_regions target <> erase_cast_regions global.ty
      then
        failwith "Constant reference requires directly addressable matching global storage";
      let value =
        let ty =
          match Hashtbl.find_opt provenance_global_storage id with
          | Some value -> value.C.ty
          | None -> global.ty
        in
        K.with_type (typ_of_ty env ty) (K.EQualified (lid_of_name env global.item_meta.name))
      in
      let pointer = K.with_type (K.TBuf (value.typ, true)) (K.EAddrOf value) in
      let output = typ_of_ty env constant.ty in
      if pointer.typ = output then
        pointer
      else
        K.with_type output (K.ECast (pointer, output))
  | (CSizeOf _ | CAlignOf _), _ ->
      let value = expression_of_constant_value env constant.kind in
      let typ = typ_of_ty env constant.ty in
      if typ = value.K.typ then
        value
      else
        K.with_type typ (K.ECast (value, typ))
  | CArray values, (TArray (elem, _, _) | TSlice (elem, _)) ->
      let values = List.map (expression_of_typed_constant env) values in
      let array =
        K.with_type
          (K.TArray (typ_of_ty env elem, (SizeT, string_of_int (List.length values))))
          (K.EBufCreateL (Stack, values))
      in
      begin match constant.ty with
      | TArray _ -> K.with_type (typ_of_ty env constant.ty) (mk_expr_arr_struct array)
      | _ -> array
      end
  | CAdt (None, values), TAdt { builtin = Some TTuple; _ } ->
      begin match List.map (expression_of_typed_constant env) values with
      | [] -> K.with_type K.TUnit K.EUnit
      | [ value ] -> value
      | values -> K.with_type (K.TTuple (List.map (fun e -> e.K.typ) values)) (K.ETuple values)
      end
  | CAdt (Some variant, []), TAdt { id; builtin = None; _ } ->
      let decl = env.get_nth_type id in
      begin match decl.kind with
      | Enum variants when List.for_all (fun (variant : C.variant) -> variant.fields = []) variants
        ->
          let variant = C.VariantId.nth variants variant in
          let name = lid_of_name env decl.item_meta.name in
          K.with_type (typ_of_ty env constant.ty) (K.EEnum (mk_enum_case name variant.variant_name))
      | _ -> expression_of_constant_value env constant.kind
      end
  | CAdt (None, values), TAdt { id; builtin = None; _ } ->
      let decl = env.get_nth_type id in
      begin match decl.kind with
      | Struct fields ->
          if List.length fields <> List.length values then
            failwith "constant struct has an inconsistent number of fields";
          let expressions = List.map (expression_of_typed_constant env) values in
          let fields =
            List.mapi
              (fun i field -> Some (struct_field_name i field), List.nth expressions i)
              fields
          in
          let original = typ_of_ty env constant.ty in
          let changed =
            List.exists2
              (fun (value : C.constant_expr) e -> typ_of_ty env value.ty <> e.K.typ)
              values expressions
          in
          let typ =
            if not changed then
              original
            else
              let field_types = List.map (fun (name, e) -> name, (e.K.typ, true)) fields in
              let key = original, field_types in
              let lid =
                match Hashtbl.find_opt constant_storage_types key with
                | Some lid -> lid
                | None ->
                    let prefix, name = lid_of_name env decl.item_meta.name in
                    let suffix = Digest.to_hex (Digest.string (Marshal.to_string key [])) in
                    let lid = prefix, name ^ "_constant_storage_" ^ suffix in
                    Hashtbl.add constant_storage_types key lid;
                    constant_storage_decls :=
                      K.DType (lid, [ Private ], 0, 0, K.Flat field_types)
                      :: !constant_storage_decls;
                    lid
              in
              K.TQualified lid
          in
          K.with_type typ (K.EFlat fields)
      | _ -> expression_of_constant_value env constant.kind
      end
  | _ -> expression_of_constant_value env constant.kind

(** A raw allocation may have a unique typed, immutable callback-table view. Emit the table itself,
    so C stores genuine function pointers rather than guessed integer bytes or an aliasing wrapper.
*)
and expression_of_global_constant env id : K.expr =
  match Hashtbl.find_opt provenance_global_storage id with
  | Some value -> expression_of_typed_constant env value
  | None -> expression_of_typed_constant env (env.get_nth_global id).value

(** Construct an inhabited value for empty raw memory only from known zero-sized components. Unit,
    empty arrays, tuples, structs and unions with an inhabited member are supported. Never, opaque
    layouts, recursive cycles and nonempty raw bytes are not guessed or zero-filled. *)
and empty_memory_constant env seen ty =
  if List.mem ty seen then
    None
  else
    let seen = ty :: seen in
    let all values =
      List.fold_right
        (fun value rest ->
          match value, rest with
          | Some value, Some rest -> Some (value :: rest)
          | _ -> None)
        values (Some [])
    in
    let make node = Some (K.with_type (typ_of_ty env ty) node) in
    match ty with
    | C.TArray (_, { kind = CInteger count; _ }, _)
      when Z.equal (Charon.Scalars.get_val count) Z.zero ->
        Some (expression_of_typed_constant env { C.kind = C.CArray []; ty })
    | C.TAdt ({ builtin = Some TTuple; _ } as reference) ->
        let generics = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        Option.map
          (function
            | [] -> Krml.Helpers.eunit
            | [ value ] -> value
            | values -> K.with_type (typ_of_ty env ty) (K.ETuple values))
          (all (List.map (empty_memory_constant env seen) generics.types))
    | C.TAdt { id; generics; builtin = None } ->
        let declaration = env.get_nth_type id in
        let zero_layout (_, (layout : C.layout)) =
          match layout.size.chosen with
          | Some (C.SizeExprConstant { kind = C.CInteger count; _ }) ->
              Z.equal (Charon.Scalars.get_val count) Z.zero
          | _ -> false
        in
        if declaration.layout = [] || not (List.for_all zero_layout declaration.layout) then
          None
        else
          let field_value (field : C.field) =
            let ty =
              C.tsubst
                (List.map
                   (fun (constant : C.constant_expr) -> constant.kind)
                   generics.const_generics)
                generics.types field.field_ty
            in
            empty_memory_constant env seen ty
          in
          begin match declaration.kind with
          | C.Struct fields ->
              Option.bind
                (all (List.map field_value fields))
                (fun values ->
                  make
                    (K.EFlat
                       (List.mapi
                          (fun index value ->
                            Some (struct_field_name index (List.nth fields index)), value)
                          values)))
          | C.Union fields ->
              let members =
                List.filter_map
                  (fun (index, field) ->
                    Option.map
                      (fun value -> Some (struct_field_name index field), value)
                      (field_value field))
                  (List.mapi (fun index field -> index, field) fields)
              in
              (* A direct unit member can be erased later; prefer an addressable aggregate
                 member so an empty array keeps its designated initializer. *)
              let stored, units =
                List.partition (fun (_, value) -> value.K.typ <> K.TUnit) members
              in
              begin match stored @ units with
              | member :: _ -> make (K.EFlat [ member ])
              | [] -> None
              end
          | _ -> None
          end
    | _ -> None

(** Aggregate constants need addressable static storage. Scalar and string constants keep the
    existing inline path so ordinary generated output is unchanged. *)
and is_aggregate_constant (constant : C.constant_expr) =
  match constant.kind with
  | CArray _ | CAdt _ -> true
  | _ -> false

let maybe_cg_array (env : env) (t : C.ty) (cg : C.constant_expr) =
  match cg.kind with
  | CInteger _ -> K.TArray (typ_of_ty env t, constant_of_integer_value (assert_cg_integer cg))
  | CVar var ->
      let id, cg_t = lookup_cg_in_types env (C.expect_free_var var) in
      assert (cg_t = K.TInt SizeT);
      K.TCgArray (typ_of_ty env t, id)
  | _ -> failwith "TODO: CgGlobal"

(* Environment: expressions *)

let push_cg_binder env (t : C.const_generic_param) =
  {
    env with
    cg_binders = (t.index, typ_of_ty env t.ty) :: env.cg_binders;
    binders = (ConstGenericVar t.index, typ_of_ty env t.ty) :: env.binders;
  }

let push_cg_binders env (ts : C.const_generic_param list) = List.fold_left push_cg_binder env ts

let push_binder env (t : C.local) =
  { env with binders = (Var (t.index, t.local_ty), typ_of_ty env t.local_ty) :: env.binders }

let push_binders env (ts : C.local list) = List.fold_left push_binder env ts

(* Clause binders, which only appear as function parameters, and hold an unknown
   trait method (dictionary-style). *)
let push_clause_binder env b = { env with binders = b :: env.binders }
let push_clause_binders env bs = List.fold_left push_clause_binder env bs

(* Lifetimes do not affect which runtime dictionary a clause refers to. *)
let rec same_clause (a : C.trait_ref_kind) (b : C.trait_ref_kind) =
  match a, b with
  | Clause (id1, _), Clause (id2, _) -> id1 = id2
  | ParentClause (parent1, id1, _), ParentClause (parent2, id2, _) ->
      id1 = id2 && same_clause parent1.kind parent2.kind
  | _ -> false

let lookup_clause_method env clause_id method_id =
  let i, (v, t) =
    try
      findi
        (function
          | TraitClauseMethod { clause_id = clause_id2; method_id = method_id2; _ }, _ ->
              same_clause clause_id2 clause_id && method_id2 = method_id
          | _ -> false)
        env.binders
    with Not_found ->
      Krml.KPrint.bprintf "Error looking up %s.%s\n" (C.show_trait_ref_kind clause_id)
        (C.show_trait_method_id method_id);
      raise Not_found
  in
  i, t, assert_trait_clause_method v

let lookup_clause_constant env clause_id trait_id const_id =
  let i, (_, t) =
    try
      findi
        (function
          | TraitClauseConstant { clause_id = clause_id2; const_id = const_id2; _ }, _ ->
              same_clause clause_id2 clause_id && const_id2 = const_id
          | _ -> false)
        env.binders
    with Not_found ->
      let name = Charon.GAstUtils.get_assoc_const_name env.crate trait_id const_id in
      Krml.KPrint.bprintf "Error looking up %s.%s\n" (C.show_trait_ref_kind clause_id) name;
      raise Not_found
  in
  i, t

(** Translation of expressions (statements, operands, rvalues, places) *)

let uu =
  let r = ref 0 in
  fun () ->
    let suffix = string_of_int !r in
    incr r;
    "uu____" ^ suffix

let binder_of_var (env : env) (l : C.local) : K.binder =
  let name = Option.value ~default:(uu ()) l.name in
  let meta =
    match name with
    | "left_val" | "right_val" -> [ K.AttemptInline ]
    | _ -> []
  in
  let binder = Krml.Helpers.fresh_binder ~mut:true name (typ_of_ty env l.local_ty) in
  { binder with node = { binder.node with meta = meta @ binder.node.meta } }

let find_nth_variant (env : env) (typ : C.type_decl_id) (var : C.variant_id) =
  match env.get_nth_type typ with
  | { kind = Enum variants; _ } -> Charon.Types.VariantId.nth variants var
  | _ -> failwith "impossible: type is not a variant"

let rec with_locals (env : env) (t : K.typ) (locals : C.local list) (k : env -> 'a) : 'a =
  match locals with
  | [] -> k env
  | l :: locals ->
      let env = push_binder env l in
      let b = binder_of_var env l in
      K.(with_type t (ELet (b, Krml.Helpers.any, with_locals env t locals k)))

let has_unresolved_generic (ty : K.typ) : bool =
  object
    inherit [_] Krml.Ast.reduce
    method zero = false
    method plus = ( || )
    method! visit_TBound _ _ = true
  end
    #visit_typ false ty

let rec expression_of_place ?(addressable = false) (env : env) (p : C.place) : K.expr =
  (* We construct a target expression. Callers may still use the original type to tell arrays
     and references apart, since their *uses* (e.g. addr-of) compile in a type-directed way based on
     the *original* rust type *)
  match p.kind with
  | PlaceLocal var_id ->
      let i, t = lookup env var_id in
      K.(with_type t (EBound i))
  | PlaceGlobal { id; _ } when Option.is_some (extern_symbol_constant (env.get_nth_global id).value)
    ->
      if addressable then
        failwith "Taking the address of a linkage-static value is not supported";
      expression_of_typed_constant env (env.get_nth_global id).value
  | PlaceGlobal { id; _ }
    when Option.is_none (Charon.GAstUtils.init_fun_id_of_global (env.get_nth_global id)) ->
      let global = env.get_nth_global id in
      if Hashtbl.mem provenance_global_storage id then
        failwith "Typed provenance storage cannot be copied as its original raw aggregate";
      if is_aggregate_constant global.value then
        let storage = expression_of_typed_constant env global.value in
        let e = K.with_type storage.typ (K.EQualified (lid_of_name env global.item_meta.name)) in
        let original = typ_of_ty env p.ty in
        if original = storage.typ then
          e
        else
          let ptr_t = K.TBuf (original, true) in
          let ptr = K.ECast (K.with_type (K.TBuf (storage.typ, true)) (K.EAddrOf e), ptr_t) in
          Krml.Helpers.mk_deref ~const:true original ptr
      else if
        match global.value.kind with
        | CStr _ | CByteStr _ -> true
        | _ -> false
      then
        expression_of_typed_constant env global.value
      else if
        addressable
        ||
        match global.global_kind with
        | Static _ | VTableGlobal -> true
        | NamedConst | AnonConst -> false
      then
        (* Borrow the original storage, not an inlined scalar initializer whose address would
           belong to a fresh temporary. Ordinary value reads retain their existing inline path. *)
        K.with_type (typ_of_ty env p.ty) (K.EQualified (lid_of_name env global.item_meta.name))
      else
        expression_of_typed_constant env global.value
  | PlaceGlobal { id; _ } ->
      let global = env.get_nth_global id in
      K.with_type (typ_of_ty env p.ty) (K.EQualified (lid_of_name env global.item_meta.name))
  | PlaceProjection (sub_place, PtrMetadata) -> begin
      let e = expression_of_place env sub_place in
      match e.typ with
      | TApp (lid, [ _; meta_ty ]) when is_dst_ref lid ->
          (* XXX need to adjust *)
          K.(with_type meta_ty (EField (e, "meta")))
      (* In cases like `PtrMetadata(T)` when `T` is a type variable or some types with unresolved type variable,
       We cannot tell the correct metadata type from it until fully monomorphized.
       But we can surely rely on monomorphized LLBC, and we ignore handling such cases in Eurydice. *)
      | ty when has_unresolved_generic ty ->
          failwith
            "Eurydice do not handle ptr-metadata for generic types. Consider using monomorphized \
             LLBC."
      (* Otherwise, fetching ptr-metadata from a non-DST simply results in `()`
       When a type is fully resolved and it is not `Eurydice::DstRef`, we can be confident that it is not a DST. *)
      | _ -> K.with_type TUnit K.EUnit
    end
  | PlaceProjection (sub_place, pe) -> begin
      (* Can't evaluate this here because of the special case for DSTs. *)
      let sub_e = lazy (expression_of_place ~addressable env sub_place) in
      let ( !* ) = Lazy.force in
      (* L.log "AstOfLlbc" "e=%a\nty=%s\npe=%s\n" pexpr sub_e (C.show_ty sub_place.ty) *)
      (*   (C.show_projection_elem pe); *)
      match pe, sub_place, sub_place.ty with
      | Offset (offset, in_bounds, _, _), _, _ ->
          let base =
            match sub_place.kind with
            | PlaceProjection (pointer, C.Deref) -> expression_of_place env pointer
            | _ ->
                let value = expression_of_place ~addressable:true env sub_place in
                K.with_type (K.TBuf (value.typ, false)) (K.EAddrOf value)
          in
          let const =
            match base.typ with
            | K.TBuf (_, const) -> const
            | _ -> fail "Offset projection requires a sized base pointer"
          in
          let offset = expression_of_projection_operand env offset in
          let result_type = typ_of_ty env p.ty in
          let pointer_type = K.TBuf (result_type, const) in
          let pointer =
            if in_bounds then
              let builtin = Builtin.pointer_offset const in
              let void_pointer = K.TBuf (Builtin.c_void_t, const) in
              let address = K.with_type void_pointer (K.ECast (base, void_pointer)) in
              let bytes = K.with_type (K.TInt PtrdiffT) (K.ECast (offset, K.TInt PtrdiffT)) in
              let function_ = K.with_type builtin.typ (K.EQualified builtin.name) in
              let result = K.with_type void_pointer (K.EApp (function_, [ address; bytes ])) in
              K.with_type pointer_type (K.ECast (result, pointer_type))
            else
              let address = K.with_type (K.TInt SizeT) (K.ECast (base, K.TInt SizeT)) in
              let bytes = K.with_type (K.TInt SizeT) (K.ECast (offset, K.TInt SizeT)) in
              let addition = Krml.Helpers.mk_op Krml.Constant.Add (K.TInt SizeT) in
              let result = K.with_type (K.TInt SizeT) (K.EApp (addition, [ address; bytes ])) in
              K.with_type pointer_type (K.ECast (result, pointer_type))
          in
          K.with_type result_type (K.EBufRead (pointer, Krml.Helpers.zero_usize))
      | ProjIndex (offset, from_end), _, _ ->
          let buffer, elem_t, len = buffer_of_place env sub_place in
          let offset = expression_of_projection_operand env offset in
          let offset =
            if from_end then
              let typ = Krml.Helpers.fold_arrow [ len.typ; offset.typ ] len.typ in
              let sub = K.with_type typ (K.EOp (Sub, len.typ)) in
              K.with_type len.typ (K.EApp (sub, [ len; offset ]))
            else
              offset
          in
          K.with_type elem_t (K.EBufRead (buffer, offset))
      | Subslice (from, _, _), _, _ ->
          (* The enclosing borrow carries the subslice length as pointer metadata. The place itself
             only needs to identify its first element. *)
          let buffer, elem_t, _ = buffer_of_place env sub_place in
          let from = expression_of_projection_operand env from in
          K.with_type elem_t (K.EBufRead (buffer, from))
      (* slices simply cannot be dereferenced into places which have unknown size.
         They are supposed to be reborrowed again directly after the deref which is handled in expression_of_rvalue *)
      | C.Deref, _, TRef (_, TSlice _, _) | C.Deref, _, TRawPtr (TSlice _, _) -> assert false
      | C.Deref, _, (TRawPtr _ | TRef _ | TAdt { builtin = Some TBox; _ }) ->
          (* All types represented as a pointer at run-time, compiled to a C pointer *)
          begin match !*sub_e.K.typ with
          | TBuf (t_pointee, _) ->
              let const =
                match sub_place.ty with
                | TRawPtr (_, k) | TRef (_, _, k) -> const_of_ref_kind k
                | _ -> false
              in
              Krml.Helpers.(mk_deref ~const t_pointee !*sub_e.K.node)
          | t ->
              L.log "AstOfLlbc" "UNHANDLED DEREFERENCE\ne=%a\nt=%a\nty=%s\npe=%s\n" pexpr !*sub_e
                ptyp t (C.show_ty sub_place.ty) (C.show_projection_elem pe);
              failwith "unhandled dereference"
          end
      | ( Field (None, field_id),
          { kind = PlaceProjection (sub_place, C.Deref); _ },
          C.TAdt { id = typ_id; builtin = None; _ } ) ->
          let field_name = lookup_field env typ_id field_id in
          let sub_e = expression_of_place env sub_place in
          let place_typ = typ_of_ty env p.ty in
          let const =
            match sub_place.ty with
            | TRawPtr (_, k) | TRef (_, _, k) -> const_of_ref_kind k
            | _ -> false
          in
          begin match sub_e.K.typ with
          | K.TApp (dst_ref_hd, [ dst_t; _meta ]) when is_dst_ref dst_ref_hd ->
              (* getting field from a fat pointer of DST  *)
              (* XXX need to adjust *)
              K.with_type place_typ (K.EField (mk_dst_deref env dst_t sub_e, field_name))
          | _ ->
              (* Same as below *)
              K.with_type place_typ
                (K.EField
                   ( Krml.Helpers.(
                       mk_deref ~const (Krml.Helpers.assert_tbuf_or_tarray sub_e.K.typ) sub_e.K.node),
                     field_name ))
          end
      | Field (variant_id, field_id), _, C.TAdt { id = typ_id; builtin = None; _ } -> begin
          let place_typ = typ_of_ty env p.ty in
          match variant_id with
          | None ->
              let field_name = lookup_field env typ_id field_id in
              K.with_type place_typ (K.EField (!*sub_e, field_name))
          | Some variant_id ->
              let variant = find_nth_variant env typ_id variant_id in
              let field_id = C.FieldId.to_int field_id in
              let field = List.nth variant.fields field_id in
              let b = Krml.Helpers.fresh_binder (variant_field_name field_id field) place_typ in
              K.with_type place_typ
                K.(
                  EMatch
                    ( Unchecked,
                      !*sub_e,
                      [
                        ( [ b ],
                          with_type !*sub_e.typ
                            (PCons
                               ( variant.C.variant_name,
                                 List.init (List.length variant.fields) (fun i ->
                                     if i = field_id then
                                       with_type place_typ (PBound 0)
                                     else
                                       with_type TAny PWild) )),
                          with_type place_typ (EBound 0) );
                      ] ))
        end
      | Field (None, i), _, C.TAdt ({ builtin = Some TTuple; _ } as tref) ->
          let ({ C.types = tys; const_generics = cgs; _ } : C.generic_args) =
            Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref
          in
          let place_typ = typ_of_ty env p.ty in
          assert (cgs = []);
          (* match e with (_, ..., _, x, _, ..., _) -> x *)
          let i = Charon.Types.FieldId.to_int i in
          if List.length tys = 1 then begin
            assert (i = 0);
            (* Normalized one-element tuple *)
            !*sub_e
          end
          else
            let ts =
              match !*sub_e.typ with
              | TTuple ts -> ts
              | _ -> assert false
            in
            assert (List.length ts = List.length tys);
            let binders = [ Krml.Helpers.fresh_binder (uu ()) place_typ ] in
            let pattern =
              K.with_type !*sub_e.typ
                (K.PTuple
                   (List.mapi
                      (fun i' t ->
                        K.with_type t
                          (if i = i' then
                             K.PBound 0
                           else
                             PWild))
                      ts))
            in
            let expr = K.with_type place_typ (K.EBound 0) in
            K.with_type place_typ (K.EMatch (Unchecked, !*sub_e, [ binders, pattern, expr ]))
      (* | PlaceProjection () *)
      | _ -> fail "unexpected / ill-typed projection"
    end

and buffer_of_place (env : env) (p : C.place) : K.expr * K.typ * K.expr =
  match p.ty, p.kind with
  | TArray (t, cg, _), _ ->
      let elem_t = typ_of_ty env t in
      let array = expression_of_place env p in
      let buffer_t = maybe_cg_array env t cg in
      let buffer = K.with_type buffer_t (K.EField (array, "data")) in
      buffer, elem_t, expression_of_const_generic env cg
  | TSlice (t, _), _ ->
      let elem_t = typ_of_ty env t in
      let slice =
        match dst_reference_of_place env p with
        | Some slice -> slice
        | None -> fail "expected a slice place, got `%s`" (C.show_place p)
      in
      let const =
        match slice.typ with
        | TApp (lid, _) when lid = Builtin.dst_ref_shared -> true
        | TApp (lid, _) when lid = Builtin.dst_ref_mut -> false
        | _ -> fail "expected a slice reference, got %a" ptyp slice.typ
      in
      let buffer =
        match p.kind with
        | PlaceProjection (_, Deref) -> K.EField (slice, "ptr")
        | _ ->
            let place = expression_of_place env p in
            K.ECast (place, K.TBuf (elem_t, const))
      in
      let buffer = K.with_type (K.TBuf (elem_t, const)) buffer in
      let len = K.with_type Krml.Helpers.usize (K.EField (slice, "meta")) in
      buffer, elem_t, len
  | _ -> fail "expected an array or slice place, got `%s`" (C.show_place p)

and dst_reference_of_place (env : env) (p : C.place) : K.expr option =
  match p.kind with
  | PlaceProjection (reference, Deref) ->
      let reference = expression_of_place env reference in
      begin match reference.typ with
      | TApp (lid, _) when is_dst_ref lid -> Some reference
      | _ -> None
      end
  | PlaceProjection (parent, Field _) -> dst_reference_of_place env parent
  | _ -> None

and expression_of_projection_operand (env : env) (operand : C.operand) : K.expr =
  match operand with
  | Copy p | Move p -> expression_of_place env p
  | Constant { kind = CVar var; _ } -> expression_of_cg_var_id env (C.expect_free_var var)
  | Constant ({ kind = CSizeOf _ | CAlignOf _; _ } as constant) ->
      expression_of_typed_constant env constant
  | Constant
      ({ kind = CFnPtr _ | CCast _ | CRef _ | CPtr _ | CRawMemory _ | CTypeId _; _ } as constant) ->
      expression_of_typed_constant env constant
  | Constant { kind; _ } -> expression_of_constant_value env kind

let expression_of_place ?(addressable = false) (env : env) (p : C.place) : K.expr =
  L.log "AstOfLlbc" "expression of place: %s" (C.show_place p);
  expression_of_place ~addressable env p

(* We produce bit-wise operators first, then when the type is of booleans, we
   change into the non-B variants (Rust does not distinguish between bitwise and
   boolean operators) *)
let op_of_unop (op : C.unop) : Krml.Constant.op =
  match op with
  | C.Not -> BNot
  | C.Neg _ -> Neg
  | _ -> failwith (C.show_unop op)

let op_of_binop (op : C.binop) : Krml.Constant.op =
  match op with
  | C.BitXor -> BXor
  | C.BitAnd -> BAnd
  | C.BitOr -> BOr
  | C.Eq -> Eq
  | C.Lt -> Lt
  | C.Le -> Lte
  | C.Ne -> Neq
  | C.Ge -> Gte
  | C.Gt -> Gt
  | C.Div _ -> Div
  | C.Rem _ -> Mod
  | C.Add _ -> Add
  | C.Sub _ -> Sub
  | C.Mul _ -> Mult
  | C.Shl _ -> BShiftL
  | C.Shr _ -> BShiftR
  | _ -> fail "unsupported operator: %s" (C.show_binop op)

let op_128_of_op kind (op : K.op) : K.expr =
  let op_name =
    match op with
    | Add -> "add"
    | Sub -> "sub"
    | Mult -> "mul"
    | Div -> "div"
    | AddW -> "add"
    | SubW -> "sub"
    | MultW -> "mul"
    | DivW -> "div"
    | Mod -> "mod"
    | BShiftL -> "shl"
    | BShiftR -> "shr"
    | BAnd -> "band"
    | BOr -> "bor"
    | BXor -> "bxor"
    | Eq -> "eq"
    | Neq -> "neq"
    | Lt -> "lt"
    | Lte -> "lte"
    | Gt -> "gt"
    | Gte -> "gte"
    | Neg -> "neg"
    | BNot -> "bnot"
    | _ -> failwith "Unsupported operation for uint128"
  in
  Builtin.get_128_op (kind, op_name)

let mk_op_app (op : K.op) (first : K.expr) (rest : K.expr list) : K.expr =
  (* For 128-bit integers, the case is different: convert the operator & match the case here *)
  let op, ret_t =
    if first.typ = Builtin.int128_t || first.typ = Builtin.uint128_t then
      let op =
        if first.typ = Builtin.int128_t then
          op_128_of_op "i" op
        else
          op_128_of_op "u" op
      in
      let ret_t, _ = Krml.Helpers.flatten_arrow op.typ in
      op, ret_t
    else
      (* Otherwise, simply the normal case *)
      let op =
        if first.typ = K.TBool then
          match
            op
          with
          | BNot -> Krml.Constant.Not
          | BAnd -> And
          | BOr -> Or
          | BXor -> Xor
          | op -> op
        else
          op
      in
      let op_t = Krml.Helpers.type_of_op op first.typ in
      let op = K.(with_type op_t (EOp (op, first.typ))) in
      let ret_t, _ = Krml.Helpers.flatten_arrow op_t in
      op, ret_t
  in
  (* Rust is super lenient regarding the type of shift operators, we impose u32 -- see
     https://doc.rust-lang.org/std/ops/trait.Shl.html
  *)
  (* Additionally, if the op is `shift` (BShiftL/R for usual, (u)int128_shl/r for 128 bits)
    then the `rest` should be with a single element of type `uint32_t`
    if it is not, turn to type casting. *)
  (* Helper functions for this process *)
  let is_128_bit_shift_lident lident =
    [ Krml.Constant.BShiftL; BShiftR ]
    |> List.concat_map (fun op -> [ op_128_of_op "i" op; op_128_of_op "u" op ])
    |> List.map (fun (x : K.expr) -> Krml.Helpers.assert_elid x.K.node)
    |> List.mem lident
  in
  let modify_rest : K.expr list -> K.expr list = function
    | [ e2 ] ->
        begin match e2.node with
        | EConstant (_, s) ->
            let i = int_of_string s in
            assert (i >= 0);
            [ Krml.Helpers.mk_uint32 i ]
        | _ -> [ K.(with_type (TInt UInt32) (ECast (e2, TInt UInt32))) ]
        end
    | _ ->
        failwith
          "Invalid call to binary operator `shiftl` or `shiftr` -- the number of operands is not 2"
  in
  (* Modify here *)
  let rest =
    match op.node with
    | EOp (BShiftL, _) | EOp (BShiftR, _) -> modify_rest rest
    | EQualified lident when is_128_bit_shift_lident lident -> modify_rest rest
    | _ -> rest
  in
  K.(with_type ret_t (EApp (op, first :: rest)))

let addrof ~const (e : K.expr) = K.(with_type (TBuf (e.typ, const)) (EAddrOf e))

(** Handling trait clauses as dictionaries *)

(* There are two ways that we skip synthesis of trait methods in function calls. The first one is if
   a trait declaration is blocklisted. This happens if the trait has built-in support (e.g.
   FnMut), or if the trait relies on unsupported features (e.g. provided methods,
   used by Iterator's chunk_next, for instance; or associated types; or parent
   clauses). The second way we skip trait methods (further down) is if the
   function is a known builtin implementation. *)
let blocklisted_trait_decls =
  [
    (* These don't have methods *)
    "core::marker::Sized";
    "core::marker::MetaSized";
    "core::marker::PointeeSized";
    "core::marker::Send";
    "core::marker::Sync";
    "core::marker::Tuple";
    "core::marker::Copy";
    (* The traits below *should* be handled properly ASAP. But for now, we have specific *instances*
       of those trait methods in the builtin lookup table, which we then implement by hand with
       macros. *)
    "core::iter::traits::iterator::Iterator";
    "core::iter::range::Step";
    (* TODO: figure out what to do with those *)
    "core::clone::Clone";
    (* TODO: these ones carry the drop_in_place code, but sometimes there's no
       explicit impl (because it's trivial e.g. for usize) which is tricky. *)
    "core::marker::Destruct";
    "core::fmt::Debug";
    "core::ptr::metadata::Thin";
  ]

(* Interpret a Rust function type, with trait bounds, into the krml Ast, providing:
   - the type scheme (fields may be zero)
   - the cg types, which only contains the original Rust const generic variables
   - the argument types, prefixed by the dictionary-style passing of trait clause methods
   - the return type
   - whether the function is builtin, or not. *)
type lookup_result = {
  ts : K.type_scheme; (* just for a sanity check *)
  cg_types : K.typ list;
  arg_types : K.typ list;
  ret_type : K.typ;
  is_known_builtin : bool;
}

let maybe_ts ts t =
  if ts.K.n <> 0 || ts.n_cgs <> 0 then
    K.TPoly (ts, t)
  else
    t

(* For a given function, a (flat) list of all the trait methods that are
   transitively, possibly called by this function, based on the trait bounds in
   its signature.

   Using tests/where_clauses_simple as an example.

   fn double<T: Ops + Copy, U: Ops+Copy> (...)

   this gets desugared to fn double<T,U> where
     T: Ops,      <-- ClauseId 0 (required_methods: add, of_u32)
     T: Copy,     <-- ClauseId 1 (builtin, so neither required nor provided methods)
     U: Ops,      <-- ClauseId 2 (required_methods: add, of_u32)
     U: Copy,     <-- ClauseId 3 (builtin, so neither required nor provided methods)

   the types we obtain by looking up the trait declaration have Self as 0
   (DeBruijn).

   When building a function declaration, this synthesizes all the extra binders
   required for trait methods (passed as function pointers). Assumes type
   variables have been suitably bound in the environment.
*)
let rec mk_clause_binders_and_args env ?depth ?clause_ref (trait_clauses : C.trait_param list) :
    (var_id * K.typ) list =
  let depth = Option.value ~default:"" depth in
  List.concat_map
    (fun tc ->
      let {
        C.clause_id;
        trait = { binder_value = { id = trait_decl_id; generics = trait_generics }; _ };
        _;
      } =
        tc
      in
      let trait_decl = env.get_nth_trait_decl trait_decl_id in
      (* Every item inside the `trait_decl` may refer to generic params of the
         trait. To get items that are valid to return outside of the scope of
         the trait, we must substitute them with the given generics. We should
         in principle substitute everything but we currently don't. This will
         likely be a source of bugs. *)
      let subst =
        Charon.Substitute.make_subst_from_generics trait_decl.generics trait_generics Self
      in
      let substitute_visitor = Charon.Substitute.st_substitute_visitor in

      let name = string_of_name env trait_decl.item_meta.name in
      let region_args (regions : C.region_param list) : C.region_args =
        { regions = List.map (fun (r : C.region_param) -> C.RVar (Bound (0, r.index))) regions }
      in
      let clause_ref : C.trait_ref =
        Option.value
          ~default:
            C.
              {
                kind = C.Clause (Free clause_id, region_args tc.trait.binder_regions);
                trait_decl_ref = tc.trait.binder_value;
              }
          clause_ref
      in

      if List.mem name blocklisted_trait_decls then
        []
      else begin
        (* FYI, some clauses like Copy have neither required nor provided methods. *)
        L.log "TraitClauses"
          "%sclause decl %s\n\
          \  id %d:\n\
          \  decl_generics.types are %s\n\
          \  decl_generics.const_generics are %s\n\
          \  methods: %d\n"
          depth name
          (C.TraitClauseId.to_int clause_id)
          (String.concat " ++ " (List.map C.show_ty trait_generics.C.types))
          (String.concat " ++ " (List.map C.show_constant_expr trait_generics.C.const_generics))
          (C.TraitMethodId.Map.cardinal trait_decl.C.methods);

        (* 1. Associated constants *)
        List.map
          (fun ((const_id, const) : _ * C.trait_assoc_const) ->
            let trait_name = trait_decl.C.item_meta.name in
            let pretty_name = string_of_name env trait_name ^ "_" ^ const.C.name in
            let t = substitute_visitor#visit_ty subst const.C.ty in
            let t = typ_of_ty env t in
            ( TraitClauseConstant
                { const_id; item_name = const.C.name; pretty_name; clause_id = clause_ref.kind },
              t ))
          (C.AssocConstId.Map.to_list trait_decl.C.consts)
        (* 2. Trait methods *)
        @ List.map
            (fun ((method_id, mthd) : _ * C.trait_method C.binder) ->
              let item_name = mthd.C.binder_value.C.name in
              let trait_name = trait_decl.C.item_meta.name in
              let pretty_name = string_of_name env trait_name ^ "_" ^ item_name in

              (* Ask charon for the properly bound method signature. *)
              let bound_method_sig : C.fun_sig C.binder C.item_binder =
                Option.get (Charon.Substitute.lookup_method_sig env.crate trait_decl_id method_id)
              in
              (* First we substitute the trait generics. *)
              let bound_method_sig : C.fun_sig C.binder =
                Charon.Substitute.apply_args_to_item_binder clause_ref.kind trait_generics
                  (substitute_visitor#visit_binder substitute_visitor#visit_fun_sig)
                  bound_method_sig
              in

              (* We then construct a polymorphic signature for this method.
                 Its generics are the method generics (the ones in the binder).
                 *)
              let method_sig =
                Charon.Substitute.(
                  (* Variables bound in the inner binder are `Bound`, which
                     eurydice doesn't handle. We therefore make them all `Free`
                     variables, shifting indices to avoid overlap with existing
                     in-scope variables. *)
                  let ambient_ts =
                    { K.n = List.length env.type_binders; K.n_cgs = List.length env.cg_binders }
                  in
                  let shift_ty_var varid =
                    C.TypeVarId.of_int (C.TypeVarId.to_int varid + ambient_ts.K.n)
                  in
                  let shift_cg_var varid =
                    C.ConstGenericVarId.of_int
                      (C.ConstGenericVarId.to_int varid + ambient_ts.K.n_cgs)
                  in
                  (* Replace bound variables with free variables that don't
                     overlap with existing ones. *)
                  let subst =
                    subst_remove_binder_zero
                      {
                        empty_free_sb_subst with
                        ty_sb_subst =
                          (fun varid -> empty_free_sb_subst.ty_sb_subst (shift_ty_var varid));
                        cg_sb_subst =
                          (fun varid -> empty_free_sb_subst.cg_sb_subst (shift_cg_var varid));
                      }
                  in

                  let signature =
                    st_substitute_visitor#visit_fun_sig subst bound_method_sig.binder_value
                  in
                  (* Gotta shift the params too, as trait clause may refer to bound types. *)
                  let method_params =
                    st_substitute_visitor#visit_generic_params subst bound_method_sig.binder_params
                  in
                  (* Finally, update the parameters so they use the new, shifted indices. *)
                  let method_params =
                    {
                      method_params with
                      types =
                        List.map
                          (fun (var : C.type_param) ->
                            { var with C.index = shift_ty_var var.C.index })
                          method_params.types;
                      const_generics =
                        List.map
                          (fun (var : C.const_generic_param) ->
                            { var with C.index = shift_cg_var var.C.index })
                          method_params.const_generics;
                    }
                  in
                  { C.item_binder_params = method_params; item_binder_value = signature })
              in
              L.log "TraitClauses" "%s computed method signature %s::%s:\n%s" depth name item_name
                (Charon.Print.fun_sig_to_string env.format_env "" " " method_sig);
              let ts, t = typ_of_signature env method_sig in
              let t = maybe_ts ts t in
              ( TraitClauseMethod
                  { method_id; item_name; pretty_name; clause_id = clause_ref.kind; ts },
                t ))
            (C.TraitMethodId.Map.to_list trait_decl.C.methods)
        (* 1 + 2, recursively, for parent traits *)
        @ List.concat_map
            (fun (parent_clause : C.trait_param) ->
              (* Make the clause valid outside the scope of the trait decl. *)
              let parent_clause = substitute_visitor#visit_trait_param subst parent_clause in
              (* Mapping of the methods of the parent clause *)
              let clause_ref : C.trait_ref =
                {
                  kind =
                    ParentClause
                      ( clause_ref,
                        parent_clause.clause_id,
                        region_args parent_clause.trait.binder_regions );
                  trait_decl_ref = parent_clause.trait.binder_value;
                }
              in
              mk_clause_binders_and_args env ~depth:(depth ^ "--") ~clause_ref [ parent_clause ])
            trait_decl.C.implied_clauses
      end)
    trait_clauses

and lookup_signature env depth (signature : C.bound_fun_sig) : lookup_result =
  let {
    C.item_binder_params = { types = type_params; const_generics; trait_clauses; _ };
    item_binder_value = { C.inputs; output; _ };
  } =
    signature
  in
  L.log "Calls" "%s# Lookup Signature\n%s--> args: %s, ret: %s\n" depth depth
    (String.concat " ++ " (List.map (Charon.Print.ty_to_string env.format_env) inputs))
    (Charon.Print.ty_to_string env.format_env output);
  L.log "Calls" "%sType parameters for this signature: %s\n" depth
    (String.concat " ++ " (List.map Charon.Print.type_param_to_string type_params));
  let env = push_cg_binders env const_generics in
  let env = push_type_binders env type_params in

  let clause_binders = mk_clause_binders_and_args env trait_clauses in
  debug_trait_clause_mapping env clause_binders;
  let clause_ts = List.map snd clause_binders in

  {
    ts = { n = List.length type_params; n_cgs = List.length const_generics };
    cg_types = List.map (fun (v : C.const_generic_param) -> typ_of_ty env v.ty) const_generics;
    arg_types =
      (clause_ts
      @ List.map (typ_of_ty env) inputs
      @
      if inputs = [] then
        [ K.TUnit ]
      else
        []);
    ret_type = typ_of_ty env output;
    is_known_builtin = false;
  }

(* Transforms a lookup result into a usable type, taking into account the fact that the internal Ast
   is ML-style and does not have zero-argument functions. *)
and typ_of_signature env signature =
  let { cg_types = const_generics_ts; arg_types = inputs; ret_type = output; ts; _ } =
    lookup_signature env "" signature
  in

  let adjusted_inputs = const_generics_ts @ inputs in

  let t = Krml.Helpers.fold_arrow adjusted_inputs output in
  ts, t

and debug_trait_clause_mapping env (mapping : (var_id * K.typ) list) =
  if mapping = [] then
    L.log "TraitClauses" "# Debug Mapping\nIn this function, trait clause mapping is empty"
  else
    L.log "TraitClauses"
      "# Debug Mapping\nIn this function, calls to trait bound methods are as follows:";
  List.iter
    (fun (clause_entry, t) ->
      match clause_entry with
      | TraitClauseMethod { clause_id; item_name; ts; _ } ->
          L.log "TraitClauses" "@@@ method name: %s" item_name;
          L.log "TraitClauses" "%s::%s: %a has trait-level %d const generics, %d type vars\n"
            (Charon.Print.trait_ref_kind_to_string env.format_env None clause_id)
            item_name ptyp t ts.K.n_cgs ts.n
      | TraitClauseConstant { clause_id; item_name; _ } ->
          L.log "TraitClauses" "@@@ method name: %s" item_name;
          L.log "TraitClauses" "%s::%s: associated constant %a\n"
            (Charon.Print.trait_ref_kind_to_string env.format_env None clause_id)
            item_name ptyp t
      | _ -> ())
    mapping

(** Compiling function instantiations into krml application nodes. *)

(* Helper for getting monomorphized generic arguments from a name *)
let try_get_mono_from_name (name : C.name) =
  match List.rev name with
  | PeInstantiated generics :: _ -> Some generics
  | _ -> None

(** [find_closure_trait_method_by_name env impl_id impl method_name] recovers the function generated
    for a named closure trait method. Newer monomorphized Charon output can omit the corresponding
    method reference from call-site generic arguments, while retaining the generated function. *)
let find_closure_trait_method_by_name env impl_id (impl : C.trait_impl) method_name =
  match impl.src with
  | ClosureTraitImpl _ ->
      let is_method (decl : C.fun_decl) =
        let has_impl =
          List.exists
            (function
              | Charon.Types.PeImpl (Charon.Types.ImplElemTrait id) -> id = impl_id
              | _ -> false)
            decl.item_meta.name
        in
        let final_ident =
          List.find_map
            (function
              | Charon.Types.PeIdent (name, _) -> Some name
              | _ -> None)
            (List.rev decl.item_meta.name)
        in
        has_impl && final_ident = Some method_name
      in
      C.FunDeclId.Map.to_list env.crate.fun_decls
      |> List.find_map (fun (id, decl) ->
          if is_method decl then
            Some id
          else
            None)
  | _ -> None

(** [find_closure_trait_method env impl_id impl method_id] resolves a closure method from its trait
    method identifier when Charon leaves [impl.methods] empty. *)
let find_closure_trait_method env impl_id (impl : C.trait_impl) method_id =
  let trait_id = impl.impl_trait.id in
  let method_name = Charon.GAstUtils.get_method_name env.crate trait_id method_id in
  find_closure_trait_method_by_name env impl_id impl method_name

(* Only get monomorphized generics for known *Eurydice* builtins *)
let try_get_mono_generics is_known_builtin (env : env) (f : C.fn_ptr) =
  if not is_known_builtin then
    None
  else
    let get_from_fid fid =
      let fun_decl = env.get_nth_function fid in
      try_get_mono_from_name fun_decl.item_meta.name
    in
    match f.kind with
    | Fun fid -> get_from_fid fid
    | TraitMethod ({ kind = TraitImpl { id; _ }; _ }, method_id) ->
        let trait_impl = env.get_nth_trait_impl id in
        let method_id =
          match C.TraitMethodId.Map.find_opt method_id trait_impl.methods with
          | Some method_ref -> Some method_ref.C.binder_value.id
          | None -> find_closure_trait_method env id trait_impl method_id
        in
        Option.bind method_id get_from_fid
    | TraitMethod _ -> None

(* First step: produce an expression for the un-instantiated function reference, along with all the
   type information required to build a proper instantiation. The function reference is an expression
   that is either a reference to a variable in scope (trait methods), or to a top-level qualified
   name, which encompasses both externally-defined function (builtins), or regular functions. *)
let lookup_fun (env : env) depth (fn_ptr : C.fn_ptr) :
    K.expr' * lookup_result * C.poly_trait_ref list =
  let open RustNames in
  L.log "Calls" "%sLooking up function: %s" depth
    (Charon.Print.fn_ptr_to_string env.format_env fn_ptr);
  L.log "Calls" "%sfn-ptr-pattern: %s" depth (string_of_fn_ptr env fn_ptr);
  let matches (p : Charon.NameMatcher.pattern) =
    L.log "Calls" "%smatching against pattern: %s" depth
      (Charon.NameMatcher.pattern_to_string { Charon.NameMatcher.tgt = TkPattern } p);
    let ret = match_fn_ptr env p fn_ptr in
    L.log "Calls" "%smatch result: %b" depth ret;
    ret
  in
  let builtin b =
    let { Builtin.name; typ; n_type_args; cg_args; _ } = b in
    let ret_type, arg_types = Krml.Helpers.flatten_arrow typ in
    let ts = { K.n = n_type_args; K.n_cgs = List.length cg_args } in
    K.EQualified name, { ts; arg_types; ret_type; cg_types = cg_args; is_known_builtin = true }
  in
  match List.find_opt (fun (p, _) -> matches p) (known_builtins !Options.no_const) with
  | Some (_, b) ->
      let hd, res = builtin b in
      hd, res, []
  | None -> (
      let lookup_result_of_fun_id fun_id =
        let decl = env.get_nth_function fun_id in
        let lid = lid_of_name env decl.C.item_meta.name in
        L.log "Calls" "%s--> name: %a" depth plid lid;
        let trait_refs = trait_refs_c_name decl.C.item_meta.name in
        K.EQualified lid, lookup_signature env depth (C.bound_fun_sig_of_decl decl), trait_refs
      in
      match fn_ptr.kind with
      | Fun f -> lookup_result_of_fun_id f
      | TraitMethod (trait_ref, method_id) -> (
          match trait_ref.kind with
          | TraitImpl { id; _ } ->
              let trait_impl = env.get_nth_trait_impl id in
              let f_id =
                match C.TraitMethodId.Map.find_opt method_id trait_impl.methods with
                | Some f -> f.C.binder_value.id
                | None ->
                    begin match find_closure_trait_method env id trait_impl method_id with
                    | Some f_id -> f_id
                    | None ->
                        fail "Error looking trait impl: %s%!"
                          (Charon.Print.fn_ptr_to_string env.format_env fn_ptr)
                    end
              in
              lookup_result_of_fun_id f_id
          | (Clause _ | ParentClause _) as tcid ->
              let f, t, sig_info = lookup_clause_method env tcid method_id in
              (* the sig_info is kind of redundant here *)
              let t =
                match t with
                | TPoly (_, t) -> t
                | _ -> t
              in
              let ret_type, arg_types = Krml.Helpers.flatten_arrow t in
              let cg_types, arg_types = Krml.KList.split sig_info.n_cgs arg_types in
              ( EBound f,
                { ts = sig_info; cg_types; arg_types; ret_type; is_known_builtin = false },
                [] )
              (* todo: check whether trait_refs is needed here *)
          | _ ->
              fail "Error looking trait ref: %s%!"
                (Charon.Print.fn_ptr_to_string env.format_env fn_ptr)))

let fn_ptr_is_opaque env (fn_ptr : C.fn_ptr) =
  match fn_ptr.kind with
  | Fun id -> (
      try
        match (env.get_nth_function id).body with
        | StructuredBody _ -> false
        | _ -> true
      with Not_found -> false)
  | _ -> false

(* This is a very core piece of logic that transforms a Rust fn_ptr into a krml AST node that
   contains type application, const generic applications, and application of trait methods to
   implement the dictionary-passing style. *)
let rec expression_of_fn_ptr env depth (fn_ptr : C.fn_ptr) =
  let { C.generics; kind; _ } : C.fn_ptr = fn_ptr in

  (* The function itself, along with information about its *signature*. *)
  let ( f,
        { ts; arg_types = inputs; ret_type = output; cg_types = cg_inputs; is_known_builtin },
        trait_refs_mono ) =
    lookup_fun env depth fn_ptr
  in

  let generics =
    match try_get_mono_generics is_known_builtin env fn_ptr with
    | None -> generics
    (* Essentially, there might still be (late-bound) region arguments in the original generics
     But we don't care about them (the regions), so just ignore them. *)
    | Some generics -> generics.binder_value
  in
  let { C.types = type_args; const_generics = const_generic_args; trait_refs; _ } = generics in

  (* We handle any kind of fn_ptr, whether it's a concrete function call, a
     concrete trait implementation method call, or an abstract trait method call
     (e.g. a call to T::f when T is a trait bound in scope). *)
  L.log "Calls" "%sVisiting call: %s" depth (Charon.Print.fn_ptr_to_string env.format_env fn_ptr);
  L.log "Calls" "%s--> %d type_args, %d const_generics, %d trait_refs" depth (List.length type_args)
    (List.length const_generic_args) (List.length trait_refs);

  (* In case this is a call to a trait implementation method, there are two
     levels of applications: the trait-generic arguments (i.e. impl <T: ...> for ...)
     and the method-generic arguments (i.e. fn f<U: ...>). The method appears as
     a top-level function that receives all the arguments for T and U (types,
     const generics, trait references), and when we synthesize a call node, we
     do behave accordingly and provide arguments for both T and U. *)
  let type_args, const_generic_args, trait_refs =
    let generics =
      match kind with
      | TraitMethod ({ kind = TraitImpl { generics; id }; _ }, _) -> begin
          L.log "Calls" "%s--> this is a trait method" depth;
          let trait_impl = env.get_nth_trait_impl id in
          match try_get_mono_from_name trait_impl.item_meta.name with
          (* The same applies here: ignoring potential region arguments *)
          | Some generics when is_known_builtin -> generics.binder_value
          | _ -> generics
        end
      | _ -> C.empty_generic_args
    in
    ( generics.types @ type_args,
      generics.const_generics @ const_generic_args,
      generics.trait_refs @ trait_refs )
  in
  let type_args =
    (* A monomorphized Rust name may retain method type arguments that the C builtin does not use. *)
    if is_known_builtin && List.length type_args > ts.n then
      fst (Krml.KList.split ts.n type_args)
    else
      type_args
  in

  L.log "Calls" "%s--> %d type_args, %d const_generics, %d trait_refs" depth (List.length type_args)
    (List.length const_generic_args) (List.length trait_refs);
  L.log "Calls" "%s--> trait_refs: %s\n" depth
    (String.concat " ++ "
       (List.map (Charon.PrintFmt.poly_trait_ref_to_string env.format_env) trait_refs));
  L.log "Calls" "%s--> pattern: %s" depth (string_of_fn_ptr env fn_ptr);
  L.log "Calls" "%s--> type_args: %s" depth
    (String.concat ", " (List.map (Charon.Print.ty_to_string env.format_env) type_args));

  L.log "Calls" "%s--> %d inputs: %a" depth (List.length inputs) ptyps inputs;
  L.log "Calls" "%s--> is_known_builtin?: %b" depth is_known_builtin;
  L.log "Calls" "%s--> [MONO] trait from mono name: %s\n" depth
    (String.concat " ++ "
       (List.map (Charon.PrintFmt.poly_trait_ref_to_string env.format_env) trait_refs));
  L.log "Calls" "%s--> [MONO] end of trait refs" depth;

  (* Translate effective type and cg arguments. *)
  (match f, type_args with
  | K.EQualified lid, [ ty ] when lid = Builtin.raw_eq.name ->
      if not (supports_raw_eq ty) then
        failwith "raw_eq requires a supported scalar or array representation"
  | _ -> ());
  let const_generic_args =
    match f, type_args with
    | EQualified lid, [ _; TRef (_, TArray (_, cg, _), _); _ ]
      when lid = Builtin.slice_to_ref_array.name ->
        (* Special case, we *do* need to retain the length, which would disappear if we simply did
           typ_of_ty (owing to array decay rules). *)
        [ expression_of_const_generic env cg ]
    | _ -> List.map (expression_of_const_generic env) const_generic_args
  in
  let type_args = List.map (typ_of_ty env) type_args in

  (* Handling trait implementations for generic trait bounds in the callee. We
     synthesize krml expressions that correspond to each one of the trait methods
     that the callee expects. Order matters here. *)

  (* MUST have the same structure as mk_clause_binders_and_args *)
  let rec build_trait_ref_mapping depth (trait_refs : C.poly_trait_ref list) =
    List.concat_map
      (fun (poly_trait_ref : C.poly_trait_ref) ->
        let trait_ref = Charon.Substitute.poly_trait_ref_erase_binder poly_trait_ref in
        let name =
          string_of_name env
            (pure_c_name (env.get_nth_trait_decl trait_ref.trait_decl_ref.id).item_meta.name)
        in
        L.log "Calls" "%s--> trait_ref %s: %s\n" depth name (C.show_trait_ref trait_ref);

        match trait_ref.kind with
        | _ when List.mem name blocklisted_trait_decls ->
            (* Trait not supported -- don't synthesize arguments *)
            []
        | TraitImpl { id = impl_id; generics = _generics } ->
            (* Call-site has resolved trait clauses into a concrete trait implementation. *)
            let trait_impl : C.trait_impl = env.get_nth_trait_impl impl_id in

            (* This must be in agreement, and in the same order as mk_clause_binders_and_args *)
            List.map
              (fun ({ C.id; generics } : C.global_decl_ref) ->
                if
                  not
                    (generics.types = [] && generics.const_generics = [] && generics.trait_refs = [])
                then
                  failwith "TODO: polymorphic globals";
                let global = env.get_nth_global id in
                K.with_type (typ_of_ty env global.ty)
                  (K.EQualified (lid_of_name env global.item_meta.name)))
              (C.AssocConstId.Map.values trait_impl.consts)
            @ List.map
                (fun (method_id, _) ->
                  let fn_ptr : C.fn_ptr =
                    {
                      kind = TraitMethod (trait_ref, method_id);
                      generics = Charon.TypesUtils.empty_generic_args;
                    }
                  in
                  let fn_ptr = fst3 (expression_of_fn_ptr env (depth ^ "  ") fn_ptr) in
                  fn_ptr)
                (C.TraitMethodId.Map.to_list trait_impl.methods)
            @ build_trait_ref_mapping ("  " ^ depth)
                (let subst =
                   Charon.Substitute.make_subst_from_generics trait_impl.generics _generics Self
                 in
                 (*_generics.trait_refs*)
                 List.map
                   (Charon.Substitute.st_substitute_visitor#visit_region_binder
                      Charon.Substitute.st_substitute_visitor#visit_trait_ref subst)
                   trait_impl.implied_trait_refs)
        | Clause _ as clause_id ->
            (* Caller it itself polymorphic and refers to one of its own clauses to synthesize
               the clause arguments at call-site. We must pass whatever is relevant for this
               clause, *transitively* (this means all the reachable parents). *)
            let rec relevant = function
              | C.ParentClause (tref', _, _) -> relevant tref'.kind
              | clause_id' -> same_clause clause_id clause_id'
            in
            List.rev
              (Krml.KList.filter_mapi
                 (fun i (var, t) ->
                   match var with
                   | TraitClauseMethod { clause_id = clause_id'; _ }
                   | TraitClauseConstant { clause_id = clause_id'; _ }
                     when relevant clause_id' -> Some K.(with_type t (EBound i))
                   | _ -> None)
                 env.binders)
        | ParentClause (tref, clause_id, _) ->
            let decl_id = tref.trait_decl_ref.id in
            let trait_decl = env.get_nth_trait_decl decl_id in
            let name = string_of_name env trait_decl.item_meta.name in
            let clause_id = C.TraitClauseId.to_int clause_id in
            let parent_clause = List.nth trait_decl.implied_clauses clause_id in
            let parent_clause_decl = env.get_nth_trait_decl parent_clause.trait.binder_value.id in
            let parent_name = string_of_name env parent_clause_decl.item_meta.name in
            Krml.KPrint.bprintf "looking up parent clause #%d of decl=%s = %s\n" clause_id name
              parent_name;
            if List.mem parent_name blocklisted_trait_decls then
              []
            else
              failwith
                ("Don't know how to resolve trait_ref above (2): "
                ^ Charon.Print.trait_ref_to_string env.format_env trait_ref)
        | _ ->
            failwith
              ("Don't know how to resolve trait_ref above (2): "
              ^ Charon.Print.trait_ref_to_string env.format_env trait_ref))
      trait_refs
  in
  let fn_ptrs : K.expr list =
    if is_known_builtin then
      (* If this is a known builtin implementation, we do not materialize trait methods, on the
         basis that this is likely something from the standard library that exercises more features
         that we can support, and that since we hand-write it, we don't need this level of precision
         anyhow. *)
      []
    else
      build_trait_ref_mapping depth trait_refs
  in
  L.log "Calls" "%s--> trait method impls: %d" depth (List.length fn_ptrs);
  let fn_ptrs_mono : K.expr list =
    if is_known_builtin then
      (* If this is a known builtin implementation, we do not materialize trait methods, on the
         basis that this is likely something from the standard library that exercises more features
         that we can support, and that since we hand-write it, we don't need this level of precision
         anyhow. *)
      []
    else
      build_trait_ref_mapping depth trait_refs_mono
  in
  let fn_ptrs_mono =
    if fn_ptrs_mono <> [] then
      fn_ptrs_mono
    else
      (* Current monomorphized Charon output records the concrete closure type in array closure
         adapters' instantiated names, but no longer repeats its [FnMut] and [FnOnce] trait
         references at the call site. Recover the generated methods from the closure declaration so
         the existing re-polymorphization and [remove_array_from_fn] passes receive the same inputs
         as before. *)
      match
        fn_ptr.kind
      with
      | Fun fun_id ->
          let fun_decl = env.get_nth_function fun_id in
          let is_array_closure_adapter =
            match pure_lid_of_name env (pure_c_name fun_decl.item_meta.name) with
            | [ "core"; "array" ], "from_fn" | "core" :: "array" :: _, "map" -> true
            | _ -> false
          in
          if not is_array_closure_adapter then
            []
          else
            begin match
              try_get_mono_from_name fun_decl.item_meta.name
            with
            | Some
                {
                  binder_value = { types = _ :: TAdt { id = type_id; builtin = None; _ } :: _; _ };
                  _;
                } ->
                begin match (env.get_nth_type type_id).src with
                | ClosureType { fn_mut_impl = Some fn_mut_impl; fn_once_impl; _ } ->
                    let closure_method_expr method_name
                        (impl_ref : C.trait_impl_ref C.region_binder) =
                      let (impl_ref : C.trait_impl_ref) = impl_ref.C.binder_value in
                      let trait_impl = env.get_nth_trait_impl impl_ref.id in
                      Option.map
                        (fun method_id ->
                          let method_decl = env.get_nth_function method_id in
                          let method_generics =
                            {
                              C.empty_generic_args with
                              regions = List.map (fun _ -> C.RErased) method_decl.generics.regions;
                            }
                          in
                          fst3
                            (expression_of_fn_ptr env (depth ^ "  ")
                               { kind = Fun method_id; generics = method_generics }))
                        (find_closure_trait_method_by_name env impl_ref.id trait_impl method_name)
                    in
                    begin match
                      ( closure_method_expr "call_mut" fn_mut_impl,
                        closure_method_expr "call_once" fn_once_impl )
                    with
                    | Some call_mut, Some call_once -> [ call_mut; call_once ]
                    | Some call_mut, None -> [ call_mut ]
                    | _ -> []
                    end
                | _ -> []
                end
            | _ -> []
            end
      | _ -> []
  in
  (* update the fn_ptrs_mono in the table *)
  begin if fn_ptrs_mono <> [] then
    match
      f
    with
    | EQualified full_name -> update_lid_full_generic_fnptrs full_name fn_ptrs_mono
    | _ -> ()
  end;

  (* This needs to match what is done in the FunGroup case (i.e. when we extract
     a definition). There are two behaviors depending on whether the function is
     builtin or not. *)
  let inputs =
    if inputs = [] then
      [ K.TUnit ]
    else
      inputs
  in

  (* From here on, this is only krml logic, which is about building
     properly-annotated internal nodes that take care of instantiating generic
     type schemes, dealing with type applications, const genericss, etc.
     followed by the application of trait methods (in the special TApp node). *)
  let t_unapplied = maybe_ts ts (Krml.Helpers.fold_arrow (cg_inputs @ inputs) output) in
  let offset = List.length env.binders - List.length env.cg_binders in
  L.log "Calls" "%s--> t_unapplied: %a" depth ptyp t_unapplied;
  L.log "Calls" "%s--> inputs: %a" depth ptyps inputs;
  L.log "Calls" "%s--> const_generic_args: %a (offset: %d)" depth pexprs const_generic_args offset;
  L.log "Calls" "%s--> %d fn_ptrs: %a (offset: %d)" depth (List.length fn_ptrs)
    (fun k e ->
      List.iter
        (fun e ->
          pexpr k e;
          Buffer.add_string k ": ";
          ptyp k e.typ)
        e)
    fn_ptrs offset;

  let t_applied =
    match t_unapplied with
    | TPoly ({ n; n_cgs }, t) ->
        let ts =
          { K.n = n - List.length type_args; n_cgs = n_cgs - List.length const_generic_args }
        in
        if ts.n > 0 || ts.n_cgs > 0 then
          K.TPoly (ts, t)
        else
          t
    | t -> t
  in
  L.log "Calls" "%s--> t_applied (1): %a" depth ptyp t_applied;
  let t_applied =
    Krml.DeBruijn.(subst_tn type_args (subst_ctn offset const_generic_args t_applied))
  in
  L.log "Calls" "%s--> t_applied (2): %a" depth ptyp t_applied;
  let t_applied =
    match t_applied with
    | TPoly (ts, t) ->
        assert (fn_ptrs = []);
        let ret, args = Krml.Helpers.flatten_arrow t in
        let _, args = Krml.KList.split (List.length const_generic_args) args in
        K.TPoly (ts, Krml.Helpers.fold_arrow args ret)
    | t ->
        let ret, args = Krml.Helpers.flatten_arrow t in
        if List.length const_generic_args + List.length fn_ptrs > List.length args then
          L.log "Calls" "ERROR in %s" (Charon.Print.fn_ptr_to_string env.format_env fn_ptr);
        let _, args =
          Krml.KList.split (List.length const_generic_args + List.length fn_ptrs) args
        in
        Krml.Helpers.fold_arrow args ret
  in
  L.log "Calls" "%s--> t_applied: %a" depth ptyp t_applied;
  let hd =
    let hd = K.with_type t_unapplied f in
    if type_args <> [] || const_generic_args <> [] || fn_ptrs <> [] then
      K.with_type t_applied (K.ETApp (hd, const_generic_args, fn_ptrs, type_args))
    else
      hd
  in
  L.log "Calls" "%s--> hd: %a" depth pexpr hd;
  ( hd,
    is_known_builtin,
    match t_applied with
    | TPoly (ts, t) -> K.TPoly (ts, fst (Krml.Helpers.flatten_arrow t))
    | t -> fst (Krml.Helpers.flatten_arrow t) )

let expression_of_fn_ptr env (fn_ptr : C.fn_ptr) = expression_of_fn_ptr env "" fn_ptr

let global_is_const env id =
  match (env.get_nth_global id).global_kind with
  | NamedConst | AnonConst -> true
  | Static _ | VTableGlobal -> false

(** A static needs writable C storage when it is mutable or contains an UnsafeCell by value. Follow
    actual fields, not pointer targets or unused generic arguments. Unknown by-value layouts
    conservatively remain writable; recursive type paths terminate at the seen set. *)
let global_needs_writable_storage env (global : C.global_decl) =
  let rec contains_cell seen ty =
    if List.mem ty seen then
      false
    else
      let recurse = contains_cell (ty :: seen) in
      match ty with
      | C.TAdt { id; generics; builtin = None } ->
          let decl = env.get_nth_type id in
          begin match decl.item_meta.lang_item with
          | Some (RustcLangItemUnsafeCell | RustcLangItemCovariantUnsafeCell) -> true
          | _ ->
              let fields_contain_cell fields =
                List.exists
                  (fun (field : C.field) ->
                    recurse
                      (C.tsubst
                         (List.map
                            (fun (constant : C.constant_expr) -> constant.kind)
                            generics.const_generics)
                         generics.types field.field_ty))
                  fields
              in
              begin match decl.kind with
              | Struct fields | Union fields -> fields_contain_cell fields
              | Enum variants ->
                  List.exists
                    (fun (variant : C.variant) -> fields_contain_cell variant.fields)
                    variants
              | Alias ty ->
                  recurse
                    (C.tsubst
                       (List.map
                          (fun (constant : C.constant_expr) -> constant.kind)
                          generics.const_generics)
                       generics.types ty)
              | Opaque | TDeclError _ -> true
              end
          end
      | C.TAdt { generics; builtin = Some TTuple; _ } -> List.exists recurse generics.types
      | C.TArray (element, _, _) | C.TSlice (element, _) | C.TPattern (element, _) ->
          recurse element
      | C.TVar _ | C.TTraitType _ | C.TError _ -> true
      | _ -> false
  in
  match global.global_kind with
  | Static (is_mut, _, _) -> is_mut || contains_cell [] global.ty
  | NamedConst | AnonConst | VTableGlobal -> false

(* Preserve Charon's native TLS marker on definitions and opaque declarations. *)
let thread_local_flags (global : C.global_decl) =
  match global.global_kind with
  | Static (_, _, true) -> [ Krml.Common.ThreadLocal ]
  | _ -> []

let ty_of_operand = function
  | C.Copy p | Move p -> p.ty
  | Constant c -> c.ty

let expression_of_operand (env : env) (op : C.operand) : K.expr =
  match op with
  | Copy ({ kind = PlaceGlobal { id; _ }; _ } as p) when global_is_const env id ->
      (* No need to copy a const since by definition it cannot be modified *)
      expression_of_place env p
  | Copy p -> expression_of_place env p
  | Move p -> expression_of_place env p
  | Constant { kind = CVar var; _ } -> expression_of_cg_var_id env (C.expect_free_var var)
  | Constant { kind = CFnDef fn_ptr; _ } ->
      let e, _, _ = expression_of_fn_ptr env fn_ptr in
      e
  | Constant { kind = CTraitConst (({ C.kind; _ } as trait_ref), const_id); _ } -> begin
      (* Logic similar to lookup_fun *)
      let trait_id = trait_ref.trait_decl_ref.id in
      match kind with
      | Clause _ | ParentClause _ ->
          let i, t = lookup_clause_constant env kind trait_id const_id in
          K.(with_type t (EBound i))
      | TraitImpl { id; _ } ->
          let trait_impl = env.get_nth_trait_impl id in
          let global =
            try C.AssocConstId.Map.find const_id trait_impl.consts
            with Not_found ->
              let name = Charon.GAstUtils.get_assoc_const_name env.crate trait_id const_id in
              fail "Error looking trait impl: %s %s%!"
                (Charon.Print.trait_ref_to_string env.format_env trait_ref)
                name
          in
          let global = env.get_nth_global global.C.id in
          K.with_type (typ_of_ty env global.ty)
            (K.EQualified (lid_of_name env global.item_meta.name))
      | _ ->
          fail "expression_of_operand Constant: %s"
            (Charon.Print.operand_to_string env.format_env op)
    end
  | Constant { kind = CAdt _; ty } when Charon.TypesUtils.ty_is_unit ty -> K.with_type TUnit K.EUnit
  | Constant ({ kind = CAdt (Some _, []); _ } as constant) ->
      expression_of_typed_constant env constant
  | Constant ({ kind = CSizeOf _ | CAlignOf _; _ } as constant) ->
      expression_of_typed_constant env constant
  | Constant ({ kind = CRef _ | CPtr _ | CCast _ | CRawMemory _ | CTypeId _; _ } as constant) ->
      expression_of_typed_constant env constant
  | Constant { kind; _ } -> expression_of_constant_value env kind

let is_str env var_id =
  match lookup_with_original_type env var_id with
  | _, _, TRef (_, TAdt { builtin = Some TStr; generics = { types = []; _ }; _ }, _) -> true
  | _ -> false

let is_box_place (p : C.place) =
  match p.ty with
  | C.TAdt { builtin = Some TBox; _ } -> true
  | _ -> false

(* returns either a regular naked C pointer, or a fat pointer in the case of DSTs (i.e. with non-empty metadata) *)
let mk_reference ~const (e : K.expr) (metadata : K.expr) : K.expr =
  match metadata.typ with
  (* When it is unit, it means there is no metadata, simply take the address *)
  | K.TUnit -> addrof ~const e
  | _ -> (
      match e.typ with
      | _ when e.typ = Krml.Checker.c_string ->
          (* A string literal: it is already a pointer *)
          K.(
            with_type
              (Builtin.mk_dst_ref ~const Builtin.c_char_t metadata.typ)
              (EFlat [ Some "ptr", e; Some "meta", metadata ]))
      | TApp (lid, [ t ]) when lid = Builtin.derefed_slice ->
          (* The special "base case" of DSTs: slice<T>
          where we have to cast [derefed_slice<T>] into [T*] for the .ptr field in the fat pointer  *)
          let ptr = K.(with_type (TBuf (t, const)) (ECast (e, TBuf (t, const)))) in
          K.(
            with_type
              (Builtin.mk_dst_ref ~const t metadata.typ)
              (EFlat [ Some "ptr", ptr; Some "meta", metadata ]))
      | _ ->
          K.(
            with_type
              (Builtin.mk_dst_ref ~const e.typ metadata.typ)
              (EFlat [ Some "ptr", addrof ~const e; Some "meta", metadata ])))

(* To destruct a DST reference type into its base and metadata types
   I.e., from Eurydice_dst_ref<T, meta> to (T, meta) *)
let destruct_dst_ref_typ t =
  match t with
  | K.TApp (dst_ref_hd, [ t_base; t_meta ]) when is_dst_ref dst_ref_hd -> Some (t_base, t_meta)
  | _ -> None

(* Get the base pointer expression from a DST reference expression
   I.e., from `e : Eurydice_dst_ref<T, meta>` to `e.ptr : T*` *)
let get_dst_ref_base dst_ref =
  match dst_ref.K.typ, destruct_dst_ref_typ dst_ref.K.typ with
  | K.TApp (lid, _), Some (base, _) when is_dst_ref lid ->
      Some K.(with_type (TBuf (base, lid = Builtin.dst_ref_shared)) (EField (dst_ref, "ptr")))
  | _ -> None

(* Recover the declaration name of either a regular type application or a monomorphized type that
   KaRaMeL represents as a fully-qualified, zero-argument type. *)
let destruct_named_typ t =
  match t with
  | K.TApp (lid, _) -> Some lid
  | K.TQualified full_name ->
      Option.map (fun (name, _, _, _) -> name) (Hashtbl.find_opt lid_full_generic full_name)
  | _ -> None

(* Parse the fat pointer Eurydice_dst_ref<T<U>, _> into (T,T<U>),
   where the ignored field `_` must be `usize` as metadata,
   used to handle the unsized cast from &T<V> to &T<U> *)
let destruct_arr_dst_ref t =
  match t with
  | K.TApp (dst_ref_hd, [ t_u; _ ]) when is_dst_ref dst_ref_hd ->
      Option.map (fun lid -> lid, t_u) (destruct_named_typ t_u)
  | _ -> None

(* Reborrows allow going from a mutable slice to an immutable one. *)
let maybe_reborrow_slice t_dst e_src =
  let open K in
  match e_src.typ, t_dst with
  | TApp (hd1, [ t_ptr; t_meta ]), TApp (hd2, _) when is_dst_ref hd1 && is_dst_ref hd2 && hd1 <> hd2
    ->
      let mk e =
        with_type t_dst
          (EFlat
             [
               Some "ptr", with_type (TBuf (t_ptr, true)) (EField (e, "ptr"));
               Some "meta", with_type t_meta (EField (e, "meta"));
             ])
      in
      if Krml.Helpers.is_readonly_c_expression e_src then
        mk e_src
      else
        with_type t_dst
          (ELet
             ( Krml.Helpers.fresh_binder "reborrowed_slice" e_src.typ,
               e_src,
               mk (with_type e_src.typ (EBound 0)) ))
  | _ -> e_src

(** Cast raw pointer representations without casting a fat-pointer struct as a C pointer. Wide casts
    retain compatible metadata; narrowing extracts only the data address. Nontrivial wide operands
    are bound once so each field access observes the same evaluated value. *)
let cast_raw_pointer destination (source : K.expr) =
  let cast typ expression = K.with_type typ (K.ECast (expression, typ)) in
  match source.typ, destination with
  | source_type, destination_type when source_type = destination_type -> source
  | K.TApp (source_lid, [ base; _ ]), K.TBuf _ when is_dst_ref source_lid ->
      let pointer =
        K.with_type (K.TBuf (base, source_lid = Builtin.dst_ref_shared)) (K.EField (source, "ptr"))
      in
      cast destination pointer
  | K.TApp (source_lid, [ base; metadata ]), K.TApp (destination_lid, [ target; target_metadata ])
    when is_dst_ref source_lid && is_dst_ref destination_lid && metadata = target_metadata ->
      let binder, value = Krml.Helpers.mk_binding "cast_pointer" source.typ in
      let pointer =
        K.with_type (K.TBuf (base, source_lid = Builtin.dst_ref_shared)) (K.EField (value, "ptr"))
      in
      let result =
        K.with_type destination
          (K.EFlat
             [
               Some "ptr", cast (K.TBuf (target, destination_lid = Builtin.dst_ref_shared)) pointer;
               Some "meta", K.with_type metadata (K.EField (value, "meta"));
             ])
      in
      Krml.Helpers.nest [ binder, source ] destination result
  | _ -> cast destination source

(** Rebuild compatible scalar, raw-address and explicit integer-enum representations through
    single-field wrappers. Enums must be fieldless and have an explicit, equal-sized integer repr;
    payload enums, opaque fields and incompatible pointer representations are rejected. Rust's
    unsafe transmute contract still requires a valid destination discriminant or pointer value. *)
let representation_wrapper_transmute env operand destination =
  (* Read a fieldless enum's agreed explicit integer repr, without inferring a niche layout. *)
  let enum_integer = function
    | C.TAdt { id; builtin = None; _ } ->
        let decl = env.get_nth_type id in
        begin match decl.kind with
        | C.Enum variants
          when List.for_all (fun (variant : C.variant) -> variant.fields = []) variants ->
            let representations =
              List.map (fun (_, (layout : C.layout)) -> layout.repr.explicit_discr_type) decl.layout
            in
            begin match representations with
            | Some representation :: rest when List.for_all (( = ) (Some representation)) rest ->
                Some representation
            | _ -> None
            end
        | _ -> None
        end
    | _ -> None
  in
  (* Both a scalar integer and an explicitly represented enum have an integer leaf type. *)
  let integer_representation ty =
    match ty with
    | C.TScalar (C.TInteger integer) -> Some integer
    | _ -> enum_integer ty
  in
  (* Pointer-sized integers follow the extraction target, not the machine running Eurydice. *)
  let integer_bytes = function
    | C.Signed I8 | C.Unsigned U8 -> Some 1
    | C.Signed I16 | C.Unsigned U16 -> Some 2
    | C.Signed I32 | C.Unsigned U32 -> Some 4
    | C.Signed I64 | C.Unsigned U64 -> Some 8
    | C.Signed Isize | C.Unsigned Usize ->
        begin match
          List.map
            (fun (_, (info : C.target_info)) -> info.target_pointer_size)
            env.crate.target_information
        with
        | size :: rest when List.for_all (( = ) size) rest -> Some size
        | _ -> None
        end
    | _ -> None
  in
  let scalar_bytes = function
    | K.TBool -> Some 1
    | K.TInt ((UInt8 | UInt16 | UInt32 | UInt64 | Int8 | Int16 | Int32 | Int64) as width) ->
        Some (Krml.Constant.bytes_of_width width)
    | _ -> None
  in
  let field ty =
    match ty with
    | C.TAdt { id; generics; builtin = None } ->
        let decl = env.get_nth_type id in
        begin match decl.kind with
        | C.Struct [ field ] ->
            Some
              ( struct_field_name 0 field,
                C.tsubst
                  (List.map
                     (fun (constant : C.constant_expr) -> constant.kind)
                     generics.const_generics)
                  generics.types field.field_ty )
        | _ -> None
        end
    | _ -> None
  in
  let rec unwrap seen ty value =
    if List.mem ty seen then
      None
    else
      match
        ty
      with
      | C.TScalar _ | C.TRef _ | C.TRawPtr _ -> Some (ty, value)
      | C.TAdt _ when Option.is_some (enum_integer ty) -> Some (ty, value)
      | C.TPattern (inner, _) -> unwrap (ty :: seen) inner value
      | _ ->
          Option.bind (field ty) (fun (name, field_ty) ->
              unwrap (ty :: seen) field_ty
                (K.with_type (typ_of_ty env field_ty) (K.EField (value, name))))
  in
  Option.bind
    (unwrap [] (ty_of_operand operand) (expression_of_operand env operand))
    (fun (source_kind, value) ->
      let cast_integer ty =
        match
          ( Option.bind (integer_representation source_kind) integer_bytes,
            Option.bind (integer_representation ty) integer_bytes )
        with
        | Some source, Some target when source = target ->
            let typ = typ_of_ty env ty in
            Some (K.with_type typ (K.ECast (value, typ)))
        | _ -> None
      in
      let rec wrap seen ty =
        if List.mem ty seen then
          None
        else
          match
            ty
          with
          | C.TScalar _ ->
              let typ = typ_of_ty env ty in
              begin match scalar_bytes value.K.typ, scalar_bytes typ with
              | Some source, Some target when source = target ->
                  Some
                    (if value.K.typ = typ then
                       value
                     else
                       K.with_type typ (K.ECast (value, typ)))
              | _ ->
                  begin match value.K.typ, ty, typ with
                  | ( K.TBuf _,
                      C.TScalar (C.TInteger (Unsigned Usize | Signed Isize)),
                      K.TInt (SizeT | PtrdiffT) )
                    when match source_kind with
                         | C.TRawPtr _ -> true
                         | _ -> false -> Some (K.with_type typ (K.ECast (value, typ)))
                  | _ -> cast_integer ty
                  end
              end
          | C.TRef _ | C.TRawPtr _ ->
              let typ = typ_of_ty env ty in
              if value.K.typ = typ then
                Some value
              else
                begin match
                  value.K.typ, typ
                with
                | K.TBuf _, K.TBuf _ -> Some (cast_raw_pointer typ value)
                | K.TInt (SizeT | PtrdiffT), K.TBuf _
                  when match ty with
                       | C.TRawPtr _ -> true
                       | _ -> false -> Some (K.with_type typ (K.ECast (value, typ)))
                | K.TApp (left, [ _; left_meta ]), K.TApp (right, [ _; right_meta ])
                  when is_dst_ref left && is_dst_ref right && left_meta = right_meta ->
                    Some (cast_raw_pointer typ value)
                | _ -> None
                end
          | C.TPattern (inner, _) -> wrap (ty :: seen) inner
          | C.TAdt _ when Option.is_some (enum_integer ty) -> cast_integer ty
          | _ ->
              Option.bind (field ty) (fun (name, field_ty) ->
                  Option.map
                    (fun value -> K.with_type (typ_of_ty env ty) (K.EFlat [ Some name, value ]))
                    (wrap (ty :: seen) field_ty))
      in
      wrap [] destination)

(** Decode only Rust's documented integer niche for Option<NonZero<T>>. Other Option layouts and
    wide scalar representations remain unsupported. Bind the integer once before testing the niche
    and rebuilding the nonzero wrappers; never reinterpret a C tagged union as an integer. *)
let nonzero_option_transmute env operand destination =
  let source = ty_of_operand operand in
  let matches pattern (tref : C.type_decl_ref) =
    Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
      (Charon.NameMatcher.mk_empty_maps ())
      (Charon.NameMatcher.parse_pattern pattern)
      tref.C.id tref.builtin tref.generics
  in
  let argument tref =
    let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
    match args.types with
    | [ item ] -> Some item
    | _ -> None
  in
  let nonzero =
    match destination with
    | C.TAdt option when matches "core::option::Option<@>" option ->
        begin match argument option with
        | Some (C.TAdt nonzero as ty)
          when matches "core::num::nonzero::NonZero<@>" nonzero && argument nonzero = Some source ->
            Some ty
        | _ -> None
        end
    | _ -> None
  in
  match nonzero, source, typ_of_ty env source with
  | Some nonzero, C.TScalar (C.TInteger _), K.TInt width
    when List.mem width
           [ UInt8; UInt16; UInt32; UInt64; Int8; Int16; Int32; Int64; SizeT; PtrdiffT ] ->
      let rec wrap seen ty value =
        if ty = source then
          Some value
        else if List.mem ty seen then
          None
        else
          match
            ty
          with
          | C.TPattern (inner, _) -> wrap (ty :: seen) inner value
          | C.TAdt tref ->
              let decl = env.get_nth_type tref.id in
              begin match decl.kind with
              | C.Struct [ field ] ->
                  let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                  let field_ty =
                    C.tsubst
                      (List.map (fun (c : C.constant_expr) -> c.kind) args.const_generics)
                      args.types field.field_ty
                  in
                  Option.map
                    (fun inner ->
                      K.with_type (typ_of_ty env ty)
                        (K.EFlat [ Some (struct_field_name 0 field), inner ]))
                    (wrap (ty :: seen) field_ty value)
              | _ -> None
              end
          | _ -> None
      in
      let value = expression_of_operand env operand in
      let binder, local = Krml.Helpers.mk_binding "nonzero_niche" value.K.typ in
      Option.map
        (fun wrapped ->
          let output = typ_of_ty env destination in
          let zero = K.with_type value.typ (K.EConstant (width, "0")) in
          let body =
            K.with_type output
              (K.EIfThenElse
                 ( mk_op_app Krml.Constant.Eq local [ zero ],
                   K.with_type output (K.ECons ("None", [])),
                   K.with_type output (K.ECons ("Some", [ wrapped ])) ))
          in
          Krml.Helpers.nest [ binder, value ] output body)
        (wrap [] nonzero local)
  | _ -> None

(** Copy the object representation between sized integers and equal-sized byte arrays, or between
    fixed arrays of supported integers. Fresh locals keep evaluation single-shot and avoid aliasing
    violations. This runtime lowering is not a C static constant expression; aggregate layouts and
    zero-sized array copies are deliberately not inferred. *)
let byte_array_transmute env operand destination =
  let target_pointer_bytes () =
    match
      List.map
        (fun (_, (info : C.target_info)) -> info.target_pointer_size)
        env.crate.target_information
    with
    | size :: rest when size > 0 && List.for_all (( = ) size) rest -> Some size
    | _ -> None
  in
  let scalar_size = function
    | C.TScalar (C.TInteger _) as ty ->
        begin match typ_of_ty env ty with
        | K.TInt ((UInt8 | UInt16 | UInt32 | UInt64 | Int8 | Int16 | Int32 | Int64) as width) ->
            Some (Krml.Constant.bytes_of_width width)
        | K.TInt (SizeT | PtrdiffT) -> target_pointer_bytes ()
        | _ -> None
        end
    | _ -> None
  in
  let byte_array = function
    | C.TArray (C.TScalar (C.TInteger (Unsigned U8)), { kind = CInteger count; _ }, _) ->
        Some (Charon.Scalars.get_val count)
    | _ -> None
  in
  let rec integer_array_size = function
    | C.TArray (element, { kind = CInteger count; _ }, _) ->
        let element_size =
          match scalar_size element with
          | Some size -> Some (Z.of_int size)
          | None -> integer_array_size element
        in
        let count = Charon.Scalars.get_val count in
        if Z.sign count < 0 then
          None
        else
          Option.map (Z.mul count) element_size
    | _ -> None
  in
  let source = ty_of_operand operand in
  let bytes =
    match
      scalar_size source, byte_array destination, byte_array source, scalar_size destination
    with
    | Some size, Some count, _, _ when Z.equal count (Z.of_int size) -> Some size
    | _, _, Some count, Some size when Z.equal count (Z.of_int size) -> Some size
    | _ ->
        begin match integer_array_size source, integer_array_size destination with
        | Some source_size, Some destination_size
          when Z.equal source_size destination_size
               && Z.sign source_size > 0
               && Z.fits_int source_size -> Some (Z.to_int source_size)
        | _ -> None
        end
  in
  Option.map
    (fun size ->
      let source_type = typ_of_ty env source and result_type = typ_of_ty env destination in
      let source_binder, source_value = Krml.Helpers.mk_binding "source_bits" source_type in
      let result_binder, result = Krml.Helpers.mk_binding ~mut:true "result_bits" result_type in
      let buffer ~const ty value =
        match byte_array ty with
        | Some _ ->
            K.with_type
              (K.TArray (K.TInt UInt8, (SizeT, string_of_int size)))
              (K.EField (value, "data"))
        | None ->
            let typ = K.TBuf (K.TInt UInt8, const) in
            let address = K.with_type (K.TBuf (value.K.typ, const)) (K.EAddrOf value) in
            K.with_type typ (K.ECast (address, typ))
      in
      let copy =
        Krml.Helpers.with_unit
          (K.EBufBlit
             ( buffer ~const:true source source_value,
               Krml.Helpers.zero_usize,
               buffer ~const:false destination result,
               Krml.Helpers.zero_usize,
               Krml.Helpers.mk_sizet size ))
      in
      Krml.Helpers.nest
        [
          source_binder, expression_of_operand env operand;
          result_binder, K.with_type result_type K.EAny;
        ]
        result_type
        (K.with_type result_type (K.ESequence [ copy; result ])))
    bytes

(** A union member occupies the union's starting address. Extract an exactly matching payload
    through union members and single-field wrappers; do not reinterpret unrelated field types. As
    with Rust transmute_unchecked, validity and equal storage size are the caller's contract. *)
let union_payload_transmute env operand destination =
  let rec extract seen ty value =
    if ty = destination then
      Some value
    else if List.mem ty seen then
      None
    else
      match
        ty
      with
      | C.TAdt { id; generics; builtin = None } ->
          let fields =
            match (env.get_nth_type id).kind with
            | C.Union fields -> fields
            | C.Struct [ field ] -> [ field ]
            | _ -> []
          in
          List.find_map
            (fun (index, field) ->
              let field_ty =
                C.tsubst
                  (List.map (fun (cg : C.constant_expr) -> cg.kind) generics.const_generics)
                  generics.types field.C.field_ty
              in
              let field_value =
                K.with_type (typ_of_ty env field_ty)
                  (K.EField (value, struct_field_name index field))
              in
              extract (ty :: seen) field_ty field_value)
            (List.mapi (fun index field -> index, field) fields)
      | _ -> None
  in
  extract [] (ty_of_operand operand) (expression_of_operand env operand)

(** Select a supported, representation-preserving transmute lowering without assuming layouts for
    opaque or arbitrary aggregate types. *)
let representation_transmute env operand destination =
  match representation_wrapper_transmute env operand destination with
  | Some _ as result -> result
  | None ->
      begin match byte_array_transmute env operand destination with
      | Some _ as result -> result
      | None ->
          let source = ty_of_operand operand in
          let source_type = typ_of_ty env source and destination_type = typ_of_ty env destination in
          let pointer_integer = function
            | C.TScalar (C.TInteger (Unsigned Usize | Signed Isize)) -> true
            | _ -> false
          in
          (* Raw thin pointers and pointer-sized integers share their address representation.
             Do not extend this to references, function pointers, fat pointers or other widths. *)
          begin match source, destination, source_type, destination_type with
          | C.TFnPtr source, C.TFnPtr destination, K.TArrow _, K.TArrow _
            when source.binder_value.abi = destination.binder_value.abi
                 && (not source.binder_value.is_variadic)
                 && not destination.binder_value.is_variadic ->
              let value = expression_of_operand env operand in
              Some
                (K.with_type destination_type
                   (K.EApp
                      ( Builtin.expr_of_builtin_t Builtin.function_pointer_transmute
                          [ source_type; destination_type ],
                        [ value ] )))
          | C.TRawPtr _, _, K.TBuf _, K.TInt (SizeT | PtrdiffT) when pointer_integer destination ->
              Some
                (K.with_type destination_type
                   (K.ECast (expression_of_operand env operand, destination_type)))
          | _, C.TRawPtr _, K.TInt (SizeT | PtrdiffT), K.TBuf _ when pointer_integer source ->
              Some
                (K.with_type destination_type
                   (K.ECast (expression_of_operand env operand, destination_type)))
          | _ -> None
          end
      end

let expression_of_transmute env operand destination =
  match nonzero_option_transmute env operand destination with
  | Some _ as result -> result
  | None ->
      begin match union_payload_transmute env operand destination with
      | Some _ as result -> result
      | None -> representation_transmute env operand destination
      end

(** Reverse bytes of fixed-width integers with unsigned shifts. Bind the argument once and return
    None for unsupported widths; no host endianness assumption is needed. *)
let integer_byte_swap (argument : K.expr) =
  match argument.typ with
  | K.TInt ((UInt8 | UInt16 | UInt32 | UInt64 | Int8 | Int16 | Int32 | Int64) as width) ->
      let bytes = Krml.Constant.bytes_of_width width in
      let unsigned_width =
        match bytes with
        | 1 -> Krml.Constant.UInt8
        | 2 -> Krml.Constant.UInt16
        | 4 -> Krml.Constant.UInt32
        | _ -> Krml.Constant.UInt64
      in
      let unsigned_type = K.TInt unsigned_width in
      let binder, value = Krml.Helpers.mk_binding "swap_bytes" unsigned_type in
      let constant n = K.with_type unsigned_type (K.EConstant (unsigned_width, string_of_int n)) in
      let pieces =
        List.init bytes (fun index ->
            let byte =
              mk_op_app Krml.Constant.BAnd
                (mk_op_app Krml.Constant.BShiftR value [ constant (8 * index) ])
                [ constant 255 ]
            in
            mk_op_app Krml.Constant.BShiftL byte [ constant (8 * (bytes - index - 1)) ])
      in
      let result =
        List.fold_left
          (fun a b -> mk_op_app Krml.Constant.BOr a [ b ])
          (List.hd pieces) (List.tl pieces)
      in
      Some
        (Krml.Helpers.nest
           [ binder, K.with_type unsigned_type (K.ECast (argument, unsigned_type)) ]
           argument.typ
           (K.with_type argument.typ (K.ECast (result, argument.typ))))
  | _ -> None

(** Count the bits of the original width, not the sign extension introduced by widening to u64.
    Preserve the destination type recorded in LLBC rather than assuming an intrinsic signature. *)
let population_count env operand destination =
  let value = expression_of_operand env operand in
  let unsigned =
    match value.K.typ with
    | K.TInt (UInt8 | Int8) -> Some Krml.Constant.UInt8
    | K.TInt (UInt16 | Int16) -> Some Krml.Constant.UInt16
    | K.TInt (UInt32 | Int32) -> Some Krml.Constant.UInt32
    | K.TInt (UInt64 | Int64) -> Some Krml.Constant.UInt64
    | K.TInt (SizeT | PtrdiffT) -> Some Krml.Constant.SizeT
    | _ -> None
  in
  Option.map
    (fun width ->
      let unsigned_type = K.TInt width in
      let bits = K.with_type unsigned_type (K.ECast (value, unsigned_type)) in
      let bits = K.with_type (K.TInt UInt64) (K.ECast (bits, K.TInt UInt64)) in
      let result =
        K.with_type (K.TInt UInt32) (K.EApp (Builtin.expr_of_builtin Builtin.bit_count64, [ bits ]))
      in
      let typ = typ_of_ty env destination in
      K.with_type typ (K.ECast (result, typ)))
    unsigned

(** Count high or low zero bits at the original scalar width using the selected helper.
    Pointer-sized widths come from LLBC targets; inconsistent or wider-than-u64 representations
    remain unsupported. Signed inputs first lose any widening sign extension. *)
let zero_bit_count env builtin operand destination =
  let value = expression_of_operand env operand in
  let representation =
    match value.K.typ with
    | K.TInt (UInt8 | Int8) -> Some (Krml.Constant.UInt8, 8)
    | K.TInt (UInt16 | Int16) -> Some (Krml.Constant.UInt16, 16)
    | K.TInt (UInt32 | Int32) -> Some (Krml.Constant.UInt32, 32)
    | K.TInt (UInt64 | Int64) -> Some (Krml.Constant.UInt64, 64)
    | K.TInt (SizeT | PtrdiffT) ->
        begin match
          List.map
            (fun (_, (target : C.target_info)) -> 8 * target.target_pointer_size)
            env.crate.target_information
        with
        | width :: rest when width > 0 && width <= 64 && List.for_all (( = ) width) rest ->
            Some (Krml.Constant.SizeT, width)
        | _ -> None
        end
    | _ -> None
  in
  Option.map
    (fun (width, bits) ->
      let unsigned = K.with_type (K.TInt width) (K.ECast (value, K.TInt width)) in
      let unsigned = K.with_type (K.TInt UInt64) (K.ECast (unsigned, K.TInt UInt64)) in
      let width = K.with_type (K.TInt UInt32) (K.EConstant (UInt32, string_of_int bits)) in
      let result =
        K.with_type (K.TInt UInt32) (K.EApp (Builtin.expr_of_builtin builtin, [ unsigned; width ]))
      in
      let typ = typ_of_ty env destination in
      K.with_type typ (K.ECast (result, typ)))
    representation

(** Return the compiler-provided intrinsic name, independently of mono name suffixes. *)
let intrinsic_name env (pointer : C.fn_ptr) =
  match pointer.kind with
  | Fun id ->
      let declaration = env.get_nth_function id in
      begin match declaration.body with
      | IntrinsicBody (name, _) -> Some name
      | OpaqueBody when not declaration.item_meta.is_local ->
          (* Rust exposes branch hints as opaque wrappers rather than intrinsic bodies. *)
          begin match pure_lid_of_name env (pure_c_name declaration.item_meta.name) with
          | [ "core"; "intrinsics" ], (("likely" | "unlikely") as name) -> Some name
          | [ "core"; "intrinsics" ], "miri_promise_symbolic_alignment" ->
              Some "miri_promise_symbolic_alignment"
          | [ "core"; "mem" ], "zeroed" -> Some "zeroed"
          | _ -> None
          end
      | _ -> None
      end
  | _ -> None

(** Recover concrete type arguments carried by a mono declaration name, or ordinary call-site
    arguments for polymorphic input. Late-bound lifetimes do not affect layout queries. *)
let intrinsic_type_arguments env (pointer : C.fn_ptr) =
  let generics =
    match pointer.kind with
    | C.Fun id ->
        begin match try_get_mono_from_name (env.get_nth_function id).item_meta.name with
        | Some arguments -> arguments.binder_value
        | None -> pointer.generics
        end
    | _ -> pointer.generics
  in
  generics.types

(** Construct zero values only when every component admits the all-zero Rust representation.
    References, refinements, opaque types, enums and unions remain unsupported: their validity
    cannot be inferred from their C placeholder or from size alone. *)
let zero_initialized_value env ty =
  let rec all = function
    | [] -> Some []
    | Some value :: rest -> Option.map (fun rest -> value :: rest) (all rest)
    | None :: _ -> None
  in
  let rec zero seen ty =
    if List.mem ty seen then
      None
    else
      let typ = typ_of_ty env ty in
      let make node = Some (K.with_type typ node) in
      match ty with
      | C.TScalar C.TBool -> make (K.EBool false)
      | C.TScalar C.TChar -> make (K.EConstant (UInt32, "0"))
      | C.TScalar (C.TInteger (Signed I128 | Unsigned U128)) -> None
      | C.TScalar (C.TInteger integer) -> make (K.EConstant (width_of_integer_type integer, "0"))
      | C.TScalar (C.TFloat ((C.F32 | C.F64) as width)) ->
          make (K.EConstant (float_width width, "0.0"))
      | C.TRawPtr _ ->
          begin match typ with
          | K.TBuf _ -> make (K.ECast (Krml.Helpers.zero_usize, typ))
          | _ -> None
          end
      | C.TAdt ({ builtin = Some TTuple; _ } as reference) ->
          let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
          Option.bind
            (all (List.map (zero (ty :: seen)) arguments.types))
            (function
              | [] -> make K.EUnit
              | [ value ] -> Some value
              | values -> make (K.ETuple values))
      | C.TAdt { id; generics; builtin = None } ->
          begin match (env.get_nth_type id).kind with
          | C.Struct fields ->
              let values =
                List.mapi
                  (fun index field ->
                    let field_ty =
                      C.tsubst
                        (List.map
                           (fun (constant : C.constant_expr) -> constant.kind)
                           generics.const_generics)
                        generics.types field.C.field_ty
                    in
                    Option.map
                      (fun value -> Some (struct_field_name index field), value)
                      (zero (ty :: seen) field_ty))
                  fields
              in
              Option.bind (all values) (fun fields -> make (K.EFlat fields))
          | _ -> None
          end
      | _ -> None
  in
  zero [] ty

(** Answer layout intrinsics using concrete compiler layout facts when available. In particular, do
    not query C's nonempty placeholder for a Rust zero-sized type, or erase explicit alignment.
    Arrays inherit element alignment and multiply the element size by their element count. *)
let rec intrinsic_layout_query env align ty =
  let fallback () =
    expression_of_constant_value env
      (if align then
         C.CAlignOf ty
       else
         C.CSizeOf ty)
  in
  match ty with
  | C.TAdt { builtin = Some TTuple; generics = { types = []; _ }; _ } ->
      Krml.Helpers.mk_sizet
        (if align then
           1
         else
           0)
  | C.TAdt { id; _ } ->
      let constants =
        List.map
          (fun (_, (layout : C.layout)) ->
            let size =
              if align then
                layout.align
              else
                layout.size
            in
            match size.chosen with
            | Some (C.SizeExprConstant { kind = C.CInteger value; _ }) -> Some value
            | _ -> None)
          (env.get_nth_type id).layout
      in
      begin match constants with
      | Some value :: rest when List.for_all (( = ) (Some value)) rest ->
          expression_of_integer_value value
      | _ -> fallback ()
      end
  | C.TArray (element, count, _) ->
      let size = intrinsic_layout_query env align element in
      if align then
        size
      else
        mk_op_app Krml.Constant.Mult size [ expression_of_const_generic env count ]
  | _ -> fallback ()

(** Offset a thin pointer with Rust's wrapping address arithmetic. Use Rust element layout,
    including zero-sized types, and leave unknown fat-pointer representations unsupported. *)
let intrinsic_wrapping_pointer_offset env pointer base count destination =
  match intrinsic_type_arguments env pointer with
  | [ element ] ->
      let base = expression_of_operand env base and count = expression_of_operand env count in
      let typ = typ_of_ty env destination in
      begin match base.typ, count.typ, typ with
      | K.TBuf _, K.TInt PtrdiffT, K.TBuf _ ->
          let erased = K.TBuf (Builtin.c_void_t, true) in
          let base = K.with_type erased (K.ECast (base, erased)) in
          let size = intrinsic_layout_query env false element in
          let result =
            K.with_type erased
              (K.EApp
                 (Builtin.expr_of_builtin Builtin.wrapping_pointer_offset, [ base; count; size ]))
          in
          Some (K.with_type typ (K.ECast (result, typ)))
      | _ -> None
      end
  | _ -> None

(** Subtract byte views within the Rust same-allocation contract, then divide by the Rust element
    size. Equal pointers return zero without C pointer subtraction, including equal null pointers.
    Known zero-sized elements stay unsupported; the standard wrapper retains its panic check. *)
let intrinsic_pointer_distance env pointer left right destination =
  match intrinsic_type_arguments env pointer with
  | [ element ] ->
      let size = intrinsic_layout_query env false element in
      let rec zero_size expression =
        match expression.K.node with
        | K.EConstant (_, "0") -> true
        | K.EApp ({ node = K.EOp (Mult, _); _ }, [ left; right ]) ->
            zero_size left || zero_size right
        | _ -> false
      in
      if zero_size size then
        None
      else
        let left = expression_of_operand env left and right = expression_of_operand env right in
        begin match left.typ, right.typ with
        | K.TBuf _, K.TBuf _ ->
            let bytes = K.TBuf (K.TInt UInt8, true) in
            let cast value = K.with_type bytes (K.ECast (value, bytes)) in
            let elements =
              K.with_type (K.TInt PtrdiffT)
                (K.EApp
                   ( Builtin.expr_of_builtin Builtin.pointer_distance,
                     [ cast left; cast right; size ] ))
            in
            let typ = typ_of_ty env destination in
            Some (K.with_type typ (K.ECast (elements, typ)))
        | _ -> None
        end
  | _ -> None

(** Copy complete elements through the backend's typed blit. Zero-sized Rust elements copy no bytes
    but still evaluate every operand. Leave unresolved generic representations unsupported rather
    than copying C placeholder bytes for a type that might become zero-sized. *)
let intrinsic_copy_nonoverlapping env pointer operands =
  match intrinsic_type_arguments env pointer, operands with
  | [ ty ], [ source; destination; count ] ->
      let has_generic =
        object
          inherit [_] K.reduce_typ
          method zero = false
          method plus = ( || )
          method! visit_TBound _ _ = true
        end
          #visit_typ () (typ_of_ty env ty)
      in
      if has_generic then
        None
      else
        let source = expression_of_operand env source in
        let destination = expression_of_operand env destination in
        let count = expression_of_operand env count in
        let rec zero expression =
          match expression.K.node with
          | K.EConstant (_, "0") -> true
          | K.EApp ({ node = K.EOp (Mult, _); _ }, [ left; right ]) -> zero left || zero right
          | _ -> false
        in
        let body =
          if zero (intrinsic_layout_query env false ty) then
            K.ESequence
              (List.map
                 (fun value -> Krml.Helpers.with_unit (K.EIgnore value))
                 [ source; destination; count ]
              @ [ Krml.Helpers.eunit ])
          else
            K.EBufBlit (source, Krml.Helpers.zero_usize, destination, Krml.Helpers.zero_usize, count)
        in
        Some (Krml.Helpers.with_unit body)
  | _ -> None

(** Decide only inhabitation facts justified by the LLBC type or compiler layout predicates. Unknown
    generic or target-dependent facts stay unresolved rather than being assumed true. *)
let assert_inhabited env (pointer : C.fn_ptr) =
  let rec all operation identity values =
    List.fold_left
      (fun result value ->
        match result, value with
        | Some left, Some right -> Some (operation left right)
        | Some left, None when left <> identity -> Some left
        | None, Some right when right <> identity -> Some right
        | _ -> None)
      (Some identity) values
  and inhabited seen ty =
    if List.mem ty seen then
      None
    else
      match
        ty
      with
      | C.TNever -> Some false
      | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ | C.TFnDef _ -> Some true
      | C.TAdt { builtin = Some TTuple; generics; _ } ->
          all ( && ) true (List.map (inhabited (ty :: seen)) generics.types)
      | C.TArray (base, length, _) ->
          begin match length.kind with
          | C.CInteger value
            when Big_int_Z.eq_big_int (Charon.Scalars.get_val value) Big_int_Z.zero_big_int ->
              Some true
          | C.CInteger _ -> inhabited (ty :: seen) base
          | _ -> None
          end
      | C.TAdt { id; _ } ->
          let layouts = (env.get_nth_type id).layout in
          let values =
            List.map
              (fun (_, (layout : C.layout)) -> predicate (ty :: seen) layout.inhabited)
              layouts
          in
          begin match values with
          | Some result :: rest when List.for_all (( = ) (Some result)) rest -> Some result
          | _ -> None
          end
      | _ -> None
  and predicate seen = function
    | C.InhabitedPredicateTrue -> Some true
    | C.InhabitedPredicateFalse -> Some false
    | C.InhabitedPredicateGenericType ty -> inhabited seen ty
    | C.InhabitedPredicateAnd values -> all ( && ) true (List.map (predicate seen) values)
    | C.InhabitedPredicateOr values -> all ( || ) false (List.map (predicate seen) values)
    | C.InhabitedPredicateConstIsZero value ->
        begin match value.kind with
        | C.CInteger value ->
            Some (Big_int_Z.eq_big_int (Charon.Scalars.get_val value) Big_int_Z.zero_big_int)
        | _ -> None
        end
  in
  match intrinsic_type_arguments env pointer with
  | [ ty ] ->
      Option.map
        (fun valid ->
          if valid then
            Krml.Helpers.eunit
          else
            Krml.Helpers.with_unit (K.EAbort (Some K.TUnit, Some "uninhabited type")))
        (inhabited [] ty)
  | _ -> None

(** Saturate unsigned addition using the wrapped result and its carry. Bind both operands once;
    pointer-sized integers use the target C size_t width rather than an assumed bit count. *)
let unsigned_saturating_add (left : K.expr) (right : K.expr) =
  match left.typ with
  | K.TInt ((UInt8 | UInt16 | UInt32 | UInt64 | SizeT) as width) when left.typ = right.typ ->
      let left_binder, lhs = Krml.Helpers.mk_binding "saturating_lhs" left.typ in
      let right_binder, rhs = Krml.Helpers.mk_binding "saturating_rhs" right.typ in
      let result_binder, result = Krml.Helpers.mk_binding "saturating_sum" left.typ in
      let sum =
        K.with_type left.typ (K.ECast (mk_op_app Krml.Constant.Add lhs [ rhs ], left.typ))
      in
      let zero = K.with_type left.typ (K.EConstant (width, "0")) in
      let maximum =
        match width with
        | UInt8 -> K.with_type left.typ (K.EConstant (width, "255"))
        | UInt16 -> K.with_type left.typ (K.EConstant (width, "65535"))
        | _ -> mk_op_app Krml.Constant.BNot zero []
      in
      Some
        (Krml.Helpers.nest
           [ left_binder, left; right_binder, right; result_binder, sum ]
           left.typ
           (K.with_type left.typ
              (K.EIfThenElse (mk_op_app Krml.Constant.Lt result [ lhs ], maximum, result))))
  | _ -> None

(** Saturate subtraction for unsigned scalar widths. Evaluate each operand once and subtract only
    when the left operand is at least the right operand; otherwise return zero. Unsupported signed
    and non-scalar representations retain the ordinary intrinsic path. *)
let unsigned_saturating_sub (left : K.expr) (right : K.expr) =
  match left.typ with
  | K.TInt ((UInt8 | UInt16 | UInt32 | UInt64 | SizeT) as width) when left.typ = right.typ ->
      let left_binder, lhs = Krml.Helpers.mk_binding "saturating_lhs" left.typ in
      let right_binder, rhs = Krml.Helpers.mk_binding "saturating_rhs" right.typ in
      let zero = K.with_type left.typ (K.EConstant (width, "0")) in
      let difference = mk_op_app Krml.Constant.Sub lhs [ rhs ] in
      Some
        (Krml.Helpers.nest
           [ left_binder, left; right_binder, right ]
           left.typ
           (K.with_type left.typ
              (K.EIfThenElse (mk_op_app Krml.Constant.Lt lhs [ rhs ], zero, difference))))
  | _ -> None

(** Compute wrapped results and overflow flags. Small integers use safe 64-bit intermediates; wide
    and pointer-sized integers use runtime helpers with unsigned representation arithmetic. Return
    None for unsupported types or operators, never overflowing signed C arithmetic. *)
let checked_integer_arithmetic op (left : K.expr) (right : K.expr) result_type =
  match left.typ with
  | K.TInt ((UInt64 | Int64 | SizeT | PtrdiffT) as width)
    when left.typ = right.typ && List.mem op [ Krml.Constant.Add; Sub; Mult ] ->
      let result_binder, wrapped = Krml.Helpers.mk_binding ~mut:true "wrapped" left.typ in
      let overflow_binder, overflow = Krml.Helpers.mk_binding "overflow" K.TBool in
      let builtin = Builtin.checked_arithmetic op width in
      let address = K.with_type (K.TBuf (left.typ, false)) (K.EAddrOf wrapped) in
      let call =
        K.with_type K.TBool (K.EApp (Builtin.expr_of_builtin builtin, [ left; right; address ]))
      in
      let result = K.with_type result_type (K.ETuple [ wrapped; overflow ]) in
      Some
        (Krml.Helpers.nest
           [ result_binder, K.with_type left.typ K.EAny; overflow_binder, call ]
           result_type result)
  | K.TInt ((Int8 | Int16 | Int32 | UInt8 | UInt16 | UInt32) as width)
    when left.typ = right.typ
         && List.mem op [ Krml.Constant.Add; Krml.Constant.Sub; Krml.Constant.Mult ] ->
      let signed = Krml.Constant.is_signed width in
      let wide_width =
        if signed then
          Krml.Constant.Int64
        else
          Krml.Constant.UInt64
      in
      let wide_type = K.TInt wide_width in
      let widen value = K.with_type wide_type (K.ECast (value, wide_type)) in
      let computed = mk_op_app op (widen left) [ widen right ] in
      let binder, value = Krml.Helpers.mk_binding "wide_result" wide_type in
      let bits = 8 * Krml.Constant.bytes_of_width width in
      let high =
        Z.pred
          (Z.shift_left Z.one
             (if signed then
                bits - 1
              else
                bits))
      in
      let constant z = K.with_type wide_type (K.EConstant (wide_width, Z.to_string z)) in
      let above = mk_op_app Krml.Constant.Gt value [ constant high ] in
      let overflow =
        if signed then
          let low = Z.neg (Z.shift_left Z.one (bits - 1)) in
          Krml.Helpers.mk_or (mk_op_app Krml.Constant.Lt value [ constant low ]) above
        else
          above
      in
      let wrapped = K.with_type left.typ (K.ECast (value, left.typ)) in
      let result = K.with_type result_type (K.ETuple [ wrapped; overflow ]) in
      Some (Krml.Helpers.nest [ binder, computed ] result_type result)
  | _ -> None

(** Preserve the distinction between compile-time checks and the crate's runtime flags until global
    initializer calls have been expanded. *)
let check_query enabled =
  K.with_type K.TBool
    (K.EApp
       (Builtin.expr_of_builtin Builtin.const_eval_check, [ K.with_type K.TBool (K.EBool enabled) ]))

let expression_of_rvalue (env : env) (p : C.rvalue) expected_ty : K.expr =
  match p with
  | C.NullaryOp C.UbChecks -> check_query env.crate.runtime_checks.ub_checks
  | C.NullaryOp C.OverflowChecks -> check_query env.crate.runtime_checks.overflow_checks
  | C.NullaryOp C.ContractChecks -> check_query env.crate.runtime_checks.contract_checks
  | C.Len (place, _, _) ->
      let _, _, length = buffer_of_place env place in
      length
  | Use (op, _) -> expression_of_operand env op
  (* Generally, MIR / current LLBC is guaranteed to apply [Deref] only to places that are
     references or raw pointers, in these cases [&*p] == [p].
     The [Deref] traits types are desugared to function calls to [deref].
     The ONLY exception is when the place is a [Box]. That is, MIR/LLBC might generate [*b]
     where [b] is a [Box]. This refers to taking the value out of the [Box].
     Recall that [Box] is a wrapper of [Unique], which is in turn a wrapper of a [NonNull],
     which is a wrapper of a raw pointer. Hence, [*b] when [b] is a [Box] is equivalent to
     [*(b.0.pointer.pointer)]. This is a compiler magic.

     However, in Eurydice *now*, [Box] types are instantly unboxed to raw pointers, which
     coincides exactly with our current implementation, hence no extra handling is needed.
     In the future however, we might want to handle [Box] types differently, so this is a note
     to ourselves to be careful with this.
     *)
  | RvRef ({ kind = PlaceProjection (p, Deref); _ }, _, _)
  | RawPtr ({ kind = PlaceProjection (p, Deref); _ }, _, _) ->
      (* Notably, this is NOT simply an optimisation, as this represents re-borrowing, and [p] might
         be a reference to DST (fat pointer). *)
      (* This also works for when the case has metadata, simply ignore it *)
      maybe_reborrow_slice (typ_of_ty env expected_ty) (expression_of_place env p)
  | RvRef (p, bk, metadata) ->
      let metadata = expression_of_operand env metadata in
      let e = expression_of_place ~addressable:true env p in
      mk_reference ~const:(const_of_borrow_kind bk) e metadata
  | RawPtr (p, rk, metadata) ->
      let metadata = expression_of_operand env metadata in
      let e = expression_of_place ~addressable:true env p in
      mk_reference ~const:(const_of_ref_kind rk) e metadata
  | UnaryOp (Cast (CastScalar dst), e) ->
      let dst = typ_of_scalar_ty env dst in
      K.with_type dst (K.ECast (expression_of_operand env e, dst))
  | UnaryOp (Cast (CastRawPtr to_), e) ->
      let dst = typ_of_ty env to_ in
      cast_raw_pointer dst (expression_of_operand env e)
  | UnaryOp (Cast (CastPtrWithExposedProvenance destination as cast), operand) ->
      begin match expression_of_transmute env operand destination with
      | Some value -> value
      | None ->
          failwith
            ("Unsupported address cast: " ^ Charon.Print.cast_kind_to_string env.format_env cast)
      end
  | UnaryOp (Cast CastPtrExposeProvenance, operand) ->
      let value = expression_of_operand env operand in
      let pointer =
        match value.typ with
        | K.TApp (lid, [ base; _ ]) when is_dst_ref lid ->
            K.with_type (K.TBuf (base, lid = Builtin.dst_ref_shared)) (K.EField (value, "ptr"))
        | _ -> value
      in
      let destination = typ_of_ty env expected_ty in
      begin match pointer.typ, destination with
      | (K.TBuf _ | K.TArrow _), K.TInt SizeT ->
          K.with_type destination (K.ECast (pointer, destination))
      | _ -> failwith "Unsupported pointer exposure representation"
      end
  | UnaryOp (Cast (CastTransmute (TScalar (TInteger (Unsigned Usize)) as to_)), e)
    when match ty_of_operand e with
         | TRawPtr _ -> true
         | _ -> false ->
      let dst = typ_of_ty env to_ in
      K.with_type dst (K.ECast (expression_of_operand env e, dst))
  | UnaryOp (Cast (CastTransmute destination as cast), operand) ->
      begin match expression_of_transmute env operand destination with
      | Some value -> value
      | None when erase_cast_regions (ty_of_operand operand) = erase_cast_regions expected_ty ->
          expression_of_operand env operand
      | None ->
          failwith ("unknown cast: `" ^ Charon.Print.cast_kind_to_string env.format_env cast ^ "`")
      end
  | UnaryOp (Cast CastFnDefToFnPtr, e) ->
      (* From FnDef to FnPtr *)
      let from = ty_of_operand e in
      let from =
        match from with
        | TFnDef f -> f
        | _ -> assert false
      in
      let to_ =
        match expected_ty with
        | TFnPtr f -> f
        | _ -> assert false
      in
      if Charon.Substitute.lookup_fndef_sig env.crate from = Some to_ then
        expression_of_operand env e
      else
        let dst = typ_of_ty env expected_ty in
        K.with_type dst (K.ECast (expression_of_operand env e, dst))
  | UnaryOp (Cast CastFnPtrToUnsafe, e) ->
      (* possible safe fn to unsafe fn, same in C *)
      expression_of_operand env e
  | UnaryOp (Cast (CastSubtype _), e) -> expression_of_operand env e
  | UnaryOp (Cast (CastUnsize (ty_to, meta, _) as ck), e) ->
      (* DSTs: we support going from &T<S1> to &T<S2> where S1 is sized,  S2 is
         unsized and &T<S2> becomes a fat pointer. The base case is from &T<[U;N]>
         to T<[U]>. See test/more_dst.rs for user-defined DST case. We build this
         coercion by hand, and slightly violate C's strict aliasing rules. *)
      let ty_from = ty_of_operand e in
      let t_from = typ_of_ty env ty_from and t_to = typ_of_ty env ty_to in
      let e = expression_of_operand env e in
      begin match meta, t_from, destruct_arr_dst_ref t_to with
      | MetaVTableUpcast [], _, _
        when t_from = t_to && erase_cast_regions ty_from = erase_cast_regions ty_to ->
          (* Weakening only the trait object's lifetime retains its data and vtable. A real
             supertrait upcast or mutability change must not take this identity path. *)
          e
      | MetaVTable (_, metadata), TBuf (_, source_const), _ ->
          begin match t_to with
          | TApp (lid, [ element; metadata_type ]) when is_dst_ref lid && element = Builtin.c_void_t
            ->
              let const = lid = Builtin.dst_ref_shared in
              if source_const && not const then
                failwith "Trait unsizing cannot turn a shared pointer into mutable storage";
              let pointer_type = K.TBuf (element, const) in
              let pointer = K.with_type pointer_type (K.ECast (e, pointer_type)) in
              let metadata = expression_of_typed_constant env metadata in
              let metadata =
                if metadata.K.typ = metadata_type then
                  metadata
                else
                  K.with_type metadata_type (K.ECast (metadata, metadata_type))
              in
              K.with_type t_to (K.EFlat [ Some "ptr", pointer; Some "meta", metadata ])
          | _ -> failwith "Unsupported nested trait-object unsizing representation"
          end
      | MetaLength cg, TBuf (base, source_const), _
        when (match base with
               | K.TInt UInt8 -> true
               | K.TCgApp (K.TApp (lid_arr, [ K.TInt UInt8 ]), _) -> lid_arr = Builtin.arr
               | _ -> false)
             &&
             match t_to with
             | K.TApp (lid, [ element; K.TInt SizeT ]) ->
                 is_dst_ref lid && element = Builtin.c_char_t
             | _ -> false ->
          (* Evaluated strings may point to the byte array or its first element. Their C
             element is char, not uint8_t; retain the address and LLBC's explicit byte length. *)
          let const =
            match t_to with
            | K.TApp (lid, _) -> lid = Builtin.dst_ref_shared
            | _ -> assert false
          in
          if source_const && not const then
            failwith "String unsizing cannot turn shared storage mutable";
          let pointer_type = K.TBuf (Builtin.c_char_t, const) in
          let ptr = K.with_type pointer_type (K.ECast (e, pointer_type)) in
          let len = expression_of_const_generic env cg in
          Builtin.dst_new ~const ~len ~ptr Builtin.c_char_t
      | MetaLength cg, TBuf (t_from_base, const), Some (lid2, t_u)
        when destruct_named_typ t_from_base = Some lid2 ->
          (* Cast from a struct whose last field is `t data[n]` to a struct whose last field is
             `Eurydice_derefed_slice data` (a.k.a. `char data[]`) *)
          let len = expression_of_const_generic env cg in
          let ptr = K.with_type (TBuf (t_u, const)) (K.ECast (e, TBuf (t_u, const))) in
          Builtin.dst_new ~const ~len ~ptr t_u
      | MetaLength cg, TBuf (K.TCgApp (K.TApp (lid_arr, [ t ]), _), _), _ when lid_arr = Builtin.arr
        ->
          (* Cast from Box<[T;N]> (represented as a mut reference to an array) to Box<[T]> (which we
               represent as a slice). See the translation of types. *)
          let len = expression_of_const_generic env cg in
          let const =
            match t_to with
            | K.TApp (dst_ref_hd, _) when dst_ref_hd = Builtin.dst_ref_shared -> true
            | K.TApp (dst_ref_hd, _) when dst_ref_hd = Builtin.dst_ref_mut -> false
            | _ -> assert false
          in
          let array_to_slice =
            RustNames.builtin_of_function
              (if const then
                 Builtin.array_to_slice_func_shared
               else
                 Builtin.array_to_slice_func_mut)
          in
          let t_without_cg = array_to_slice.typ in
          (* array_to_slice: size_t -> arr -> Eurydice_slice 0 *)
          let array_to_slice = Builtin.(expr_of_builtin array_to_slice) in
          let diff = List.length env.binders - List.length env.cg_binders in
          let array_to_slice =
            K.with_type
              Krml.DeBruijn.(subst_t t 0 (subst_ct diff len 0 t_without_cg))
              (K.ETApp (array_to_slice, [ len ], [], [ t ]))
          in
          K.(with_type (Builtin.mk_slice ~const t) (EApp (array_to_slice, [ e ])))
      | _, _, _ ->
          Krml.KPrint.bprintf "t_to = %a\n" ptyp t_to;
          Krml.KPrint.bprintf "destruct_arr_dst_ref t_to = None? %b\n"
            (destruct_arr_dst_ref t_to = None);
          Krml.Warn.fatal_error "unknown unsize cast: `%s`\nt_to=%a\nt_from=%a"
            (Charon.Print.cast_kind_to_string env.format_env ck)
            ptyp t_to ptyp t_from
      end
  | UnaryOp (Cast (CastConcretize (to_ty, path)), e) -> (
      (* Concretization cast is a no-op at runtime *)
      let op_e = expression_of_operand env e in
      let typ = typ_of_ty env to_ty in
      match get_dst_ref_base op_e with
      | Some base_ptr -> K.(with_type typ (ECast (base_ptr, typ)))
      | None ->
          failwith
            ("unknown concretize cast: `"
            ^ Charon.Print.cast_kind_to_string env.format_env (CastConcretize (to_ty, path))
            ^ "`"))
  (* | UnaryOp (PtrMetadata, e) ->
    let e = expression_of_operand env e in begin
    match e.typ with
    | TApp (lid, [ _; meta_ty ]) when lid = Builtin.dst_ref ->
      K.(with_type meta_ty (EField (e, "meta")))
    (* In cases like `PtrMetadata(T)` when `T` is a type variable or some types with unresolved type variable,
       We cannot tell the correct metadata type from it until fully monomorphized.
       But we can surely rely on monomorphized LLBC, and we ignore handling such cases in Eurydice. *)
    | ty when has_unresolved_generic ty ->
      failwith "Eurydice do not handle ptr-metadata for generic types. Consider using monomorphized LLBC."
    (* Otherwise, fetching ptr-metadata from a non-DST simply results in `()`
       When a type is fully resolved and it is not `Eurydice::DstRef`, we can be confident that it is not a DST. *)
    | _ -> K.with_type TUnit K.EUnit
    end *)
  | UnaryOp (op, o1) -> mk_op_app (op_of_unop op) (expression_of_operand env o1) []
  | BinaryOp (((AddChecked | SubChecked | MulChecked) as op), o1, o2) ->
      let op =
        match op with
        | AddChecked -> Krml.Constant.Add
        | SubChecked -> Krml.Constant.Sub
        | MulChecked -> Krml.Constant.Mult
        | _ -> assert false
      in
      begin match
        checked_integer_arithmetic op (expression_of_operand env o1) (expression_of_operand env o2)
          (typ_of_ty env expected_ty)
      with
      | Some result -> result
      | None -> failwith "Unsupported checked integer arithmetic operand types"
      end
  | BinaryOp (Cmp, o1, o2) ->
      (* A three-way comparison must not subtract the operands: that can overflow. Bind each
         operand once, then construct Ordering using its real declared variant names. *)
      let left = expression_of_operand env o1 and right = expression_of_operand env o2 in
      let result_type = typ_of_ty env expected_ty in
      let variant name =
        match expected_ty with
        | C.TAdt { id; builtin = None; _ } ->
            let decl = env.get_nth_type id in
            begin match decl.kind with
            | C.Enum variants ->
                if
                  not
                    (List.exists
                       (fun (v : C.variant) -> v.variant_name = name && v.fields = [])
                       variants)
                then
                  fail "Cmp result is not a fieldless Ordering enum";
                let lid = lid_of_name env decl.item_meta.name in
                K.with_type result_type (K.EEnum (mk_enum_case lid name))
            | _ -> fail "Cmp result is not an Ordering enum"
            end
        | _ -> fail "Unsupported Cmp result type"
      in
      let bound_left = K.with_type left.typ (K.EBound 1) in
      let bound_right = K.with_type right.typ (K.EBound 0) in
      let less = mk_op_app Krml.Constant.Lt bound_left [ bound_right ] in
      let equal = mk_op_app Krml.Constant.Eq bound_left [ bound_right ] in
      let result =
        K.with_type result_type
          (K.EIfThenElse
             ( less,
               variant "Less",
               K.with_type result_type (K.EIfThenElse (equal, variant "Equal", variant "Greater"))
             ))
      in
      K.with_type result_type
        (K.ELet
           ( Krml.Helpers.fresh_binder "cmp_left" left.typ,
             left,
             K.with_type result_type
               (K.ELet
                  ( Krml.Helpers.fresh_binder "cmp_right" right.typ,
                    Krml.DeBruijn.lift 1 right,
                    result )) ))
  | BinaryOp (((Lt | Le | Gt | Ge) as op), o1, o2)
    when let rec thin_raw_pointer ty =
           match ty with
           | C.TRawPtr _ ->
               begin match typ_of_ty env ty with
               | K.TBuf _ -> true
               | _ -> false
               end
           | C.TPattern (inner, _) -> thin_raw_pointer inner
           | _ -> false
         in
         thin_raw_pointer (ty_of_operand o1) ->
      (* Rust orders thin raw pointers by address, including pointers to different objects.
         Compare unsigned address integers rather than C's restricted pointer ordering. *)
      let address operand =
        K.with_type (K.TInt SizeT) (K.ECast (expression_of_operand env operand, K.TInt SizeT))
      in
      mk_op_app (op_of_binop op) (address o1) [ address o2 ]
  | BinaryOp (((Eq | Ne) as op), o1, o2)
    when let rec raw_pointer = function
           | C.TRawPtr _ -> true
           | C.TPattern (inner, _) -> raw_pointer inner
           | _ -> false
         in
         raw_pointer (ty_of_operand o1) ->
      (* Raw-pointer equality compares addresses and, for wide pointers, metadata. KaRaMeL's
         polymorphic comparison already lowers buffer equality to C pointer equality and
         recursively compares the fields of wide-pointer representations. *)
      let left = expression_of_operand env o1 and right = expression_of_operand env o2 in
      let comparison =
        if op = Eq then
          Krml.Constant.PEq
        else
          Krml.Constant.PNeq
      in
      let compare comparison left right =
        let typ = Krml.Helpers.fold_arrow [ left.K.typ; left.typ ] K.TBool in
        K.with_type K.TBool
          (K.EApp (K.with_type typ (K.EPolyComp (comparison, left.typ)), [ left; right ]))
      in
      begin match left.typ with
      | K.TBuf _ -> compare comparison left right
      | K.TApp (lid, [ base; metadata ]) when is_dst_ref lid ->
          let left_binder, left_value = Krml.Helpers.mk_binding "raw_left" left.typ in
          let right_binder, right_value = Krml.Helpers.mk_binding "raw_right" right.typ in
          let field name typ value = K.with_type typ (K.EField (value, name)) in
          let pointer_type = K.TBuf (base, lid = Builtin.dst_ref_shared) in
          let pointers =
            compare Krml.Constant.PEq
              (field "ptr" pointer_type left_value)
              (field "ptr" pointer_type right_value)
          in
          let lengths =
            compare Krml.Constant.PEq
              (field "meta" metadata left_value)
              (field "meta" metadata right_value)
          in
          let equal = mk_op_app Krml.Constant.And pointers [ lengths ] in
          let result =
            if op = Eq then
              equal
            else
              mk_op_app Krml.Constant.Not equal []
          in
          Krml.Helpers.nest [ left_binder, left; right_binder, right ] K.TBool result
      | _ -> fail "Unsupported raw-pointer comparison representation"
      end
  | BinaryOp (op, o1, o2) ->
      mk_op_app (op_of_binop op) (expression_of_operand env o1) [ expression_of_operand env o2 ]
  | Repeat (operand, ty, len, _) ->
      let operand = expression_of_operand env operand in
      let elem_t = typ_of_ty env ty in
      let array_t = maybe_cg_array env ty len in
      let len = expression_of_const_generic env len in
      let repeat =
        K.with_type
          (Krml.Helpers.fold_arrow Builtin.array_repeat.cg_args Builtin.array_repeat.typ)
          (K.EQualified Builtin.array_repeat.name)
      in
      let offset = List.length env.binders - List.length env.cg_binders in
      let repeat_t =
        Krml.DeBruijn.(subst_t elem_t 0 (subst_ct offset len 0 Builtin.array_repeat.typ))
      in
      let repeat = K.with_type repeat_t (K.ETApp (repeat, [ len ], [], [ elem_t ])) in
      let array = K.with_type array_t (K.EApp (repeat, [ operand ])) in
      K.with_type (typ_of_ty env expected_ty) (mk_expr_arr_struct array)
  | Discriminant sub_p ->
      let e = expression_of_place env sub_p in
      let expected_t = typ_of_ty env expected_ty in
      K.(
        with_type expected_t
          (EApp (Builtin.(expr_of_builtin_t discriminant) [ e.typ; expected_t ], [ e ])))
  | Aggregate (AggregatedAdt ({ builtin = Some TTuple; _ }, _, None), ops) ->
      begin match ops with
      | [] -> K.with_type TUnit K.EUnit
      | [ op ] -> expression_of_operand env op
      | _ ->
          let ops = List.map (expression_of_operand env) ops in
          let ts = List.map (fun x -> x.K.typ) ops in
          K.with_type (TTuple ts) (K.ETuple ops)
      end
  | Aggregate
      ( AggregatedAdt
          ( { id = typ_id; generics = { types = typ_args; const_generics; _ }; builtin = None },
            None,
            Some field_id ),
        [ arg ] ) ->
      (* A union aggregate initializes exactly the selected field, not every field.
         Keep the field name so KaRaMeL emits a designated union initializer. *)
      let { C.item_meta; kind; _ } = env.get_nth_type typ_id in
      begin match kind with
      | Union _ ->
          let typ_lid = lid_of_name env item_meta.name in
          let typ_args = List.map (typ_of_ty env) typ_args in
          let cg_args = List.map (cg_of_const_generic env) const_generics in
          let t = K.fold_tapp (typ_lid, typ_args, cg_args) in
          let field = lookup_field env typ_id field_id in
          K.with_type t (K.EFlat [ Some field, expression_of_operand env arg ])
      | _ -> failwith "selected-field aggregate is not a union"
      end
  | Aggregate
      ( AggregatedAdt
          ( { id = typ_id; generics = { types = typ_args; const_generics; _ }; builtin = None },
            variant_id,
            None ),
        args ) ->
      let { C.item_meta; kind; _ } = env.get_nth_type typ_id in
      let name = item_meta.name in
      let typ_lid = lid_of_name env name in
      let typ_args = List.map (typ_of_ty env) typ_args in
      let cg_args = List.map (cg_of_const_generic env) const_generics in
      let t = K.fold_tapp (typ_lid, typ_args, cg_args) in
      let args = List.map (expression_of_operand env) args in
      begin match variant_id with
      | Some variant_id ->
          let variant_id = (find_nth_variant env typ_id variant_id).variant_name in
          if is_enum env typ_id then
            K.with_type t (K.EEnum (mk_enum_case typ_lid variant_id))
          else
            K.with_type t (K.ECons (variant_id, args))
      | None ->
          let fields =
            match kind with
            | Struct fields -> fields
            | Enum _ -> failwith "TODO: Enum"
            | Union _ -> failwith "TODO: Union"
            | Opaque -> failwith "TODO: Opaque"
            | Alias _ -> failwith "TODO: Alias"
            | TDeclError _ -> failwith "TODO: TDeclError"
          in
          K.with_type t
            (K.EFlat
               (List.mapi
                  (fun i (f, a) -> Some (struct_field_name i f), a)
                  (List.combine fields args)))
      end
  | Aggregate (AggregatedRawPtr (ty, rk), [ data; metadata ]) ->
      let const = const_of_ref_kind rk in
      let typ = typ_of_ty env (TRawPtr (ty, rk)) in
      let data = expression_of_operand env data in
      let metadata = expression_of_operand env metadata in
      begin match destruct_dst_ref_typ typ with
      | Some (base, _) ->
          let ptr_typ = K.TBuf (base, const) in
          let ptr = K.with_type ptr_typ (K.ECast (data, ptr_typ)) in
          K.with_type typ (K.EFlat [ Some "ptr", ptr; Some "meta", metadata ])
      | None -> K.with_type typ (K.ECast (data, typ))
      end
  | Aggregate (AggregatedArray (t, cg, _), ops) ->
      let ty = typ_of_ty env t in
      let typ_arr = typ_of_struct_arr env t cg in
      begin match ops with
      | [] ->
          let empty_array =
            K.with_type
              Krml.DeBruijn.(subst_t ty 0 Builtin.empty_array.typ)
              (K.ETApp (Builtin.(expr_of_builtin empty_array), [], [], [ ty ]))
          in
          K.with_type typ_arr (K.EApp (empty_array, [ Krml.Helpers.eunit ]))
          (* a dummy arg is needed to pass the checker *)
      | _ ->
          let array_expr =
            K.with_type
              (TArray (typ_of_ty env t, constant_of_integer_value (assert_cg_integer cg)))
              (K.EBufCreateL (Stack, List.map (expression_of_operand env) ops))
          in
          K.with_type typ_arr (mk_expr_arr_struct array_expr)
      end
  | rvalue ->
      failwith ("unsupported rvalue: `" ^ Charon.Print.rvalue_to_string env.format_env rvalue ^ "`")

let expression_of_assertion (env : env) ({ cond; expected; _ } : C.assertion) : K.expr =
  let cond =
    if not expected then
      expression_of_operand env cond
    else
      Krml.Helpers.mk_not (expression_of_operand env cond)
  in
  K.(
    with_type TAny
      (EIfThenElse (cond, with_type TAny (EAbort (None, Some "assert failure")), Krml.Helpers.eunit)))

let lesser t1 t2 =
  if t1 = K.TAny then
    t2
  else if t2 = K.TAny then
    t2
  else if t1 <> t2 then
    fail "lesser t1=%a t2=%a" ptyp t1 ptyp t2
  else
    t1

(* A `fn` pointer, which does not have trait bounds, and cannot be partially applied. This is a
   much simplified version of expression_of_fn_ptr. *)
let expression_of_fn_op_dynamic (env : env) ({ func; args; dest; _ } : C.call) =
  let fHd =
    match func with
    | C.FnOpDynamic (op, _) -> expression_of_operand env op
    | _otw ->
        failwith @@ "Internal error: the given call is not to `FnOpDynamic`."
        ^ "The function `expression_of_fn_op_dynamic` handles only calls to `FnOpDynamic`."
  in
  let lhs = expression_of_place env dest in
  let args = List.map (expression_of_operand env) args in
  let args =
    if args = [] then
      [ Krml.Helpers.eunit ]
    else
      args
  in
  (* Asserting that this is not a partial application *)
  let ret_t, args_t = Krml.Helpers.flatten_arrow fHd.typ in
  assert (List.length args_t = List.length args);
  let rhs = K.with_type ret_t @@ K.EApp (fHd, args) in
  Krml.Helpers.with_unit @@ K.EAssign (lhs, rhs)

let switch_branch branches branch_id = C.BranchId.nth branches branch_id

let switch_branches (data : C.switch_data) blocks =
  List.combine (C.switch_group_by_branch data) blocks

let integer_of_switch_case (case : C.constant_expr) =
  match case.kind with
  | CInteger value -> value
  | _ -> failwith "Expected an integer switch case"

let constant_of_switch_case (case : C.constant_expr) =
  match case.kind with
  | CInteger value -> constant_of_integer_value value
  | CChar c -> UInt32, string_of_int (Uchar.to_int c)
  | _ -> failwith "Expected an integer or character switch case"

(** Preserve the bottom-type control flow of a Rust never-returning call. Execute the translated
    call once, including its side effects, and terminate if a C external violates that contract.
    Existing abort expressions and ordinary returning statements are unchanged. *)
let preserve_diverging_call (statement : C.statement_kind) (translated : K.expr) =
  match statement with
  | C.Call ({ dest = { ty = C.TNever; _ }; _ }, _) when translated.typ <> K.TAny ->
      with_any
        (K.ESequence
           [ translated; with_any (K.EAbort (None, Some "never-returning call returned")) ])
  | _ -> translated

(** Decide conservatively whether a break can exit this loop. Breaks inside nested loops only count
    when their target depth reaches this loop, not their own innermost loop. *)
let loop_may_break (body : C.block) =
  let found = ref false in
  let visitor =
    object (self)
      inherit [_] C.iter_statement

      method! visit_Break depth target =
        if depth = target then
          found := true

      method! visit_Loop depth body = self#visit_block (depth + 1) body
    end
  in
  visitor#visit_block 0 body;
  !found

let variant_of_switch_case (case : C.constant_expr) =
  match case.kind with
  | CDiscriminant (_, variant_id) -> variant_id
  | _ -> failwith "Expected an enum variant switch case"

(** Handles only switches for 128-bit integers. Turn the switch expression into if-then-else
    expressions. This is to work around the Krml integer type limitations. *)
let rec expression_of_switch_128bits env ret_var scrutinee branches fallback : K.expr =
  let scrutinee = expression_of_operand env scrutinee in
  let else_branch =
    match fallback with
    | Some block -> expression_of_block env ret_var block
    | None -> failwith "A 128-bit integer switch must have a fallback branch"
  in
  let folder (cases, block) else_branch =
    let guard =
      let make_eq case =
        mk_op_app Eq scrutinee [ expression_of_integer_value (integer_of_switch_case case) ]
      in
      List.map make_eq cases |> function
      | [] -> Krml.Helpers.etrue
      | guard :: guards -> List.fold_left Krml.Helpers.mk_or guard guards
    in
    (* the "then" body of the if-then-else expression *)
    let body = expression_of_block env ret_var block in
    (* combines the types: compare each branch and then generate the correct type *)
    let typ = lesser body.K.typ else_branch.K.typ in
    K.(with_type typ (EIfThenElse (guard, body, else_branch)))
  in
  List.fold_right folder branches else_branch

and expression_of_statement_kind (env : env) (ret_var : C.local_id) (s : C.statement_kind) : K.expr
    =
  match s with
  | Assign (p, rv) ->
      let expected_ty = p.ty in
      let p = expression_of_place env p in
      let rv = expression_of_rvalue env rv expected_ty in
      K.(with_type TUnit (EAssign (p, rv)))
  | SetDiscriminant (_, _) -> failwith "C.SetDiscriminant"
  | StorageLive _ -> Krml.Helpers.eunit
  | StorageDead _ -> Krml.Helpers.eunit
  | Borrowck _ -> Krml.Helpers.eunit
  | PlaceMention p ->
      let p = expression_of_place env p in
      K.(with_type TUnit (EIgnore p))
  | Drop (p, _, _, _) ->
      let _ = expression_of_place env p in
      begin match p.ty with
      (* doesn't do the right thing yet, need to understand why there are
           several drops per variable *)
      (* | C.Adt (Builtin Vec, _) when false -> *)
      (*     (1* p is a vec t *1) *)
      (*     let t = match p.typ with TApp ((["Eurydice"], "vec"), [ t ]) -> t | _ -> assert false in *)
      (*     Krml.Helpers.(with_unit K.(EApp ( *)
      (*       with_type (Krml.DeBruijn.subst_tn [ t ] Builtin.vec_drop.typ) (ETApp ( *)
      (*         with_type Builtin.vec_drop.typ (EQualified Builtin.vec_drop.name), *)
      (*         [ t ])), *)
      (*       [ p ]))) *)
      | _ -> Krml.Helpers.eunit
      end
  | Assert (a, _on_failure, _) -> expression_of_assertion env a
  | Call ({ func = FnOpRegular fn_ptr; _ }, _)
    when match fn_ptr.kind with
         | Fun id -> is_assert_failed env (env.get_nth_function id).item_meta.name
         | _ -> false ->
      (* Monomorphized names can escape Charon's panic reconstruction. Arguments have already
         been evaluated by preceding LLBC statements; retain the same abort as a Panic node. *)
      with_any (K.EAbort (None, Some "assertion failed"))
  | Call ({ func = FnOpRegular fn_ptr; args; dest; _ }, _)
    when match_fn_ptr env RustNames.from_u16 fn_ptr
         || match_fn_ptr env RustNames.from_u32 fn_ptr
         || match_fn_ptr env RustNames.from_u64 fn_ptr
         || match_fn_ptr env RustNames.from_i16 fn_ptr
         || match_fn_ptr env RustNames.from_i32 fn_ptr
         || match_fn_ptr env RustNames.from_i64 fn_ptr
         || match_fn_ptr env RustNames.into_u16 fn_ptr
         || match_fn_ptr env RustNames.into_u32 fn_ptr
         || match_fn_ptr env RustNames.into_u64 fn_ptr
         || match_fn_ptr env RustNames.into_i16 fn_ptr
         || match_fn_ptr env RustNames.into_i32 fn_ptr
         || match_fn_ptr env RustNames.into_i64 fn_ptr
         || false ->
      (* TODO: this can now be properly represented in the AST, this should go
         away! there is *one* case in Kyber that is not caught by
         Cleanup2.remove_trivial_into, and we need to figure out why. *)
      let matches p = match_fn_ptr env p fn_ptr in
      let w : Krml.Constant.width =
        if matches RustNames.from_u16 || matches RustNames.into_u16 then
          UInt16
        else if matches RustNames.from_u32 || matches RustNames.into_u32 then
          UInt32
        else if matches RustNames.from_u64 || matches RustNames.into_u64 then
          UInt64
        else if matches RustNames.from_i16 || matches RustNames.into_i16 then
          Int16
        else if matches RustNames.from_i32 || matches RustNames.into_i32 then
          Int32
        else if matches RustNames.from_i64 || matches RustNames.into_i64 then
          Int64
        else
          fail "Unknown from-cast: %s" (string_of_fn_ptr env fn_ptr)
      in
      let dest = expression_of_place env dest in
      let e = expression_of_operand env (Krml.KList.one args) in
      Krml.Helpers.with_unit K.(EAssign (dest, with_type (TInt w) (ECast (e, TInt w))))
  | Call ({ func = FnOpRegular fn_ptr; args; dest; _ }, _) ->
      let intrinsic =
        match intrinsic_name env fn_ptr, args with
        | Some "ctpop", [ operand ] -> population_count env operand dest.ty
        | Some ("cttz" | "cttz_nonzero"), [ operand ] ->
            zero_bit_count env Builtin.trailing_zeros64 operand dest.ty
        | Some ("ctlz" | "ctlz_nonzero"), [ operand ] ->
            zero_bit_count env Builtin.leading_zeros64 operand dest.ty
        | Some "select_unpredictable", [ condition; left; right ] ->
            let condition = expression_of_operand env condition in
            let left = expression_of_operand env left and right = expression_of_operand env right in
            let output = typ_of_ty env dest.ty in
            if condition.typ <> K.TBool || left.typ <> output || right.typ <> output then
              failwith "select_unpredictable requires a bool and two matching value types";
            (* Rust evaluates all operands before selection. Keep that order, even when the
               condition becomes known; choosing one value must not erase the other evaluation. *)
            let c, condition_ref = Krml.Helpers.mk_binding "condition" K.TBool in
            let a, left_ref = Krml.Helpers.mk_binding "left" output in
            let b, right_ref = Krml.Helpers.mk_binding "right" output in
            Some
              (Krml.Helpers.nest
                 [ c, condition; a, left; b, right ]
                 output
                 (K.with_type output (K.EIfThenElse (condition_ref, left_ref, right_ref))))
        | Some "exact_div", [ left; right ] ->
            let left = expression_of_operand env left and right = expression_of_operand env right in
            begin match left.typ, right.typ with
            | ( K.TInt
                  ( UInt8
                  | UInt16
                  | UInt32
                  | UInt64
                  | Int8
                  | Int16
                  | Int32
                  | Int64
                  | SizeT
                  | PtrdiffT ),
                typ )
              when typ = left.typ ->
                (* The intrinsic requires an exact quotient, a nonzero divisor and no signed
                   division overflow. Ordinary C integer division agrees throughout that domain. *)
                Some (mk_op_app Krml.Constant.Div left [ right ])
            | _ -> None
            end
        | Some "zeroed", [] -> zero_initialized_value env dest.ty
        | Some "compare_bytes", [ left; right; count ] ->
            Some
              (K.with_type (K.TInt Int32)
                 (K.EApp
                    ( Builtin.expr_of_builtin Builtin.compare_bytes,
                      List.map (expression_of_operand env) [ left; right; count ] )))
        | Some "assert_inhabited", [] -> assert_inhabited env fn_ptr
        | Some "copy_nonoverlapping", operands -> intrinsic_copy_nonoverlapping env fn_ptr operands
        | Some ("ptr_offset_from" | "ptr_offset_from_unsigned"), [ left; right ] ->
            intrinsic_pointer_distance env fn_ptr left right dest.ty
        | Some "arith_offset", [ base; count ] ->
            intrinsic_wrapping_pointer_offset env fn_ptr base count dest.ty
        | Some "miri_promise_symbolic_alignment", [ base; alignment ]
          when typ_of_ty env dest.ty = K.TUnit ->
            let base = expression_of_operand env base in
            let alignment = expression_of_operand env alignment in
            begin match base.typ, alignment.typ with
            | K.TBuf _, K.TInt SizeT ->
                let pointer = K.TBuf (Builtin.c_void_t, true) in
                let base = K.with_type pointer (K.ECast (base, pointer)) in
                Some
                  (K.with_type K.TUnit
                     (K.EApp (Builtin.expr_of_builtin Builtin.promise_alignment, [ base; alignment ])))
            | _ -> None
            end
        | Some (("size_of" | "align_of") as query), [] ->
            begin match intrinsic_type_arguments env fn_ptr with
            | [ ty ] -> Some (intrinsic_layout_query env (query = "align_of") ty)
            | _ -> None
            end
        | Some "ub_checks", [] -> Some (check_query env.crate.runtime_checks.ub_checks)
        | Some "overflow_checks", [] -> Some (check_query env.crate.runtime_checks.overflow_checks)
        | Some "contract_checks", [] -> Some (check_query env.crate.runtime_checks.contract_checks)
        | Some ("transmute" | "transmute_unchecked"), [ operand ] ->
            expression_of_transmute env operand dest.ty
        | Some "bswap", [ operand ] -> integer_byte_swap (expression_of_operand env operand)
        | Some "saturating_add", [ left; right ] ->
            unsigned_saturating_add (expression_of_operand env left)
              (expression_of_operand env right)
        | Some "saturating_sub", [ left; right ] ->
            unsigned_saturating_sub (expression_of_operand env left)
              (expression_of_operand env right)
        | Some ("likely" | "unlikely"), [ operand ] when dest.ty = C.TScalar C.TBool ->
            Some (expression_of_operand env operand)
        | ( Some (("add_with_overflow" | "sub_with_overflow" | "mul_with_overflow") as name),
            [ left; right ] ) ->
            let op =
              match name with
              | "add_with_overflow" -> Krml.Constant.Add
              | "sub_with_overflow" -> Krml.Constant.Sub
              | _ -> Krml.Constant.Mult
            in
            checked_integer_arithmetic op (expression_of_operand env left)
              (expression_of_operand env right) (typ_of_ty env dest.ty)
        | _ -> None
      in
      begin match intrinsic with
      | Some rhs -> Krml.Helpers.with_unit K.(EAssign (expression_of_place env dest, rhs))
      | None ->
          (* For now, we take trait type arguments to be part of the code-gen *)
          let hd, _is_known_builtin, output_t = expression_of_fn_ptr env fn_ptr in
          let dest = expression_of_place env dest in
          let args = List.map (expression_of_operand env) args in
          (* This needs to match what is done in the FunGroup case (i.e. when we extract
         a definition). There are two behaviors depending on whether the function is
         builtin or not. *)
          (* Krml.KPrint.bprintf "Call to %s is builtin %b\n" (string_of_fn_ptr env fn_ptr) is_builtin; *)
          let args =
            if args = [] then
              [ Krml.Helpers.eunit ]
            else
              args
          in
          let rhs =
            if args = [] then
              hd
            else
              K.with_type output_t (K.EApp (hd, args))
          in
          Krml.Helpers.with_unit K.(EAssign (dest, rhs))
      end
  | Call (({ func = FnOpDynamic _; _ } as call), _) -> expression_of_fn_op_dynamic env call
  | Panic _ | UndefinedBehavior | UnwindTerminate -> with_any (K.EAbort (None, Some "panic!"))
  | Return ->
      let e = expression_of_var_id env ret_var in
      K.(with_type TAny (EReturn e))
  | Break n -> LoopControl.jump false n
  | Continue n -> LoopControl.jump true n
  | Nop -> Krml.Helpers.eunit
  | Switch (({ scrutinee = SwitchValue op; _ } as data), blocks) ->
      begin match C.switch_as_if data with
      | Some (then_branch, else_branch) ->
          let e1 = expression_of_block env ret_var (switch_branch blocks then_branch) in
          let e2 = expression_of_block env ret_var (switch_branch blocks else_branch) in
          let t = lesser e1.typ e2.typ in
          K.(with_type t (EIfThenElse (expression_of_operand env op, e1, e2)))
      | None ->
          let is_128bits =
            match op with
            | Copy { ty = TScalar (TInteger (Signed I128 | Unsigned U128)); _ }
            | Move { ty = TScalar (TInteger (Signed I128 | Unsigned U128)); _ }
            | Constant { ty = TScalar (TInteger (Signed I128 | Unsigned U128)); _ } -> true
            | _ -> false
          in
          let grouped_branches =
            switch_branches data blocks |> List.filter (fun (cases, _) -> cases <> [])
          in
          let fallback = Option.map (switch_branch blocks) data.fallback in
          if is_128bits then
            expression_of_switch_128bits env ret_var op grouped_branches fallback
          else
            let scrutinee = expression_of_operand env op in
            let cases =
              List.concat_map
                (fun (cases, block) ->
                  List.map
                    (fun case ->
                      ( K.SConstant (constant_of_switch_case case),
                        expression_of_block env ret_var block ))
                    cases)
                grouped_branches
            in
            let cases =
              match fallback with
              | Some block -> cases @ [ K.SWild, expression_of_block env ret_var block ]
              | None -> cases
            in
            let t = Krml.KList.reduce lesser (List.map (fun (_, e) -> e.K.typ) cases) in
            K.(with_type t (ESwitch (scrutinee, cases)))
      end
  | Switch (({ scrutinee = SwitchDiscriminant p; fallback; _ } as data), blocks) ->
      let scrutinee = expression_of_place env p in
      let typ_id, typ_lid, variant_name_of_variant_id =
        match p.ty with
        | TAdt { id = typ_id; _ } ->
            let ty = env.get_nth_type typ_id in
            let variants =
              match ty.kind with
              | Enum variants -> variants
              | _ -> assert false
            in
            ( typ_id,
              lid_of_name env ty.item_meta.name,
              fun v ->
                let v = C.VariantId.nth variants v in
                v.variant_name, List.length v.fields )
        | _ -> failwith "TODO: match on not adt, not option"
      in

      let branches =
        List.concat_map
          (fun (cases, block) ->
            List.map
              (fun case ->
                let variant_name, n_fields =
                  variant_of_switch_case case |> variant_name_of_variant_id
                in
                let dummies = List.init n_fields (fun _ -> K.(with_type TAny PWild)) in
                let pat =
                  if is_enum env typ_id then
                    K.PEnum (mk_enum_case typ_lid variant_name)
                  else
                    K.PCons (variant_name, dummies)
                in
                let pat = K.with_type scrutinee.typ pat in
                [], pat, expression_of_block env ret_var block)
              cases)
          (switch_branches data blocks)
      in
      let branches =
        branches
        @
        match fallback with
        | Some branch_id ->
            [
              ( [],
                K.with_type scrutinee.typ K.PWild,
                expression_of_block env ret_var (switch_branch blocks branch_id) );
            ]
        | None -> []
      in
      let t = Krml.KList.reduce lesser (List.map (fun (_, _, e) -> e.K.typ) branches) in
      K.(with_type t (EMatch (Unchecked, scrutinee, branches)))
  | Loop s -> K.(with_type TUnit (EWhile (Krml.Helpers.etrue, expression_of_block env ret_var s)))
  | _ ->
      failwith
        ("Unsupported statement: "
        ^ Charon.Print.Llbc.statement_kind_to_string env.format_env "" "" s)

and expression_of_statement (env : env) (ret_var : C.local_id) (s : C.statement) : K.expr =
  {
    (preserve_diverging_call s.kind (expression_of_statement_kind env ret_var s.kind)) with
    meta =
      (if !Options.comments then
         List.map (fun x -> K.CommentBefore x) s.comments_before
       else
         []);
  }

and expression_of_block (env : env) (ret_var : C.local_id) (b : C.block) : K.expr =
  let statements = List.map (expression_of_statement env ret_var) b.statements in
  let statements =
    match List.rev b.statements, List.rev statements with
    | { kind = C.Loop body; _ } :: _, loop :: rest when not (loop_may_break body) ->
        (* A terminal loop can only repeat or leave the function. Materialize its bottom-type
           continuation only when there is no existing continuation, to preserve normal cleanup. *)
        List.rev rest
        @ [
            with_any
              (K.ESequence
                 [ loop; with_any (K.EAbort (None, Some "non-exiting loop fell through")) ]);
          ]
    | _ -> statements
  in
  match List.rev statements with
  | [] -> Krml.Helpers.eunit
  | last :: _ -> K.(with_type last.typ (ESequence statements))

(** Top-level declarations: orchestration *)

let of_declaration_group (dg : 'id C.g_declaration_group) (f : 'id -> 'a) : 'a list =
  (* We do not care about recursion as in C, everything is mutually recursive
     thanks to header inclusion. *)
  match dg with
  | NonRecGroup id -> [ f id ]
  | RecGroup ids -> List.map f ids

let seen = ref 0
let total = ref 0

(** List all the ids in this declaration group. *)
let declaration_group_to_list (g : C.declaration_group) : C.item_id list =
  match g with
  | FunGroup g -> List.map (fun id -> C.IdFun id) (C.g_declaration_group_to_list g)
  | TypeGroup g -> List.map (fun id -> C.IdType id) (C.g_declaration_group_to_list g)
  | GlobalGroup g -> List.map (fun id -> C.IdGlobal id) (C.g_declaration_group_to_list g)
  | TraitDeclGroup g -> List.map (fun id -> C.IdTraitDecl id) (C.g_declaration_group_to_list g)
  | TraitImplGroup g -> List.map (fun id -> C.IdTraitImpl id) (C.g_declaration_group_to_list g)
  | MixedGroup g -> C.g_declaration_group_to_list g

let flags_of_meta (meta : C.item_meta) : K.flags =
  [
    Krml.Common.Comment
      (String.concat "\n"
         (List.filter_map
            (function
              | Charon.Meta.AttrDocComment s -> Some s
              | _ -> None)
            meta.attr_info.attributes));
  ]

let is_global_initializer : C.fun_source -> bool = function
  | GlobalInitializerFun _ -> true
  | _ -> false

(** Recover opaque, monomorphic shared-reference PartialEq methods from the concrete trait metadata
    and an already extracted underlying method. Only the standard library reference impl and default
    [ne] are synthesized; custom implementations are never replaced by structural or pointer
    comparison. If the underlying method is absent or ambiguous, leave the original external
    declaration intact. *)
let partial_eq_forwarder env (decl : C.fun_decl) =
  let monomorphic (decl : C.fun_decl) =
    decl.generics.types = [] && decl.generics.const_generics = []
    && decl.generics.trait_clauses = []
  in
  match decl.body, decl.src with
  | ( C.OpaqueBody,
      (C.TraitImplFun (_, trait_ref, item_id, _) | C.TraitDefaultFun (trait_ref, item_id)) )
    when monomorphic decl ->
      let trait_decl = env.get_nth_trait_decl trait_ref.id in
      let trait_name = pure_lid_of_name env (pure_c_name trait_decl.item_meta.name) in
      let name = pure_lid_of_name env (pure_c_name decl.item_meta.name) in
      let method_name = Charon.GAstUtils.get_method_name env.crate trait_ref.id item_id in
      let forwarding =
        match trait_name, name, trait_ref.generics.types with
        | ( ([ "core"; "cmp" ], "PartialEq"),
            ([ "core"; "cmp"; "impls"; _ ], ("eq" | "ne")),
            [ C.TRef (_, a, C.RShared); C.TRef (_, b, C.RShared) ] ) ->
            Some ([ a; b ], method_name, true, false)
        | ([ "core"; "cmp" ], "PartialEq"), ([ "core"; "cmp"; "PartialEq" ], "ne"), [ a; b ] ->
            Some ([ a; b ], "eq", false, true)
        | _ -> None
      in
      Option.bind forwarding (fun (types, target_method, deref, negate) ->
          let erase = List.map Charon.Substitute.erase_regions in
          let candidates =
            C.FunDeclId.Map.to_list env.crate.fun_decls
            |> List.filter (fun (_, (candidate : C.fun_decl)) ->
                monomorphic candidate
                &&
                match candidate.src with
                | C.TraitImplFun (_, target, item_id, _) | C.TraitDefaultFun (target, item_id) ->
                    target.id = trait_ref.id
                    && erase target.generics.types = erase types
                    && Charon.GAstUtils.get_method_name env.crate target.id item_id = target_method
                | _ -> false)
          in
          match candidates with
          | [ (id, target) ] ->
              let { K.n_cgs; n }, typ = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
              let output, inputs = Krml.Helpers.flatten_arrow typ in
              let arguments =
                List.mapi (fun i t -> K.with_type t (K.EBound (List.length inputs - i - 1))) inputs
              in
              let arguments =
                if deref then
                  List.map
                    (fun e ->
                      Krml.Helpers.mk_deref ~const:(not !Options.no_const)
                        (Krml.Helpers.assert_tbuf e.K.typ)
                        e.node)
                    arguments
                else
                  arguments
              in
              let fn_ptr : C.fn_ptr =
                {
                  kind = Fun id;
                  generics =
                    {
                      C.empty_generic_args with
                      regions = List.map (fun _ -> C.RErased) target.generics.regions;
                    };
                }
              in
              let callee, _, _ = expression_of_fn_ptr env fn_ptr in
              let ret, expected = Krml.Helpers.flatten_arrow callee.typ in
              if
                n_cgs <> 0 || n <> 0 || output <> K.TBool || ret <> output
                || List.map (fun e -> e.K.typ) arguments <> expected
              then
                None
              else
                let body = K.with_type output (K.EApp (callee, arguments)) in
                let body =
                  if negate then
                    K.with_type output (K.EApp (Krml.Helpers.mk_op Not K.TBool, [ body ]))
                  else
                    body
                in
                L.log "AstOfLlbc" "Recovered PartialEq forwarding: %s -> %s"
                  (string_of_name env decl.item_meta.name)
                  (string_of_name env target.item_meta.name);
                Some
                  (K.DFunction
                     ( None,
                       flags_of_meta decl.item_meta,
                       0,
                       0,
                       output,
                       lid_of_name env decl.item_meta.name,
                       List.mapi
                         (fun i t -> Krml.Helpers.fresh_binder ("arg" ^ string_of_int i) t)
                         inputs,
                       body ))
          | _ ->
              L.log "AstOfLlbc" "Cannot recover PartialEq forwarding: %s (%d target methods)"
                (string_of_name env decl.item_meta.name)
                (List.length candidates);
              None)
  | _ -> None

(** Identify standard slice constructors by rustc's diagnostic item, not by a mono symbol or
    concrete element type. References require the caller's unsafe validity contract; raw slices
    additionally permit null and other non-dereferenceable data pointers. *)
let is_slice_constructor (decl : C.fun_decl) =
  match decl.item_meta.diagnostic_item with
  | Some
      ( "slice_from_raw_parts"
      | "slice_from_raw_parts_mut"
      | "ptr_slice_from_raw_parts"
      | "ptr_slice_from_raw_parts_mut" ) -> true
  | _ -> false

(** Reconstruct the data/length representation for every element type, including first-class
    function uses. Do not pull implementation-only Pointee associated types into a plain slice.
    Optional diagnostic panics for callers violating unsafe preconditions are not emulated. *)
let slice_constructor_definition env (decl : C.fun_decl) =
  let env = { env with generic_params = decl.generics } in
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match output, inputs with
  | K.TApp (lid, [ element; K.TInt SizeT ]), [ data_type; K.TInt SizeT ]
    when is_dst_ref lid && scheme.n_cgs = 0 ->
      let const = lid = Builtin.dst_ref_shared in
      let pointer_type = K.TBuf (element, const) in
      let data = K.with_type data_type (K.EBound 1) in
      let data =
        if data_type = pointer_type then
          data
        else
          K.with_type pointer_type (K.ECast (data, pointer_type))
      in
      let length = K.with_type (K.TInt SizeT) (K.EBound 0) in
      let body = K.with_type output (K.EFlat [ Some "ptr", data; Some "meta", length ]) in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          0,
          scheme.n,
          output,
          lid_of_name env decl.item_meta.name,
          [
            Krml.Helpers.fresh_binder "data" data_type;
            Krml.Helpers.fresh_binder "length" (K.TInt SizeT);
          ],
          body )
  | _ ->
      fail "Unsupported standard slice constructor signature: %s"
        (string_of_name env decl.item_meta.name)

(** Recognize only Global-vector operations whose representation is already owned by Eurydice. Do
    not substitute methods on custom allocators or unrelated identically named methods. *)
let vector_operation env (decl : C.fun_decl) =
  let name =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated _ :: rest -> List.rev rest
    | _ -> decl.item_meta.name
  in
  let matches pattern =
    Charon.NameMatcher.match_name env.name_ctx RustNames.config
      (Charon.NameMatcher.parse_pattern pattern)
      name
  in
  let inherent =
    List.find_map
      (fun operation ->
        if
          (matches ("alloc::vec::{alloc::vec::Vec<@T, alloc::alloc::Global>}::" ^ operation)
          || matches ("alloc::vec::{alloc::vec::Vec<@T>}::" ^ operation))
          && ((not (List.mem operation [ "new"; "with_capacity"; "with_capacity_in" ]))
             || decl.generics.types = [])
        then
          Some operation
        else
          None)
      [
        "new";
        "with_capacity";
        "with_capacity_in";
        "push";
        "reserve";
        "reserve_exact";
        "append_elements";
        "into_boxed_slice";
        "extend_from_slice";
        "resize";
        "len";
        "capacity";
        "is_empty";
        "as_ptr";
        "as_mut_ptr";
        "as_slice";
        "as_mut_slice";
        "set_len";
        "pop";
        "clear";
        "truncate";
      ]
  in
  if matches "alloc::vec::from_elem" then
    Some "from_elem"
  else if matches "alloc::slice::{[@T]}::into_vec" then
    Some "from_boxed_slice"
  else
    match
      inherent
    with
    | Some _ -> inherent
    | None ->
        if
          matches
            "alloc::vec::{core::ops::deref::Deref<alloc::vec::Vec<@T, \
             alloc::alloc::Global>>}::deref"
          || matches "alloc::vec::{core::ops::deref::Deref<alloc::vec::Vec<@T>>}::deref"
        then
          Some "as_slice"
        else if
          matches
            "alloc::vec::{core::ops::deref::DerefMut<alloc::vec::Vec<@T, \
             alloc::alloc::Global>>}::deref_mut"
          || matches "alloc::vec::{core::ops::deref::DerefMut<alloc::vec::Vec<@T>>}::deref_mut"
        then
          Some "as_mut_slice"
        else
          None

(** Identify Global-vector element and full destructors without matching an instantiated symbol.
    Other allocators and unrelated Drop implementations keep their original translation path. *)
let vector_destructor_operation env (decl : C.fun_decl) =
  let name =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated _ :: rest -> List.rev rest
    | _ -> decl.item_meta.name
  in
  let matches pattern =
    match decl.body with
    | C.StructuredBody _ ->
        Charon.NameMatcher.match_name env.name_ctx RustNames.config
          (Charon.NameMatcher.parse_pattern pattern)
          name
    | _ -> false
  in
  if
    matches "alloc::vec::{core::ops::drop::Drop<alloc::vec::Vec<@T, alloc::alloc::Global>>}::drop"
    || matches "alloc::vec::{core::ops::drop::Drop<alloc::vec::Vec<@T>>}::drop"
  then
    Some false
  else if
    matches
      "alloc::vec::Vec::{core::marker::Destruct<alloc::vec::Vec<@T, \
       alloc::alloc::Global>>}::drop_glue"
    || matches "alloc::vec::Vec::{core::marker::Destruct<alloc::vec::Vec<@T>>}::drop_glue"
  then
    Some true
  else
    None

(** Bridge a closed Global-vector destructor to the existing runtime layout. Element destruction
    uses the extracted Rust slice drop implementation; full glue additionally frees the backing
    allocation through EURYDICE_FREE. Missing targets, unknown ZST layout, generic dictionaries or
    incompatible signatures fail explicitly instead of discarding custom destructors. *)
let vector_destructor_definition env (decl : C.fun_decl) full =
  let env = { env with generic_params = decl.generics } in
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  if scheme.n <> 0 || scheme.n_cgs <> 0 || output <> K.TUnit then
    failwith "Vector destruction requires a closed unit-returning signature";
  let rust_vector, rust_element, input =
    match decl.signature.inputs, inputs with
    | [ C.TRef (_, (C.TAdt reference as vector), C.RMut) ], [ input ] ->
        let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        vector, List.hd arguments.types, input
    | _ -> failwith "Vector destruction requires a mutable vector receiver"
  in
  let element = typ_of_ty env rust_element in
  let rec has_storage = function
    | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ -> true
    | C.TFnDef _ -> false
    | C.TArray (element, { kind = C.CInteger count; _ }, _) ->
        (not (Z.equal (Charon.Scalars.get_val count) Z.zero)) && has_storage element
    | C.TPattern (ty, _) -> has_storage ty
    | C.TAdt ({ builtin = Some C.TTuple; _ } as reference) ->
        let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        List.exists has_storage arguments.types
    | C.TAdt { id; _ } ->
        let sizes =
          List.map
            (fun (_, (layout : C.layout)) ->
              match layout.size.chosen with
              | Some (C.SizeExprConstant { kind = C.CInteger count; _ }) ->
                  not (Z.equal (Charon.Scalars.get_val count) Z.zero)
              | _ -> failwith "Missing Rust vector element storage layout")
            (env.get_nth_type id).layout
        in
        begin match sizes with
        | size :: rest when List.for_all (( = ) size) rest -> size
        | _ -> failwith "Missing or target-dependent vector ZST classification"
        end
    | _ -> failwith "Unsupported Rust vector element storage layout"
  in
  let has_storage = has_storage rust_element in
  if input <> K.TBuf (Builtin.mk_vec element, false) then
    failwith "Vector destructor does not use Eurydice vector storage";
  let receiver = K.with_type input (K.EBound 0) in
  let app builtin result arguments =
    let function_ = Builtin.expr_of_builtin_t builtin [ element ] in
    K.with_type result (K.EApp (function_, arguments))
  in
  let find_target predicate =
    let candidates =
      C.FunDeclId.Map.to_list env.crate.fun_decls
      |> List.filter_map (fun (_, target) ->
          if predicate target then
            Some target
          else
            None)
    in
    match candidates with
    | [ target ] -> target
    | _ -> failwith "Missing or ambiguous extracted vector destruction target"
  in
  let call target arguments =
    let target_scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl target) in
    let result, parameters = Krml.Helpers.flatten_arrow signature in
    if
      target_scheme.n <> 0 || target_scheme.n_cgs <> 0 || result <> K.TUnit
      || parameters <> List.map (fun value -> value.K.typ) arguments
    then
      failwith "Incompatible extracted vector destruction signature";
    let function_ = K.with_type signature (K.EQualified (lid_of_name env target.item_meta.name)) in
    K.with_type K.TUnit (K.EApp (function_, arguments))
  in
  let body =
    if full then begin
      let target =
        find_target (fun target ->
            vector_destructor_operation env target = Some false
            &&
            match target.C.signature.inputs with
            | [ C.TRef (_, ty, C.RMut) ] -> erase_cast_regions ty = erase_cast_regions rust_vector
            | _ -> false)
      in
      let release =
        app Builtin.vec_free_storage K.TUnit [ receiver; K.with_type K.TBool (K.EBool has_storage) ]
      in
      K.with_type K.TUnit (K.ESequence [ call target [ receiver ]; release ])
    end
    else
      let target =
        find_target (fun target ->
            let matches =
              Charon.NameMatcher.match_name env.name_ctx RustNames.config
                (Charon.NameMatcher.parse_pattern "core::ptr::drop_in_place")
                (pure_c_name target.C.item_meta.name)
            in
            matches
            &&
            match target.signature.inputs with
            | [ C.TRawPtr (C.TSlice (ty, _), C.RMut) ] ->
                erase_cast_regions ty = erase_cast_regions rust_element
            | _ -> false)
      in
      let length = app Builtin.vec_length (K.TInt SizeT) [ receiver ] in
      if has_storage then
        let pointer = app Builtin.vec_data_mut (K.TBuf (element, false)) [ receiver ] in
        let slice = Builtin.dst_new ~const:false ~len:length ~ptr:pointer element in
        call target [ slice ]
      else
        (* Rust's aligned dangling ZST pointer does not back an array of C dummy
           objects. Reuse one valid local representation for each logical element,
           avoiding pointer arithmetic and loads through that dangling pointer. *)
        let initial =
          match empty_memory_constant env [] rust_element with
          | Some value -> value
          | None -> failwith "Unsupported inhabited zero-sized vector element"
        in
        let dummy_binder, dummy = Krml.Helpers.mk_binding ~mut:true "zst_value" element in
        let count_binder, count = Krml.Helpers.mk_binding ~mut:true "remaining" (K.TInt SizeT) in
        let constant value = K.with_type (K.TInt SizeT) (K.EConstant (SizeT, value)) in
        let pointer = K.with_type (K.TBuf (element, false)) (K.EAddrOf dummy) in
        let slice = Builtin.dst_new ~const:false ~len:(constant "1") ~ptr:pointer element in
        let condition =
          K.with_type K.TBool
            (K.EApp (Krml.Helpers.mk_op Neq (K.TInt SizeT), [ count; constant "0" ]))
        in
        let decrement =
          K.with_type K.TUnit
            (K.EAssign
               ( count,
                 K.with_type (K.TInt SizeT)
                   (K.EApp (Krml.Helpers.mk_op Sub (K.TInt SizeT), [ count; constant "1" ])) ))
        in
        Krml.Helpers.nest
          [
            dummy_binder, K.with_type element K.EAny;
            count_binder, K.with_type (K.TInt SizeT) K.EAny;
          ]
          K.TUnit
          (K.with_type K.TUnit
             (K.ESequence
                [
                  K.with_type K.TUnit (K.EAssign (dummy, initial));
                  K.with_type K.TUnit (K.EAssign (count, length));
                  K.with_type K.TUnit
                    (K.EWhile
                       ( condition,
                         K.with_type K.TUnit (K.ESequence [ call target [ slice ]; decrement ]) ));
                ]))
  in
  K.DFunction
    ( None,
      flags_of_meta decl.item_meta,
      0,
      0,
      K.TUnit,
      lid_of_name env decl.item_meta.name,
      [ Krml.Helpers.fresh_binder "vector" input ],
      body )

(** Identify a closed Global Box drop-glue signature and recover its Rust pointee. Other allocators,
    generic dictionaries and unrelated destructors must retain their extracted implementation. *)
let global_box_destructor_element env (decl : C.fun_decl) =
  let matched =
    match decl.src, List.rev decl.item_meta.name with
    | C.TraitImplFun (_, trait_ref, item_id, _), C.PeInstantiated binder :: _ ->
        let trait_decl = env.get_nth_trait_decl trait_ref.id in
        pure_lid_of_name env (pure_c_name trait_decl.item_meta.name)
        = ([ "core"; "marker" ], "Destruct")
        && Charon.GAstUtils.get_method_name env.crate trait_ref.id item_id = "drop_glue"
        && begin match binder.binder_value.types with
        | [ _; C.TAdt allocator ] ->
            Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
              (Charon.NameMatcher.mk_empty_maps ())
              (Charon.NameMatcher.parse_pattern "alloc::alloc::Global")
              allocator.id allocator.builtin allocator.generics
        | _ -> false
        end
    | _ -> false
  in
  if
    (not matched) || decl.generics.types <> []
    || decl.generics.const_generics <> []
    || decl.generics.trait_clauses <> []
  then
    None
  else
    match
      decl.signature.inputs
    with
    | [ C.TRef (_, C.TAdt ({ builtin = Some C.TBox; _ } as reference), C.RMut) ] ->
        let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        List.nth_opt arguments.types 0
    | _ -> None

(** Supply Global Box<[T]> destruction when Rust's type structure proves T has no destructor.
    Arbitrary ADTs and custom Drop are deliberately left on the extracted implementation path. This
    handles erased box storage without inspecting the standard library's private fields. *)
let boxed_slice_destructor env (decl : C.fun_decl) =
  let rec dropless_storage = function
    | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ -> Some true
    | C.TFnDef _ -> Some false
    | C.TPattern (ty, _) -> dropless_storage ty
    | C.TArray (_, { kind = C.CInteger count; _ }, _)
      when Z.equal (Charon.Scalars.get_val count) Z.zero -> Some false
    | C.TArray (element, { kind = C.CInteger _; _ }, _) -> dropless_storage element
    | C.TAdt ({ builtin = Some C.TTuple; _ } as reference) ->
        let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        List.fold_left
          (fun result ty ->
            match result, dropless_storage ty with
            | Some left, Some right -> Some (left || right)
            | _ -> None)
          (Some false) arguments.types
    | _ -> None
  in
  match global_box_destructor_element env decl with
  | Some (C.TSlice (rust_element, _)) ->
      Option.bind (dropless_storage rust_element) (fun has_storage ->
          let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
          let output, inputs = Krml.Helpers.flatten_arrow signature in
          let element = typ_of_ty env rust_element in
          match inputs with
          | [ (K.TBuf ((K.TApp (dst, [ item; K.TInt SizeT ]) as storage), false) as input) ]
            when is_dst_ref dst && item = element && output = K.TUnit && scheme.n = 0
                 && scheme.n_cgs = 0 ->
              let receiver = K.with_type input (K.EBound 0) in
              let value = Krml.Helpers.mk_deref storage receiver.node in
              let pointer = K.with_type (K.TBuf (element, false)) (K.EField (value, "ptr")) in
              let length = K.with_type (K.TInt SizeT) (K.EField (value, "meta")) in
              let allocated =
                if has_storage then
                  K.with_type K.TBool
                    (K.EApp
                       (Krml.Helpers.mk_op Neq (K.TInt SizeT), [ length; Krml.Helpers.zero_usize ]))
                else
                  K.with_type K.TBool (K.EBool false)
              in
              let body =
                K.with_type K.TUnit
                  (K.EApp
                     ( Builtin.expr_of_builtin_t Builtin.free_storage [ element ],
                       [ pointer; allocated ] ))
              in
              Some
                (K.DFunction
                   ( None,
                     flags_of_meta decl.item_meta,
                     0,
                     0,
                     K.TUnit,
                     lid_of_name env decl.item_meta.name,
                     [ Krml.Helpers.fresh_binder "boxed" input ],
                     body ))
          | _ -> None)
  | _ -> None

(** Destroy an opaque Global Box<dyn Trait> through Charon's actual vtable shim ABI, then free its
    nonzero allocation. The copied fat pointer keeps metadata available across user Drop; zero-size
    objects still run their destructor, but their dangling storage must never be freed. Only closed
    monomorphic vtables with explicit size/drop fields are supported; other forms remain opaque. *)
let boxed_dyn_destructor env (decl : C.fun_decl) =
  match decl.body, global_box_destructor_element env decl with
  | C.OpaqueBody, Some (C.TDynTrait pred) ->
      let principal = List.hd pred.binder.binder_params.trait_clauses in
      let trait_decl = env.get_nth_trait_decl principal.trait.binder_value.id in
      Option.bind trait_decl.vtable (fun reference ->
          let vtable_decl = env.get_nth_type reference.id in
          if vtable_decl.generics.types <> [] || vtable_decl.generics.const_generics <> [] then
            None
          else
            match
              vtable_decl.src, vtable_decl.kind
            with
            | C.VTableType (_, roles, _), C.Struct fields ->
                let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
                let output, inputs = Krml.Helpers.flatten_arrow signature in
                let storage = ptr_typ_of_ty env ~const:false (C.TDynTrait pred) in
                let vtable_type = vtable_typ_of_dyn_pred env pred in
                if
                  inputs <> [ K.TBuf (storage, false) ]
                  || output <> K.TUnit || scheme.n <> 0 || scheme.n_cgs <> 0
                then
                  failwith "Unsupported boxed dyn destruction signature";
                let field role =
                  List.combine fields roles
                  |> List.mapi (fun index (field, kind) -> index, field, kind)
                  |> List.find_map (fun (index, field, kind) ->
                      if kind = role then
                        Some (index, field)
                      else
                        None)
                  |> Option.get
                in
                let input = List.hd inputs in
                let receiver = K.with_type input (K.EBound 0) in
                let binder, value = Krml.Helpers.mk_binding ~mut:true "owned" storage in
                let initial = Krml.Helpers.mk_deref storage receiver.node in
                let metadata =
                  K.with_type (K.TBuf (vtable_type, false)) (K.EField (value, "meta"))
                in
                let table = Krml.Helpers.mk_deref vtable_type metadata.node in
                let get role =
                  let index, field = field role in
                  K.with_type (typ_of_ty env field.field_ty)
                    (K.EField (table, struct_field_name index field))
                in
                let size = get C.VTableSize in
                if size.typ <> K.TInt SizeT then
                  failwith "Boxed dyn vtable size must be usize";
                let allocated_binder, allocated =
                  Krml.Helpers.mk_binding ~mut:true "allocated" K.TBool
                in
                let has_storage =
                  K.with_type K.TBool
                    (K.EApp
                       (Krml.Helpers.mk_op Neq (K.TInt SizeT), [ size; Krml.Helpers.zero_usize ]))
                in
                let drop = get C.VTableDrop in
                let drop_signature = Krml.Helpers.fold_arrow [ storage ] K.TUnit in
                let drop = K.with_type drop_signature (K.ECast (drop, drop_signature)) in
                let destroy = K.with_type K.TUnit (K.EApp (drop, [ value ])) in
                let pointer =
                  K.with_type (K.TBuf (Builtin.c_void_t, false)) (K.EField (value, "ptr"))
                in
                let release =
                  K.with_type K.TUnit
                    (K.EApp
                       ( Builtin.expr_of_builtin_t Builtin.free_storage [ Builtin.c_void_t ],
                         [ pointer; allocated ] ))
                in
                let assign target value = K.with_type K.TUnit (K.EAssign (target, value)) in
                let body =
                  Krml.Helpers.nest
                    [
                      binder, K.with_type storage K.EAny;
                      allocated_binder, K.with_type K.TBool K.EAny;
                    ]
                    K.TUnit
                    (K.with_type K.TUnit
                       (K.ESequence
                          [ assign value initial; assign allocated has_storage; destroy; release ]))
                in
                Some
                  (K.DFunction
                     ( None,
                       flags_of_meta decl.item_meta,
                       0,
                       0,
                       K.TUnit,
                       lid_of_name env decl.item_meta.name,
                       [ Krml.Helpers.fresh_binder "boxed" input ],
                       body ))
            | _ -> None)
  | _ -> None

(** Compose closed Global Box<T> destruction only when a real user Drop implementation is extracted
    and every struct field is certified dropless. Copy impls are positive compiler evidence, not an
    inference from absent Drop declarations. Unknown fields, layouts or missing user Drop leave the
    glue opaque; this deliberately does not synthesize arbitrary recursive Rust drop glue. *)
let boxed_sized_destructor env (decl : C.fun_decl) =
  let trait_is id name =
    match C.TraitDeclId.Map.find_opt id env.crate.trait_decls with
    | Some declaration -> pure_lid_of_name env (pure_c_name declaration.item_meta.name) = name
    | None -> false
  in
  let copy_proven ty =
    C.TraitImplId.Map.to_list env.crate.trait_impls
    |> List.exists (fun (_, (implementation : C.trait_impl)) ->
        (not implementation.C.is_negative)
        && implementation.generics.types = []
        && implementation.generics.const_generics = []
        && implementation.generics.trait_clauses = []
        && trait_is implementation.impl_trait.id ([ "core"; "marker" ], "Copy")
        &&
        match implementation.impl_trait.generics.types with
        | [ self ] -> erase_cast_regions self = erase_cast_regions ty
        | _ -> false)
  in
  let rec dropless = function
    | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ | C.TFnDef _ -> true
    | C.TPattern (inner, _) -> dropless inner
    | C.TArray (_, { kind = C.CInteger length; _ }, _)
      when Z.equal (Charon.Scalars.get_val length) Z.zero -> true
    | C.TArray (element, _, _) -> dropless element
    | C.TAdt ({ builtin = Some C.TTuple; _ } as reference) ->
        let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
        List.for_all dropless arguments.types
    | C.TAdt reference as ty ->
        copy_proven ty
        || List.exists
             (fun pattern ->
               Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
                 (Charon.NameMatcher.mk_empty_maps ())
                 (Charon.NameMatcher.parse_pattern pattern)
                 reference.id reference.builtin reference.generics)
             [ "core::ptr::non_null::NonNull<@>"; "core::mem::manually_drop::ManuallyDrop<@>" ]
    | _ -> false
  in
  match decl.body, global_box_destructor_element env decl with
  | C.OpaqueBody, Some (C.TAdt reference as pointee) ->
      let declaration = env.get_nth_type reference.id in
      begin match declaration.kind with
      | C.Struct fields ->
          let arguments = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
          let field_type (field : C.field) =
            C.tsubst
              (List.map
                 (fun (constant : C.constant_expr) -> constant.kind)
                 arguments.const_generics)
              arguments.types field.field_ty
          in
          let targets =
            C.FunDeclId.Map.to_list env.crate.fun_decls
            |> List.filter_map (fun (_, (target : C.fun_decl)) ->
                match target.C.src, target.body, target.signature.inputs with
                | ( C.TraitImplFun (_, trait_ref, _, _),
                    C.StructuredBody _,
                    [ C.TRef (_, self, C.RMut) ] )
                  when trait_is trait_ref.id ([ "core"; "ops"; "drop" ], "Drop")
                       && erase_cast_regions self = erase_cast_regions pointee -> Some target
                | _ -> None)
          in
          let sizes =
            List.map
              (fun (_, (layout : C.layout)) ->
                match layout.size.chosen with
                | Some (C.SizeExprConstant { kind = C.CInteger size; _ }) ->
                    Some (not (Z.equal (Charon.Scalars.get_val size) Z.zero))
                | _ -> None)
              declaration.layout
          in
          begin match targets, sizes with
          | [ target ], Some allocated :: rest
            when List.for_all (( = ) (Some allocated)) rest
                 && List.for_all (fun field -> dropless (field_type field)) fields ->
              let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
              let output, inputs = Krml.Helpers.flatten_arrow signature in
              let target_scheme, target_signature =
                typ_of_signature env (C.bound_fun_sig_of_decl target)
              in
              let target_output, target_inputs = Krml.Helpers.flatten_arrow target_signature in
              let element = typ_of_ty env pointee in
              let pointer = K.TBuf (element, false) in
              if
                scheme.n <> 0 || scheme.n_cgs <> 0 || output <> K.TUnit
                || inputs <> [ K.TBuf (pointer, false) ]
                || target_scheme.n <> 0 || target_scheme.n_cgs <> 0 || target_output <> K.TUnit
                || target_inputs <> [ pointer ]
              then
                failwith "Incompatible extracted boxed pointee Drop signature";
              let input = List.hd inputs in
              let receiver = K.with_type input (K.EBound 0) in
              let binder, owned = Krml.Helpers.mk_binding ~mut:true "owned" pointer in
              let initial = Krml.Helpers.mk_deref pointer receiver.node in
              let destroy =
                K.with_type K.TUnit
                  (K.EApp
                     ( K.with_type target_signature
                         (K.EQualified (lid_of_name env target.item_meta.name)),
                       [ owned ] ))
              in
              let release =
                K.with_type K.TUnit
                  (K.EApp
                     ( Builtin.expr_of_builtin_t Builtin.free_storage [ element ],
                       [ owned; K.with_type K.TBool (K.EBool allocated) ] ))
              in
              let body =
                Krml.Helpers.nest
                  [ binder, K.with_type pointer K.EAny ]
                  K.TUnit
                  (K.with_type K.TUnit
                     (K.ESequence
                        [ K.with_type K.TUnit (K.EAssign (owned, initial)); destroy; release ]))
              in
              Some
                (K.DFunction
                   ( None,
                     flags_of_meta decl.item_meta,
                     0,
                     0,
                     K.TUnit,
                     lid_of_name env decl.item_meta.name,
                     [ Krml.Helpers.fresh_binder "boxed" input ],
                     body ))
          | _ -> None
          end
      | _ -> None
      end
  | _ -> None

(** Emit supported Global vector methods using the existing runtime representation. Allocation and
    moves require known monomorphic layouts; observers support polymorphic elements too. Missing
    layouts and unimplemented Clone behavior are rejected, never guessed or shallow-copied. *)
let vector_definition env (decl : C.fun_decl) operation =
  let open K in
  let env = { env with generic_params = decl.generics } in
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  let element =
    match output, inputs with
    | TApp (lid, [ t ]), [ TUnit ] when lid = Builtin.vec -> t
    | TApp (lid, [ t ]), [ TInt SizeT ] when lid = Builtin.vec -> t
    | TApp (lid, [ t ]), [ TInt SizeT; _ ] when lid = Builtin.vec -> t
    | TApp (lid, [ t ]), [ value; TInt SizeT ] when lid = Builtin.vec && value = t -> t
    | TApp (lid, [ t ]), [ TApp (slice, [ item; TInt SizeT ]) ]
      when lid = Builtin.vec && is_dst_ref slice && item = t -> t
    | TApp (slice, [ item; TInt SizeT ]), [ TApp (lid, [ t ]) ]
      when lid = Builtin.vec && is_dst_ref slice && item = t -> t
    | _, [ TBuf (TApp (lid, [ t ]), _) ] when lid = Builtin.vec -> t
    | TUnit, [ TBuf (TApp (lid, [ t ]), false); TInt SizeT ] when lid = Builtin.vec -> t
    | TUnit, [ TBuf (TApp (lid, [ t ]), false); value ] when lid = Builtin.vec && value = t -> t
    | TUnit, [ TBuf (TApp (lid, [ t ]), false); TInt SizeT; value ]
      when lid = Builtin.vec && value = t -> t
    | TUnit, [ TBuf (TApp (lid, [ t ]), false); TApp (slice, [ item; TInt SizeT ]) ]
      when lid = Builtin.vec && is_dst_ref slice && item = t -> t
    | _ -> failwith "Unsupported vector observer signature"
  in
  let app builtin arguments =
    let callee = Builtin.expr_of_builtin_t builtin [ element ] in
    let result, _ = Krml.Helpers.flatten_arrow callee.typ in
    with_type result (EApp (callee, arguments))
  in
  let receiver = with_type (List.hd inputs) (EBound (List.length inputs - 1)) in
  let body =
    match operation with
    | "new"
    | "with_capacity"
    | "with_capacity_in"
    | "push"
    | "reserve"
    | "reserve_exact"
    | "append_elements"
    | "into_boxed_slice"
    | "from_boxed_slice"
    | "extend_from_slice"
    | "resize"
    | "from_elem" ->
        if scheme.n <> 0 || scheme.n_cgs <> 0 then
          failwith "Vector construction requires monomorphic Rust layout";
        let rust_element =
          let vector_type =
            if
              List.mem operation
                [
                  "push";
                  "reserve";
                  "reserve_exact";
                  "append_elements";
                  "extend_from_slice";
                  "resize";
                ]
            then
              match
                decl.signature.inputs
              with
              | C.TRef (_, ty, _) :: _ -> ty
              | _ -> failwith "Expected mutable vector receiver"
            else if operation = "into_boxed_slice" then
              List.hd decl.signature.inputs
            else
              decl.signature.output
          in
          match vector_type with
          | C.TAdt tref ->
              let generics = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
              List.hd generics.types
          | _ -> failwith "Expected vector return type"
        in
        let layout_value size =
          match size.C.chosen with
          | Some (C.SizeExprConstant { kind = C.CInteger value; _ }) ->
              Some (expression_of_integer_value value)
          | _ -> None
        in
        let rec query builtin choose rust_type =
          let c_query () =
            with_type (TInt SizeT)
              (EApp
                 ( Builtin.expr_of_builtin_t builtin [ typ_of_ty env rust_type ],
                   [ Krml.Helpers.eunit ] ))
          in
          match rust_type with
          | C.TAdt { builtin = Some (C.TTuple | C.TBox); _ } -> c_query ()
          | C.TAdt { id; _ } ->
              let layouts = (env.get_nth_type id).layout in
              let values = List.map (fun (_, layout) -> layout_value (choose layout)) layouts in
              begin match values with
              | Some value :: rest when List.for_all (( = ) (Some value)) rest -> value
              | _ -> failwith "Missing or target-dependent Rust vector element layout"
              end
          | C.TArray (item, length, _) ->
              let item_layout = query builtin choose item in
              if builtin.Builtin.name = Builtin.alignof.name then
                item_layout
              else
                with_type (TInt SizeT)
                  (EApp
                     ( Krml.Helpers.mk_op Mult (TInt SizeT),
                       [ item_layout; expression_of_const_generic env length ] ))
          | C.TPattern (ty, _) -> query builtin choose ty
          | _ -> c_query ()
        in
        let size = query Builtin.sizeof (fun layout -> layout.C.size) rust_element in
        let alignment = query Builtin.alignof (fun layout -> layout.C.align) rust_element in
        if List.mem operation [ "extend_from_slice"; "resize"; "from_elem" ] then begin
          (* Bytewise cloning is valid only for structurally Copy representations. In
             particular, never shallow-copy an owned ADT with an arbitrary Clone impl. *)
          let rec copy_layout = function
            | C.TScalar (C.TInteger (C.Signed I128 | C.Unsigned U128)) -> false
            | C.TScalar _ | C.TRef (_, _, C.RShared) | C.TRawPtr _ | C.TFnPtr _ -> true
            | C.TArray (item, _, _) | C.TPattern (item, _) -> copy_layout item
            | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                List.for_all copy_layout args.types
            | _ -> false
          in
          if not (copy_layout rust_element) then
            failwith "Vector cloning requires structurally Copy element layout";
          if operation <> "extend_from_slice" then begin
            let rec zero = function
              | C.TArray (item, count, _) ->
                  (match count.kind with
                    | C.CInteger value -> Z.equal (Charon.Scalars.get_val value) Z.zero
                    | _ -> false)
                  || zero item
              | C.TPattern (item, _) -> zero item
              | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                  let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                  List.for_all zero args.types
              | _ -> false
            in
            let length =
              with_type (TInt SizeT)
                (EBound
                   (if operation = "resize" then
                      1
                    else
                      0))
            in
            let value index =
              with_type (TBuf (element, true)) (EAddrOf (with_type element (EBound index)))
            in
            let stride =
              with_type (TInt SizeT)
                (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
            in
            if operation = "resize" then
              if zero rust_element then
                app Builtin.vec_resize_zst [ receiver; length ]
              else
                app Builtin.vec_resize_copy [ receiver; length; value 0; size; alignment; stride ]
            else if zero rust_element then
              app Builtin.vec_from_elem_zst [ length; alignment ]
            else
              app Builtin.vec_from_elem_copy [ value 1; length; size; alignment; stride ]
          end
          else begin
            let source = with_type (List.nth inputs 1) (EBound 0) in
            let stride =
              with_type (TInt SizeT)
                (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
            in
            let builtin =
              match source.typ with
              | TApp (lid, _) when lid = Builtin.dst_ref_shared -> Builtin.vec_extend_copy_shared
              | _ -> Builtin.vec_extend_copy_mut
            in
            app builtin [ receiver; source; size; alignment; stride ]
          end
        end
        else if
          List.mem operation
            [
              "push";
              "reserve";
              "reserve_exact";
              "append_elements";
              "into_boxed_slice";
              "from_boxed_slice";
            ]
        then begin
          let rec unsupported_scalar_layout = function
            | C.TFnDef _ | C.TScalar (C.TInteger (C.Signed I128 | C.Unsigned U128)) -> true
            | C.TArray (item, _, _) | C.TPattern (item, _) -> unsupported_scalar_layout item
            | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                List.exists unsupported_scalar_layout args.types
            | _ -> false
          in
          if unsupported_scalar_layout rust_element then
            failwith "Vector growth requires supported function-item and scalar layout";
          let rec zero = function
            | C.TArray (item, length, _) ->
                (match length.kind with
                  | C.CInteger value -> Z.equal (Charon.Scalars.get_val value) Z.zero
                  | _ -> false)
                || zero item
            | C.TPattern (item, _) -> zero item
            | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                List.for_all zero args.types
            | C.TAdt { id; builtin = None; _ } ->
                let sizes =
                  List.map
                    (fun (_, layout) -> layout_value layout.C.size)
                    (env.get_nth_type id).layout
                in
                begin match sizes with
                | Some { node = EConstant (_, "0"); _ } :: rest ->
                    List.for_all
                      (function
                        | Some { node = EConstant (_, "0"); _ } -> true
                        | _ -> false)
                      rest
                | _ -> false
                end
            | _ -> false
          in
          let stride =
            with_type (TInt SizeT)
              (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
          in
          if List.mem operation [ "reserve"; "reserve_exact" ] then
            app
              (if operation = "reserve" then
                 Builtin.vec_reserve
               else
                 Builtin.vec_reserve_exact)
              [ receiver; with_type (TInt SizeT) (EBound 0); size; alignment; stride ]
          else if operation = "append_elements" then
            let source = with_type (List.nth inputs 1) (EBound 0) in
            let builtin =
              match source.typ with
              | TApp (lid, _) when lid = Builtin.dst_ref_shared -> Builtin.vec_extend_copy_shared
              | _ -> Builtin.vec_extend_copy_mut
            in
            app builtin [ receiver; source; size; alignment; stride ]
          else if operation = "from_boxed_slice" then
            app Builtin.vec_from_boxed_slice [ receiver; size ]
          else if operation = "into_boxed_slice" then
            let data = app Builtin.vec_into_boxed_data [ receiver; size; alignment; stride ] in
            let borrowed = with_type (TBuf (receiver.typ, true)) (EAddrOf receiver) in
            let length = app Builtin.vec_length [ borrowed ] in
            with_type output (EFlat [ Some "ptr", data; Some "meta", length ])
          else if zero rust_element then
            app Builtin.vec_push_zst [ receiver ]
          else
            app Builtin.vec_push [ receiver; with_type element (EBound 0); size; alignment ]
        end
        else if operation = "new" then
          app Builtin.vec_empty [ size; alignment ]
        else begin
          (* Restrict allocated elements to representations whose C stride preserves Rust
             alignment. Arbitrary ADTs and tuples can change layout during datatype erasure. *)
          let rec compatible = function
            | C.TFnDef _ | C.TScalar (C.TInteger (C.Signed I128 | C.Unsigned U128)) -> false
            | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ | C.TNever -> true
            | C.TArray (item, _, _) | C.TPattern (item, _) -> compatible item
            | C.TAdt { id; builtin = None; _ } ->
                let sizes =
                  List.map
                    (fun (_, layout) -> layout_value layout.C.size)
                    (env.get_nth_type id).layout
                in
                begin match sizes with
                | Some { node = EConstant (_, "0"); _ } :: rest ->
                    List.for_all
                      (function
                        | Some { node = EConstant (_, "0"); _ } -> true
                        | _ -> false)
                      rest
                | _ -> false
                end
            | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                let generics = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
                generics.types = []
            | _ -> false
          in
          if not (compatible rust_element) then
            failwith "Vector allocation requires a scalar/pointer/array or known zero-sized element";
          let stride =
            with_type (TInt SizeT)
              (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
          in
          app Builtin.vec_with_capacity
            [ with_type (TInt SizeT) (EBound (List.length inputs - 1)); size; alignment; stride ]
        end
    | "len" -> app Builtin.vec_length [ receiver ]
    | "capacity" ->
        let size =
          with_type (TInt SizeT)
            (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
        in
        app Builtin.vec_capacity [ receiver; size ]
    | "set_len" ->
        let size =
          with_type (TInt SizeT)
            (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
        in
        app Builtin.vec_set_length [ receiver; with_type (TInt SizeT) (EBound 0); size ]
    | "clear" | "truncate" ->
        let rust_element =
          match decl.signature.inputs with
          | C.TRef (_, C.TAdt tref, _) :: _ ->
              let generics = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
              List.hd generics.types
          | _ -> failwith "Expected a mutable vector receiver"
        in
        (* Do not exploit the general Drop omission to discard owned elements. Only types whose
           lack of destruction is known structurally can use this non-dropping implementation. *)
        let rec dropless = function
          | C.TScalar _ | C.TRef _ | C.TRawPtr _ | C.TFnPtr _ | C.TFnDef _ | C.TNever -> true
          | C.TArray (element, _, _) | C.TPattern (element, _) -> dropless element
          | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
              let generics = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
              List.for_all dropless generics.types
          | _ -> false
        in
        if not (dropless rust_element) then
          failwith "Vector shrinking requires structurally dropless element types";
        let size =
          with_type (TInt SizeT)
            (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
        in
        let length =
          if operation = "clear" then
            Krml.Helpers.zero_usize
          else
            with_type (TInt SizeT) (EBound 0)
        in
        let update = app Builtin.vec_set_length [ receiver; length; size ] in
        if operation = "clear" then
          update
        else
          with_type TUnit
            (EIfThenElse
               ( with_type TBool
                   (EApp
                      ( Krml.Helpers.mk_op Lt (TInt SizeT),
                        [ length; app Builtin.vec_length [ receiver ] ] )),
                 update,
                 Krml.Helpers.eunit ))
    | "pop" ->
        if scheme.n <> 0 || scheme.n_cgs <> 0 then
          failwith "Vector pop requires monomorphic element types";
        (* Moving out of the final initialized slot changes only length. Do not
           read the slot for Rust unit, which has no backing element storage. *)
        let length = app Builtin.vec_length [ receiver ] in
        let empty =
          with_type TBool
            (EApp (Krml.Helpers.mk_op Eq (TInt SizeT), [ length; Krml.Helpers.zero_usize ]))
        in
        let size =
          with_type (TInt SizeT)
            (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ element ], [ Krml.Helpers.eunit ]))
        in
        let shortened =
          with_type (TInt SizeT)
            (EApp
               ( Krml.Helpers.mk_op Sub (TInt SizeT),
                 [ length; with_type (TInt SizeT) (EConstant (SizeT, "1")) ] ))
        in
        let moved =
          if element = TUnit then
            Krml.Helpers.eunit
          else
            let rust_element =
              match decl.signature.inputs with
              | C.TRef (_, C.TAdt tref, _) :: _ ->
                  let generics =
                    Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref
                  in
                  List.hd generics.types
              | _ -> failwith "Expected a mutable vector receiver"
            in
            (* Rust layout also detects user-defined ZSTs before datatype erasure. *)
            let is_zero expression =
              match expression.node with
              | EConstant (_, "0") -> true
              | _ -> false
            in
            let rec zero_sized = function
              | C.TAdt ({ builtin = Some C.TTuple; _ } as tref) ->
                  let generics =
                    Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref
                  in
                  List.for_all zero_sized generics.types
              | C.TAdt { builtin = None; id; _ } ->
                  let layouts = (env.get_nth_type id).layout in
                  let sizes =
                    List.map
                      (fun (_, layout) ->
                        match layout.C.size.chosen with
                        | Some (C.SizeExprConstant { kind = C.CInteger value; _ }) ->
                            Some (is_zero (expression_of_integer_value value))
                        | _ -> None)
                      layouts
                  in
                  begin match sizes with
                  | Some zero :: rest when List.for_all (( = ) (Some zero)) rest -> zero
                  | _ -> failwith "Missing or target-dependent Rust vector element size"
                  end
              | C.TArray (item, length, _) ->
                  is_zero (expression_of_const_generic env length) || zero_sized item
              | C.TPattern (ty, _) -> zero_sized ty
              | _ -> false
            in
            if zero_sized rust_element then
              with_type element EAny
            else
              with_type element (EBufRead (app Builtin.vec_data_mut [ receiver ], length))
        in
        with_type output
          (EIfThenElse
             ( empty,
               with_type output (ECons ("None", [])),
               with_type output
                 (ESequence
                    [
                      app Builtin.vec_set_length [ receiver; shortened; size ];
                      with_type output (ECons ("Some", [ moved ]));
                    ]) ))
    | "is_empty" ->
        with_type TBool
          (EApp
             ( Krml.Helpers.mk_op Eq (TInt SizeT),
               [ app Builtin.vec_length [ receiver ]; Krml.Helpers.zero_usize ] ))
    | "as_ptr" ->
        app
          (if !Options.no_const then
             Builtin.vec_data_mut
           else
             Builtin.vec_data_shared)
          [ receiver ]
    | "as_mut_ptr" -> app Builtin.vec_data_mut [ receiver ]
    | "as_slice" | "as_mut_slice" ->
        let pointer =
          app
            (if operation = "as_slice" && not !Options.no_const then
               Builtin.vec_data_shared
             else
               Builtin.vec_data_mut)
            [ receiver ]
        in
        with_type output
          (EFlat [ Some "ptr", pointer; Some "meta", app Builtin.vec_length [ receiver ] ])
    | _ -> assert false
  in
  DFunction
    ( None,
      flags_of_meta decl.item_meta,
      scheme.n_cgs,
      scheme.n,
      output,
      lid_of_name env decl.item_meta.name,
      List.map (Krml.Helpers.fresh_binder "v") inputs,
      body )

(** Identify ownership-only Global Box conversions, without treating allocation or custom allocator
    destruction as identity operations. MaybeUninit conversion remains unsafe. *)
let is_box_pointer_conversion env (decl : C.fun_decl) =
  let allocator_allowed =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated binder :: C.PeIdent ("assume_init", _) :: _ ->
        begin match binder.binder_value.types with
        | [ _; C.TAdt tref ] ->
            Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
              (Charon.NameMatcher.mk_empty_maps ())
              (Charon.NameMatcher.parse_pattern "alloc::alloc::Global")
              tref.id tref.builtin tref.generics
        | _ -> false
        end
    | C.PeIdent ("assume_init", _) :: _ -> false
    | _ -> true
  in
  let name =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated _ :: rest -> List.rev rest
    | _ -> decl.item_meta.name
  in
  allocator_allowed
  && List.exists
       (fun pattern ->
         Charon.NameMatcher.match_name env.name_ctx RustNames.config
           (Charon.NameMatcher.parse_pattern pattern)
           name)
       [
         "alloc::boxed::{Box}::from_raw";
         "alloc::boxed::{Box}::into_raw";
         "alloc::boxed::{Box}::from_non_null";
         "alloc::boxed::{Box}::into_non_null";
         "alloc::boxed::{Box}::assume_init";
         "alloc::boxed::{alloc::boxed::Box<@T>}::from_raw";
         "alloc::boxed::{alloc::boxed::Box<@T>}::into_raw";
         "alloc::boxed::{alloc::boxed::Box<@T>}::from_non_null";
         "alloc::boxed::{alloc::boxed::Box<@T>}::into_non_null";
         "alloc::boxed::{alloc::boxed::Box<@T, alloc::alloc::Global>}::from_raw";
         "alloc::boxed::{alloc::boxed::Box<@T, alloc::alloc::Global>}::into_raw";
         "alloc::boxed::{alloc::boxed::Box<@T, alloc::alloc::Global>}::from_non_null";
         "alloc::boxed::{alloc::boxed::Box<@T, alloc::alloc::Global>}::into_non_null";
         "alloc::boxed::{alloc::boxed::Box<core::mem::maybe_uninit::MaybeUninit<@T>>}::assume_init";
         "alloc::boxed::{alloc::boxed::Box<core::mem::maybe_uninit::MaybeUninit<@T>, \
          alloc::alloc::Global>}::assume_init";
       ]

(** Preserve both the allocation address and any DST metadata during ownership conversion.
    Initialized MaybeUninit storage may change its pointer's target type, never its bits. *)
let box_pointer_conversion env (decl : C.fun_decl) =
  let env = { env with generic_params = decl.generics } in
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  (* NonNull is an extracted wrapper, not a different allocation. Validate its field before
     projecting or rebuilding it, including the pointer's DST metadata when present. *)
  let nonnull_field = function
    | C.TAdt reference
      when Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
             (Charon.NameMatcher.mk_empty_maps ())
             (Charon.NameMatcher.parse_pattern "core::ptr::non_null::NonNull<@>")
             reference.id reference.builtin reference.generics ->
        let declaration = env.get_nth_type reference.id in
        begin match declaration.kind with
        | C.Struct [ field ] ->
            let ty =
              match
                Charon.Substitute.type_decl_get_instantiated_field_types declaration None
                  reference.generics
              with
              | [ ty ] -> ty
              | _ -> failwith "NonNull ownership conversion requires a single instantiated field"
            in
            let rec raw_pointer = function
              | C.TRawPtr _ -> true
              | C.TPattern (ty, _) -> raw_pointer ty
              | _ -> false
            in
            if not (raw_pointer ty) then
              failwith "NonNull ownership conversion requires an extracted raw-pointer field";
            Some (struct_field_name 0 field, typ_of_ty env ty)
        | _ -> failwith "NonNull ownership conversion requires its extracted single-field struct"
        end
    | _ -> None
  in
  let pointer_cast output value =
    match value.K.typ, output with
    | K.TBuf _, K.TBuf _ -> cast_raw_pointer output value
    | K.TApp (source, [ base; metadata ]), K.TApp (target, [ element; target_metadata ])
      when is_dst_ref source && is_dst_ref target && metadata = target_metadata ->
        (* Operands here are only parameters or their wrapper fields, so projecting both fields
           does not duplicate evaluation. Avoid introducing a temporary before Cleanup1. *)
        let source_pointer = K.TBuf (base, source = Builtin.dst_ref_shared) in
        let target_pointer = K.TBuf (element, target = Builtin.dst_ref_shared) in
        let pointer = K.with_type source_pointer (K.EField (value, "ptr")) in
        K.with_type output
          (K.EFlat
             [
               Some "ptr", K.with_type target_pointer (K.ECast (pointer, target_pointer));
               Some "meta", K.with_type metadata (K.EField (value, "meta"));
             ])
    | _ -> failwith "Incompatible ownership conversion pointer metadata"
  in
  let body =
    match decl.signature.inputs, inputs with
    | [ rust_input ], [ input ] ->
        let value = K.with_type input (K.EBound 0) in
        begin match nonnull_field rust_input, nonnull_field decl.signature.output with
        | Some (field, pointer), None ->
            pointer_cast output (K.with_type pointer (K.EField (value, field)))
        | None, Some (field, pointer) ->
            K.with_type output (K.EFlat [ Some field, pointer_cast pointer value ])
        | None, None when input = output -> value
        | None, None -> pointer_cast output value
        | _ -> failwith "Unexpected NonNull-to-NonNull Box ownership conversion"
        end
    | _ -> failwith "Unsupported Box pointer conversion representation"
  in
  K.DFunction
    ( None,
      flags_of_meta decl.item_meta,
      scheme.n_cgs,
      scheme.n,
      output,
      lid_of_name env decl.item_meta.name,
      List.map (Krml.Helpers.fresh_binder "pointer") inputs,
      body )

(** Recognize the Global allocation-only Box constructor, not custom allocator variants. *)
let is_box_uninit env (decl : C.fun_decl) =
  let name =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated _ :: rest -> List.rev rest
    | _ -> decl.item_meta.name
  in
  List.exists
    (fun pattern ->
      Charon.NameMatcher.match_name env.name_ctx RustNames.config
        (Charon.NameMatcher.parse_pattern pattern)
        name)
    [
      "alloc::boxed::{Box}::new_uninit";
      "alloc::boxed::{alloc::boxed::Box<@T, alloc::alloc::Global>}::new_uninit";
    ]

(** Allocate known monomorphic MaybeUninit storage without reading or initializing it. The runtime
    validates Rust size/alignment against the translated C object; missing layouts fail explicitly.
    Zero-sized objects retain aligned non-null dangling addresses without allocating. *)
let box_uninit_definition env (decl : C.fun_decl) =
  let open K in
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  if scheme.n <> 0 || scheme.n_cgs <> 0 || inputs <> [ TUnit ] then
    failwith "Uninitialized Box allocation requires a monomorphic nullary signature";
  let storage, rust_storage =
    match output, decl.signature.output with
    | TBuf (storage, false), C.TAdt ({ builtin = Some C.TBox; _ } as tref) ->
        let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls tref in
        storage, List.hd args.types
    | _ -> failwith "Uninitialized Box allocation requires sized owned storage"
  in
  let layout =
    match rust_storage with
    | C.TAdt { id; _ } -> (env.get_nth_type id).layout
    | _ -> failwith "Missing MaybeUninit storage layout"
  in
  let query choose =
    let values =
      List.map
        (fun (_, layout) ->
          match (choose layout).C.chosen with
          | Some (C.SizeExprConstant { kind = C.CInteger value; _ }) ->
              Some (expression_of_integer_value value)
          | _ -> None)
        layout
    in
    match values with
    | Some value :: rest when List.for_all (( = ) (Some value)) rest -> value
    | _ -> failwith "Missing or target-dependent uninitialized Box layout"
  in
  let size = query (fun layout -> layout.C.size) in
  let alignment = query (fun layout -> layout.C.align) in
  let stride =
    with_type (TInt SizeT)
      (EApp (Builtin.expr_of_builtin_t Builtin.sizeof [ storage ], [ Krml.Helpers.eunit ]))
  in
  let body =
    with_type output
      (EApp (Builtin.expr_of_builtin_t Builtin.box_uninit [ storage ], [ size; alignment; stride ]))
  in
  DFunction
    ( None,
      flags_of_meta decl.item_meta,
      0,
      0,
      output,
      lid_of_name env decl.item_meta.name,
      [ Krml.Helpers.fresh_binder "unit" TUnit ],
      body )

(** Lower a monomorphic Rust atomic_load intrinsic without weakening its memory order. Only integer
    and thin-pointer representations supported by the C builtins are accepted. Uninstantiated
    orderings, invalid load orders and 64-bit integers on 32-bit targets fail explicitly. *)
let atomic_load_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  if scheme.n <> 0 || scheme.n_cgs <> 0 then
    failwith "Atomic loads require monomorphic type and ordering arguments";
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  let generics =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated binder :: _ -> binder.binder_value
    | _ -> failwith "Missing atomic load instantiation"
  in
  let order, volatile =
    match generics.const_generics with
    | [
     { kind = C.CAdt (Some variant, []); ty = C.TAdt { id; _ } }; { kind = C.CBool volatile; _ };
    ] ->
        let variants =
          match (env.get_nth_type id).kind with
          | C.Enum variants -> variants
          | _ -> failwith "Atomic ordering is not a defined enum"
        in
        let order = (C.VariantId.nth variants variant).variant_name in
        let order =
          match order with
          | "Relaxed" -> "relaxed"
          | "Acquire" -> "acquire"
          | "SeqCst" -> "seqcst"
          | _ -> failwith "Invalid atomic load ordering"
        in
        order, volatile
    | _ -> failwith "Unsupported atomic load ordering arguments"
  in
  let pointer_bytes =
    match
      List.map
        (fun (_, (info : C.target_info)) -> info.target_pointer_size)
        env.crate.target_information
    with
    | size :: rest when List.for_all (( = ) size) rest -> size
    | _ -> failwith "Missing or target-dependent atomic pointer size"
  in
  let supported =
    match output with
    | K.TInt (UInt8 | UInt16 | UInt32 | Int8 | Int16 | Int32 | SizeT | PtrdiffT) | K.TBuf _ -> true
    | K.TInt (UInt64 | Int64) when pointer_bytes >= 8 -> true
    | _ -> false
  in
  match inputs with
  | [ (K.TBuf (element, _) as source) ] when element = output && supported ->
      let builtin = Builtin.atomic_load order volatile in
      let body =
        K.with_type output
          (K.EApp (Builtin.expr_of_builtin_t builtin [ output ], [ K.with_type source (K.EBound 0) ]))
      in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          0,
          0,
          output,
          lid_of_name env decl.item_meta.name,
          [ Krml.Helpers.fresh_binder "source" source ],
          body )
  | _ -> failwith "Unsupported atomic load scalar representation or target alignment"

(** Store a supported monomorphic scalar with its original memory order and volatile qualifier.
    Invalid store orders, unknown instantiations and unsupported target alignments fail explicitly.
*)
let atomic_store_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  if scheme.n <> 0 || scheme.n_cgs <> 0 then
    failwith "Atomic stores require monomorphic type and ordering arguments";
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  let generics =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated binder :: _ -> binder.binder_value
    | _ -> failwith "Missing atomic store instantiation"
  in
  let order, volatile =
    match generics.const_generics with
    | [
     { kind = C.CAdt (Some variant, []); ty = C.TAdt { id; _ } }; { kind = C.CBool volatile; _ };
    ] ->
        let variants =
          match (env.get_nth_type id).kind with
          | C.Enum variants -> variants
          | _ -> failwith "Atomic ordering is not a defined enum"
        in
        let order = (C.VariantId.nth variants variant).variant_name in
        let order =
          match order with
          | "Relaxed" -> "relaxed"
          | "Release" -> "release"
          | "SeqCst" -> "seqcst"
          | _ -> failwith "Invalid atomic store ordering"
        in
        order, volatile
    | _ -> failwith "Unsupported atomic store ordering arguments"
  in
  let pointer_bytes =
    match
      List.map
        (fun (_, (info : C.target_info)) -> info.target_pointer_size)
        env.crate.target_information
    with
    | size :: rest when List.for_all (( = ) size) rest -> size
    | _ -> failwith "Missing or target-dependent atomic pointer size"
  in
  let supported =
    match List.rev inputs with
    | value :: _ ->
        begin match value with
        | K.TInt (UInt8 | UInt16 | UInt32 | Int8 | Int16 | Int32 | SizeT | PtrdiffT) | K.TBuf _ ->
            true
        | K.TInt (UInt64 | Int64) when pointer_bytes >= 8 -> true
        | _ -> false
        end
    | [] -> false
  in
  match inputs with
  | [ (K.TBuf (element, false) as source); value ]
    when element = value && output = K.TUnit && supported ->
      let builtin = Builtin.atomic_store order volatile in
      let body =
        K.with_type output
          (K.EApp
             ( Builtin.expr_of_builtin_t builtin [ value ],
               [ K.with_type source (K.EBound 1); K.with_type value (K.EBound 0) ] ))
      in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          0,
          0,
          output,
          lid_of_name env decl.item_meta.name,
          [
            Krml.Helpers.fresh_binder "destination" source; Krml.Helpers.fresh_binder "value" value;
          ],
          body )
  | _ -> failwith "Unsupported atomic store scalar representation or target alignment"

(** Lower exchange and compare/exchange intrinsics on supported mono scalar storage. Preserve
    observed values, success bits and both Rust memory orders. Rust allows stronger failure orders
    than GCC does; strengthen only the success order to their join for that case. Unsupported
    layouts and malformed intrinsic signatures are rejected rather than treated as plain stores. *)
let atomic_rmw_definition env (decl : C.fun_decl) intrinsic =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  if scheme.n <> 0 || scheme.n_cgs <> 0 then
    failwith "Atomic RMW requires monomorphic arguments";
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  let arguments =
    match List.rev decl.item_meta.name with
    | C.PeInstantiated binder :: _ -> binder.binder_value
    | _ -> failwith "Missing atomic RMW instantiation"
  in
  let order (constant : C.constant_expr) =
    match constant.kind, constant.ty with
    | C.CAdt (Some variant, []), C.TAdt { id; _ } ->
        begin match (env.get_nth_type id).kind with
        | C.Enum variants ->
            begin match (C.VariantId.nth variants variant).variant_name with
            | "Relaxed" -> "relaxed"
            | "Acquire" -> "acquire"
            | "Release" -> "release"
            | "AcqRel" -> "acqrel"
            | "SeqCst" -> "seqcst"
            | _ -> failwith "Unknown atomic RMW ordering"
            end
        | _ -> failwith "Atomic RMW ordering is not a defined enum"
        end
    | _ -> failwith "Atomic RMW requires concrete ordering values"
  in
  let orders = List.map order arguments.const_generics in
  let pointer_bytes =
    match
      List.map
        (fun (_, (target : C.target_info)) -> target.target_pointer_size)
        env.crate.target_information
    with
    | size :: rest when List.for_all (( = ) size) rest -> size
    | _ -> failwith "Missing or target-dependent atomic RMW pointer size"
  in
  let supported = function
    | K.TInt (UInt8 | UInt16 | UInt32 | Int8 | Int16 | Int32 | SizeT | PtrdiffT) | K.TBuf _ -> true
    | K.TInt (UInt64 | Int64) -> pointer_bytes >= 8
    | _ -> false
  in
  let body =
    match intrinsic, orders, inputs with
    | "atomic_xchg", [ order ], [ (K.TBuf (element, false) as pointer); value ]
      when element = value && output = value && supported value ->
        let builtin = Builtin.atomic_exchange order in
        K.with_type output
          (K.EApp
             ( Builtin.expr_of_builtin_t builtin [ value ],
               [ K.with_type pointer (K.EBound 1); K.with_type value (K.EBound 0) ] ))
    | ( ("atomic_cxchg" | "atomic_cxchgweak"),
        [ success; failure ],
        [ (K.TBuf (element, false) as pointer); expected; desired ] )
      when element = expected && expected = desired && supported expected
           && output = K.TTuple [ expected; K.TBool ] ->
        if not (List.mem failure [ "relaxed"; "acquire"; "seqcst" ]) then
          failwith "Invalid compare/exchange failure ordering";
        let success =
          match success, failure with
          | _, "seqcst" -> "seqcst"
          | "relaxed", "acquire" -> "acquire"
          | "release", "acquire" -> "acqrel"
          | _ -> success
        in
        let builtin =
          Builtin.atomic_compare_exchange (intrinsic = "atomic_cxchgweak") success failure
        in
        let expected_binder, observed = Krml.Helpers.mk_binding ~mut:true "observed" expected in
        let success_binder, succeeded = Krml.Helpers.mk_binding ~mut:true "succeeded" K.TBool in
        let address = K.with_type (K.TBuf (expected, false)) (K.EAddrOf observed) in
        let call =
          K.with_type K.TBool
            (K.EApp
               ( Builtin.expr_of_builtin_t builtin [ expected ],
                 [ K.with_type pointer (K.EBound 2); address; K.with_type desired (K.EBound 0) ] ))
        in
        Krml.Helpers.nest
          [
            expected_binder, K.with_type expected K.EAny; success_binder, K.with_type K.TBool K.EAny;
          ]
          output
          (K.with_type output
             (K.ESequence
                [
                  K.with_type K.TUnit (K.EAssign (observed, K.with_type expected (K.EBound 1)));
                  K.with_type K.TUnit (K.EAssign (succeeded, call));
                  K.with_type output (K.ETuple [ observed; succeeded ]);
                ]))
    | _ -> failwith "Unsupported atomic RMW signature or target alignment"
  in
  K.DFunction
    ( None,
      flags_of_meta decl.item_meta,
      0,
      0,
      output,
      lid_of_name env decl.item_meta.name,
      List.mapi (fun i ty -> Krml.Helpers.fresh_binder ("argument" ^ string_of_int i) ty) inputs,
      body )

(** Identify standard panic entry points that may survive Charon's reconstruction pass. This does
    not classify arbitrary diverging functions as panics or replace the program's panic handler. *)
let is_panic_entry env (decl : C.fun_decl) =
  match decl.item_meta.lang_item with
  | Some
      ( RustcLangItemPanic
      | RustcLangItemPanicFmt
      | RustcLangItemPanicDisplay
      | RustcLangItemPanicNounwind ) -> true
  | _ ->
      Charon.NameMatcher.match_name env.name_ctx RustNames.config
        (Charon.NameMatcher.parse_pattern "core::panicking::panic_nounwind_fmt")
        (pure_c_name decl.item_meta.name)

(** Retain a callable definition for a standard panic entry using the same terminating policy as
    LLBC Panic statements. Arguments are evaluated by callers, including argument side effects; Rust
    unwinding, custom formatting and backtraces are not provided by this backend policy. *)
let panic_entry_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  K.DFunction
    ( None,
      flags_of_meta decl.item_meta,
      scheme.n_cgs,
      scheme.n,
      output,
      lid_of_name env decl.item_meta.name,
      List.map (Krml.Helpers.fresh_binder "argument") inputs,
      K.with_type output (K.EAbort (None, Some "panic!")) )

(** Match Result::expect independently of the final monomorphization suffix. *)
let is_result_expect env (decl : C.fun_decl) =
  Charon.NameMatcher.match_name env.name_ctx RustNames.config
    (Charon.NameMatcher.parse_pattern "core::result::{core::result::Result<@T, @E>}::expect")
    (pure_c_name decl.item_meta.name)

(** Extract Ok from the declaration's actual Result representation, retaining its message argument.
    Err terminates like the existing unwrap builtin; unwinding and Debug formatting are not
    implemented by this backend. Unknown signature shapes fail rather than guess. *)
let result_expect_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match inputs with
  | [ result; message ] when message = Builtin.str_t ~const:true ->
      let payload = Krml.Helpers.fresh_binder "value" output in
      let body =
        K.with_type output
          (K.EMatch
             ( Unchecked,
               K.with_type result (K.EBound 1),
               [
                 ( [ payload ],
                   K.with_type result (K.PCons ("Ok", [ K.with_type output (K.PBound 0) ])),
                   K.with_type output (K.EBound 0) );
                 ( [],
                   K.with_type result K.PWild,
                   K.with_type output (K.EAbort (Some output, Some "expect not Ok")) );
               ] ))
      in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          scheme.n_cgs,
          scheme.n,
          output,
          lid_of_name env decl.item_meta.name,
          List.map (Krml.Helpers.fresh_binder "argument") inputs,
          body )
  | _ -> failwith "Unsupported Result::expect signature"

(** Identify borrowing-only CString methods, never constructors or ownership transfers. *)
let cstring_borrow_operation env (decl : C.fun_decl) =
  let matches pattern =
    Charon.NameMatcher.match_name env.name_ctx RustNames.config
      (Charon.NameMatcher.parse_pattern pattern)
      (pure_c_name decl.item_meta.name)
  in
  match
    List.find_opt
      (fun name -> matches ("alloc::ffi::c_str::{alloc::ffi::c_str::CString}::" ^ name))
      [ "as_bytes"; "as_bytes_with_nul"; "as_c_str" ]
  with
  | Some name -> Some name
  | None ->
      if
        matches "alloc::ffi::c_str::{core::ops::deref::Deref<alloc::ffi::c_str::CString>}::deref"
        || matches
             "alloc::ffi::c_str::{core::ops::deref::Deref<alloc::ffi::c_str::CString, \
              core::ffi::c_str::CStr>}::deref"
      then
        Some "as_c_str"
      else
        None

(** Borrow the existing boxed byte slice of a CString. Byte views exclude the terminating NUL only
    for as_bytes; CStr references retain its metadata. Validate the extracted wrapper shape and
    preserve the backing pointer, without copying, allocating, or inventing a CStr layout. *)
let cstring_borrow_definition env (decl : C.fun_decl) operation =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match decl.signature.inputs, inputs, output with
  | ( [ C.TRef (_, C.TAdt { id; generics; _ }, _) ],
      [ (K.TBuf (wrapper, _) as input) ],
      K.TApp (dst, [ element; K.TInt SizeT ]) )
    when is_dst_ref dst ->
      let field =
        match (env.get_nth_type id).kind with
        | C.Struct [ field ] -> field
        | _ -> failwith "Unsupported CString storage wrapper"
      in
      let field_ty =
        C.tsubst
          (List.map (fun (constant : C.constant_expr) -> constant.kind) generics.const_generics)
          generics.types field.field_ty
      in
      let storage_type = typ_of_ty env field_ty in
      let storage_dst =
        match storage_type with
        | K.TApp (lid, [ K.TInt UInt8; K.TInt SizeT ]) when is_dst_ref lid -> lid
        | _ -> failwith "CString storage is not an extracted boxed byte slice"
      in
      let receiver = K.with_type input (K.EBound 0) in
      let value = Krml.Helpers.mk_deref ~const:true wrapper receiver.node in
      let storage = K.with_type storage_type (K.EField (value, struct_field_name 0 field)) in
      let data_type = K.TBuf (K.TInt UInt8, storage_dst = Builtin.dst_ref_shared) in
      let data = K.with_type data_type (K.EField (storage, "ptr")) in
      let pointer_type = K.TBuf (element, dst = Builtin.dst_ref_shared) in
      let data = K.with_type pointer_type (K.ECast (data, pointer_type)) in
      let length = K.with_type (K.TInt SizeT) (K.EField (storage, "meta")) in
      let view length = K.with_type output (K.EFlat [ Some "ptr", data; Some "meta", length ]) in
      let body =
        if operation <> "as_bytes" then
          view length
        else
          K.with_type output
            (K.EIfThenElse
               ( K.with_type K.TBool
                   (K.EApp
                      (Krml.Helpers.mk_op Eq (K.TInt SizeT), [ length; Krml.Helpers.zero_usize ])),
                 K.with_type output (K.EAbort (Some output, Some "invalid CString storage")),
                 view
                   (K.with_type (K.TInt SizeT)
                      (K.EApp
                         ( Krml.Helpers.mk_op Sub (K.TInt SizeT),
                           [ length; K.with_type (K.TInt SizeT) (K.EConstant (SizeT, "1")) ] ))) ))
      in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          scheme.n_cgs,
          scheme.n,
          output,
          lid_of_name env decl.item_meta.name,
          [ Krml.Helpers.fresh_binder "self" input ],
          body )
  | _ -> failwith "Unsupported CString borrow signature"

(** Implement only the opaque standard CString Drop method. Rust clears the first byte before field
    destruction; the separate Box drop glue remains responsible for freeing storage. Require the
    extracted single boxed-byte-slice field and reject invalid empty storage. *)
let cstring_destructor env (decl : C.fun_decl) =
  let is_drop =
    match decl.body, decl.src with
    | C.OpaqueBody, C.TraitImplFun (_, trait_ref, item_id, _) ->
        let trait_decl = env.get_nth_trait_decl trait_ref.id in
        pure_lid_of_name env (pure_c_name trait_decl.item_meta.name)
        = ([ "core"; "ops"; "drop" ], "Drop")
        && Charon.GAstUtils.get_method_name env.crate trait_ref.id item_id = "drop"
    | _ -> false
  in
  if not is_drop then
    None
  else
    match
      decl.signature.inputs
    with
    | [ C.TRef (_, C.TAdt reference, C.RMut) ]
      when Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
             (Charon.NameMatcher.mk_empty_maps ())
             (Charon.NameMatcher.parse_pattern "alloc::ffi::c_str::CString")
             reference.id reference.builtin reference.generics ->
        let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
        let output, inputs = Krml.Helpers.flatten_arrow signature in
        begin match inputs, (env.get_nth_type reference.id).kind with
        | [ (K.TBuf (wrapper, false) as input) ], C.Struct [ field ]
          when output = K.TUnit && scheme.n = 0 && scheme.n_cgs = 0 ->
            let field_ty =
              C.tsubst
                (List.map
                   (fun (constant : C.constant_expr) -> constant.kind)
                   reference.generics.const_generics)
                reference.generics.types field.field_ty
            in
            let storage_type = typ_of_ty env field_ty in
            begin match storage_type with
            | K.TApp (dst, [ K.TInt UInt8; K.TInt SizeT ]) when dst = Builtin.dst_ref_mut ->
                let receiver = K.with_type input (K.EBound 0) in
                let value = Krml.Helpers.mk_deref wrapper receiver.node in
                let storage =
                  K.with_type storage_type (K.EField (value, struct_field_name 0 field))
                in
                let pointer =
                  K.with_type (K.TBuf (K.TInt UInt8, false)) (K.EField (storage, "ptr"))
                in
                let length = K.with_type (K.TInt SizeT) (K.EField (storage, "meta")) in
                let empty =
                  K.with_type K.TBool
                    (K.EApp
                       (Krml.Helpers.mk_op Eq (K.TInt SizeT), [ length; Krml.Helpers.zero_usize ]))
                in
                let first =
                  K.with_type (K.TInt UInt8) (K.EBufRead (pointer, Krml.Helpers.zero_usize))
                in
                let clear =
                  K.with_type K.TUnit
                    (K.EAssign (first, K.with_type (K.TInt UInt8) (K.EConstant (UInt8, "0"))))
                in
                let body =
                  K.with_type K.TUnit
                    (K.EIfThenElse
                       ( empty,
                         K.with_type K.TUnit
                           (K.EAbort (Some K.TUnit, Some "invalid empty CString storage")),
                         clear ))
                in
                Some
                  (K.DFunction
                     ( None,
                       flags_of_meta decl.item_meta,
                       0,
                       0,
                       K.TUnit,
                       lid_of_name env decl.item_meta.name,
                       [ Krml.Helpers.fresh_binder "self" input ],
                       body ))
            | _ -> failwith "CString Drop requires an extracted mutable boxed byte slice"
            end
        | _ -> failwith "Unsupported CString Drop signature or storage wrapper"
        end
    | _ -> None

(** Use Rust's conservative fallback for the nondeterministic optimization query. Its argument
    remains an ordinary evaluated function argument; correctness cannot depend on a true result. *)
let statically_known_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match inputs, output with
  | [ input ], K.TBool ->
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          scheme.n_cgs,
          scheme.n,
          output,
          lid_of_name env decl.item_meta.name,
          [ Krml.Helpers.fresh_binder "argument" input ],
          Krml.Helpers.efalse )
  | _ -> failwith "Unsupported is_val_statically_known signature"

(** Express usize::repeat_u16 as a pure constant-expression multiplication. The repeated word is x *
    (usize::MAX / u16::MAX), so all u16 inputs are exact, without overflow or host byte-order
    assumptions. Reject unsupported or conflicting target widths rather than use the host width. *)
let repeat_u16_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  let sizes =
    List.sort_uniq compare
      (List.map
         (fun (_, (target : C.target_info)) -> target.target_pointer_size)
         env.crate.target_information)
  in
  match inputs, output, sizes with
  | [ K.TInt UInt16 ], K.TInt SizeT, [ ((2 | 4 | 8) as bytes) ]
    when scheme.n = 0 && scheme.n_cgs = 0 ->
      let bits = 8 * bytes in
      let factor = Z.(div (pred (shift_left one bits)) (of_int 65535)) in
      let argument = K.with_type (K.TInt UInt16) (K.EBound 0) in
      let value = K.with_type output (K.ECast (argument, output)) in
      let factor = K.with_type output (K.EConstant (SizeT, Z.to_string factor)) in
      let body = K.with_type output (K.EApp (Krml.Helpers.mk_op Mult output, [ value; factor ])) in
      K.DFunction
        ( None,
          flags_of_meta decl.item_meta,
          0,
          0,
          output,
          lid_of_name env decl.item_meta.name,
          [ Krml.Helpers.fresh_binder "value" (K.TInt UInt16) ],
          body )
  | _ -> failwith "Unsupported usize::repeat_u16 signature or target width"

(** Compare TypeId storage using the backend's structural comparison. Identity objects are keyed by
    the complete Rust type; comparisons must not use the erased pointee layout. *)
let type_id_equality_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match decl.signature.inputs, inputs with
  | [ C.TAdt left; C.TAdt right ], [ input; other ]
    when left = right && input = other && output = K.TBool && scheme.n = 0 && scheme.n_cgs = 0
         && (env.get_nth_type left.id).item_meta.lang_item = Some C.RustcLangItemTypeId ->
      let field, element, count =
        match (env.get_nth_type left.id).kind with
        | C.Struct [ field ] ->
            begin match field.field_ty with
            | C.TArray ((C.TRawPtr _ as element), { kind = C.CInteger count; _ }, _) ->
                field, typ_of_ty env element, Z.to_int (Charon.Scalars.get_val count)
            | _ -> failwith "TypeId equality requires its raw-pointer array field"
            end
        | _ -> failwith "TypeId equality requires its extracted single-field struct"
      in
      if count <= 0 || count > 16 then
        failwith "Unsupported TypeId comparison storage size";
      let array argument =
        let wrapper =
          K.with_type (typ_of_ty env field.field_ty)
            (K.EField (K.with_type input (K.EBound argument), struct_field_name 0 field))
        in
        K.with_type (K.TArray (element, (SizeT, string_of_int count))) (K.EField (wrapper, "data"))
      in
      let compare index =
        let at argument =
          K.with_type element
            (K.EBufRead
               ( array argument,
                 K.with_type (K.TInt SizeT) (K.EConstant (SizeT, string_of_int index)) ))
        in
        let comparison =
          K.with_type
            (Krml.Helpers.fold_arrow [ element; element ] K.TBool)
            (K.EPolyComp (Krml.Constant.PEq, element))
        in
        K.with_type K.TBool (K.EApp (comparison, [ at 1; at 0 ]))
      in
      let body =
        List.fold_left
          (fun combined index -> mk_op_app Krml.Constant.And combined [ compare index ])
          Krml.Helpers.etrue (List.init count Fun.id)
      in
      K.DFunction
        ( None,
          [ Private ],
          0,
          0,
          K.TBool,
          lid_of_name env decl.item_meta.name,
          [ Krml.Helpers.fresh_binder "left" input; Krml.Helpers.fresh_binder "right" input ],
          body )
  | _ -> failwith "Unsupported type_id_eq intrinsic signature"

(** Connect Rust's native Global deallocation boundary to the same host hook as Box and Vec. The
    caller owns a nonzero allocation and has already destroyed its contents. Accept only the closed
    compiler shim ABI and extracted NonNull byte-pointer storage; never guess an aggregate
    representation or a custom allocator method from a mangled linker symbol. *)
let global_deallocator_definition env (decl : C.fun_decl) =
  let scheme, signature = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
  let output, inputs = Krml.Helpers.flatten_arrow signature in
  match decl.signature.inputs, inputs, output with
  | [ pointer_type; _; _ ], [ input; K.TInt SizeT; alignment ], K.TUnit
    when scheme.n = 0 && scheme.n_cgs = 0 ->
      let pointer = K.with_type input (K.EBound 2) in
      let rec byte_pointer ty value =
        match ty with
        | C.TRawPtr (C.TScalar (C.TInteger (Unsigned U8)), _) -> value
        | C.TPattern (inner, _) -> byte_pointer inner value
        | _ -> failwith "Global deallocator requires a thin byte pointer"
      in
      let pointer =
        match pointer_type with
        | C.TRawPtr _ -> byte_pointer pointer_type pointer
        | C.TAdt reference
          when Charon.NameMatcher.match_pattern_with_type_decl_id env.name_ctx RustNames.config
                 (Charon.NameMatcher.mk_empty_maps ())
                 (Charon.NameMatcher.parse_pattern "core::ptr::non_null::NonNull<@>")
                 reference.id reference.builtin reference.generics ->
            let args = Charon.Substitute.type_decl_ref_generics env.crate.type_decls reference in
            begin match (env.get_nth_type reference.id).kind with
            | C.Struct [ field ] ->
                let field_type =
                  C.tsubst
                    (List.map (fun (c : C.constant_expr) -> c.kind) args.const_generics)
                    args.types field.field_ty
                in
                byte_pointer field_type
                  (K.with_type (typ_of_ty env field_type)
                     (K.EField (pointer, struct_field_name 0 field)))
            | _ -> failwith "Global deallocator requires an extracted NonNull pointer field"
            end
        | _ -> failwith "Unsupported Global deallocator pointer representation"
      in
      let byte = K.TInt UInt8 in
      let pointer = K.with_type (K.TBuf (byte, false)) (K.ECast (pointer, K.TBuf (byte, false))) in
      let body =
        K.with_type K.TUnit
          (K.EApp
             ( Builtin.expr_of_builtin_t Builtin.free_storage [ byte ],
               [ pointer; Krml.Helpers.etrue ] ))
      in
      K.DFunction
        ( None,
          [ Private ],
          0,
          0,
          output,
          lid_of_name env decl.item_meta.name,
          [
            Krml.Helpers.fresh_binder "pointer" input;
            Krml.Helpers.fresh_binder "size" (K.TInt SizeT);
            Krml.Helpers.fresh_binder "alignment" alignment;
          ],
          body )
  | _ -> failwith "Unsupported native Global deallocator signature"

let decl_of_id (env : env) (id : C.item_id) : K.decl option =
  match id with
  | IdFun id
    when match (env.get_nth_function id).body with
         | C.IntrinsicBody ("type_id_eq", _) -> true
         | _ -> false -> Some (type_id_equality_definition env (env.get_nth_function id))
  | IdFun id
    when let decl = env.get_nth_function id in
         (not decl.item_meta.is_local) && decl.signature.abi = C.AbiRust
         && pure_lid_of_name env (pure_c_name decl.item_meta.name)
            = ([ "alloc"; "alloc" ], "__rust_dealloc")
         && begin match decl.body with
         | C.ExternBody _ -> true
         | _ -> false
         end -> Some (global_deallocator_definition env (env.get_nth_function id))
  | IdFun id when Option.is_some (cstring_destructor env (env.get_nth_function id)) ->
      cstring_destructor env (env.get_nth_function id)
  | IdFun id when Option.is_some (boxed_slice_destructor env (env.get_nth_function id)) ->
      boxed_slice_destructor env (env.get_nth_function id)
  | IdFun id when Option.is_some (boxed_dyn_destructor env (env.get_nth_function id)) ->
      boxed_dyn_destructor env (env.get_nth_function id)
  | IdFun id when Option.is_some (boxed_sized_destructor env (env.get_nth_function id)) ->
      boxed_sized_destructor env (env.get_nth_function id)
  | IdFun id when Option.is_some (vector_destructor_operation env (env.get_nth_function id)) ->
      let declaration = env.get_nth_function id in
      Some
        (vector_destructor_definition env declaration
           (Option.get (vector_destructor_operation env declaration)))
  | IdFun id
    when Charon.NameMatcher.match_name env.name_ctx RustNames.config
           (Charon.NameMatcher.parse_pattern "core::num::_::repeat_u16")
           (pure_c_name (env.get_nth_function id).item_meta.name) ->
      Some (repeat_u16_definition env (env.get_nth_function id))
  | IdFun id
    when begin match (env.get_nth_function id).body with
         | C.IntrinsicBody ("is_val_statically_known", _) -> true
         | _ -> false
         end -> Some (statically_known_definition env (env.get_nth_function id))
  | IdType id when RustNames.is_m128i env id -> None
  | IdFun id
    when begin match (env.get_nth_function id).body with
         | C.IntrinsicBody (("atomic_xchg" | "atomic_cxchg" | "atomic_cxchgweak"), _) -> true
         | _ -> false
         end ->
      let decl = env.get_nth_function id in
      let intrinsic =
        match decl.body with
        | C.IntrinsicBody (name, _) -> name
        | _ -> assert false
      in
      Some (atomic_rmw_definition env decl intrinsic)
  | IdFun id when is_assert_failed env (env.get_nth_function id).item_meta.name -> None
  | IdFun id
    when match (env.get_nth_function id).body with
         | C.IntrinsicBody ("atomic_store", _) -> true
         | _ -> false -> Some (atomic_store_definition env (env.get_nth_function id))
  | IdFun id when is_panic_entry env (env.get_nth_function id) ->
      Some (panic_entry_definition env (env.get_nth_function id))
  | IdFun id when is_result_expect env (env.get_nth_function id) ->
      Some (result_expect_definition env (env.get_nth_function id))
  | IdFun id when Option.is_some (cstring_borrow_operation env (env.get_nth_function id)) ->
      let decl = env.get_nth_function id in
      Some (cstring_borrow_definition env decl (Option.get (cstring_borrow_operation env decl)))
  | IdFun id when is_slice_constructor (env.get_nth_function id) ->
      Some (slice_constructor_definition env (env.get_nth_function id))
  | IdFun id when Option.is_some (vector_operation env (env.get_nth_function id)) ->
      let decl = env.get_nth_function id in
      let operation = Option.get (vector_operation env decl) in
      Some (vector_definition env decl operation)
  | IdFun id when is_box_pointer_conversion env (env.get_nth_function id) ->
      Some (box_pointer_conversion env (env.get_nth_function id))
  | IdFun id when is_box_uninit env (env.get_nth_function id) ->
      Some (box_uninit_definition env (env.get_nth_function id))
  | IdFun id
    when match (env.get_nth_function id).body with
         | C.IntrinsicBody ("atomic_load", _) -> true
         | _ -> false -> Some (atomic_load_definition env (env.get_nth_function id))
  | IdType id
    when match (env.get_nth_type id).src with
         | BuiltinType _ -> true
         | _ -> false -> None
  | IdType id -> begin
      let decl = env.get_nth_type id in
      let { C.item_meta; def_id; kind; generics = { types = type_params; const_generics; _ }; _ } =
        decl
      in
      let name = item_meta.name in
      L.log "AstOfLlbc" "Visiting type: %s\n%s" (string_of_name env name)
        (Charon.Print.type_decl_to_string env.format_env decl);

      assert (def_id = id);
      let name = lid_of_name env name in
      let env = push_cg_binders env const_generics in
      let env = push_type_binders env type_params in

      match kind with
      | Opaque
        when item_meta.is_extern
             || List.exists
                  (fun pattern ->
                    Charon.NameMatcher.match_name env.name_ctx RustNames.config
                      (Charon.NameMatcher.parse_pattern pattern)
                      item_meta.name)
                  !Options.forward_types ->
          (* Incomplete C structs preserve opaque pointer identity without inventing a layout.
             By-value uses still require a real definition and must fail C compilation. *)
          Some
            (K.DType
               ( name,
                 [],
                 List.length const_generics,
                 List.length type_params,
                 Forward Krml.Common.FStruct ))
      | Opaque | TDeclError _ -> None
      | Union fields ->
          (* Retain overlapping storage: a Rust union must remain a C union. *)
          let fields =
            List.mapi
              (fun i ({ C.field_ty; _ } as field) ->
                struct_field_name i field, typ_of_ty env field_ty)
              fields
          in
          Some
            (K.DType (name, [], List.length const_generics, List.length type_params, Union fields))
      | Struct fields ->
          let fields =
            List.mapi
              (fun i ({ C.field_ty; _ } as field) ->
                Some (struct_field_name i field), (typ_of_ty env field_ty, true))
              fields
          in
          Some
            (K.DType (name, [], List.length const_generics, List.length type_params, Flat fields))
      | Enum branches when List.for_all (fun v -> v.C.fields = []) branches ->
          let has_custom_constants =
            let rec has_custom_constants i = function
              | { C.discriminant; _ } :: bs ->
                  Charon.Scalars.get_val discriminant <> Z.of_int i
                  || has_custom_constants (i + 1) bs
              | _ -> false
            in
            has_custom_constants 0 branches
          in

          let cases =
            List.map
              (fun ({ C.variant_name; discriminant; _ } : C.variant) ->
                let v =
                  if has_custom_constants then
                    Some (Charon.Scalars.get_val discriminant)
                  else
                    None
                in
                mk_enum_case name variant_name, v)
              branches
          in
          Some (K.DType (name, [], List.length const_generics, List.length type_params, Enum cases))
      | Enum branches ->
          let branches =
            List.map
              (fun ({ C.variant_name; fields; _ } : C.variant) ->
                ( variant_name,
                  List.mapi
                    (fun i ({ C.field_ty; _ } as field) ->
                      variant_field_name i field, (typ_of_ty env field_ty, true))
                    fields ))
              branches
          in
          Some
            (K.DType
               (name, [], List.length const_generics, List.length type_params, Variant branches))
      | Alias ty ->
          Some
            (K.DType
               ( name,
                 [],
                 List.length const_generics,
                 List.length type_params,
                 Abbrev (typ_of_ty env ty) ))
    end
  | IdFun id -> (
      let decl = try Some (env.get_nth_function id) with Not_found -> None in
      match decl with
      | None -> None
      | Some decl -> (
          let { C.def_id; generics; signature; body; item_meta; src; _ } = decl in
          let env = { env with generic_params = generics } in
          L.log "AstOfLlbc" "Visiting %sfunction: %s\n%s"
            (match body with
            | StructuredBody _ -> ""
            | _ -> "opaque ")
            (string_of_name env item_meta.name)
            (Charon.Print.fun_decl_to_string env.format_env "  " "  " decl);

          assert (def_id = id);
          let name = lid_of_name env item_meta.name in
          match body, src with
          | ( ( OpaqueBody
              | ExternBody _
              | IntrinsicBody _
              | TargetDispatchBody _
              | MissingBody
              | ErrorBody _
              | UnstructuredBody _ ),
              _ ) ->
              (* Opaque function *)
              begin match partial_eq_forwarder env decl with
              | Some decl -> Some decl
              | None ->
                  let { K.n_cgs; n }, t = typ_of_signature env (C.bound_fun_sig_of_decl decl) in
                  let flags =
                    match body with
                    | ExternBody symbol ->
                        if signature.is_variadic then begin
                          if
                            signature.abi <> C.AbiC || signature.inputs = [] || n_cgs <> 0 || n <> 0
                          then
                            failwith
                              "Variadic externals require a concrete C ABI and fixed arguments";
                          [ Krml.Common.CLinkName symbol; Krml.Common.CVariadic ]
                        end
                        else
                          [ Krml.Common.CLinkName symbol ]
                    | _ -> []
                  in
                  Some (K.DExternal (None, flags, n_cgs, n, name, t, []))
              end
          | StructuredBody { locals; body; _ }, _ ->
              if is_global_initializer src then
                None
              else
                let env = push_cg_binders env generics.const_generics in
                let env = push_type_binders env generics.types in

                L.log "AstOfLlbc" "ty of locals: %s"
                  (String.concat " ++ "
                     (List.map
                        (fun (local : C.local) ->
                          Charon.Print.ty_to_string env.format_env local.local_ty)
                        locals.locals));
                L.log "AstOfLlbc" "ty of inputs: %s"
                  (String.concat " ++ "
                     (List.map
                        (fun t -> Charon.Print.ty_to_string env.format_env t)
                        signature.C.inputs));

                (* `locals` contains, in order: special return variable; function arguments;
                   local variables *)
                let args, locals = Krml.KList.split (locals.arg_count + 1) locals.locals in
                let return_var = List.hd args in
                let args = List.tl args in

                let return_type = typ_of_ty env return_var.local_ty in

                (* Note: Rust allows zero-argument functions but the krml internal
                   representation wants a unit there. This is aligned with typ_of_signature. *)
                let args =
                  let t_unit = C.mk_unit_ty in
                  let v_unit =
                    {
                      C.index = Charon.Expressions.LocalId.of_int max_int;
                      name = None;
                      local_ty = t_unit;
                      span = decl.item_meta.span;
                      drop_flag_for = None;
                    }
                  in
                  if args = [] then
                    [ v_unit ]
                  else
                    args
                in

                (* At this stage, env has:
                   cg_binders = <<all cg binders>>
                   type_binders = <<all type binders>>
                   binders = <<all cg binders>>
                *)
                let clause_binders = mk_clause_binders_and_args env generics.trait_clauses in
                debug_trait_clause_mapping env clause_binders;
                (* Now we turn it into:
                   binders = <<all cg binders>> ++ <<all clause binders>> ++ <<regular function args>>
                *)
                let env = push_clause_binders env clause_binders in
                let env = push_binders env args in

                let arg_binders =
                  List.map
                    (fun (arg : C.const_generic_param) ->
                      Krml.Helpers.fresh_binder ~mut:true arg.name (typ_of_ty env arg.ty))
                    generics.const_generics
                  @ List.map
                      (function
                        | TraitClauseMethod { pretty_name; _ }, t
                        | TraitClauseConstant { pretty_name; _ }, t ->
                            Krml.Helpers.fresh_binder pretty_name t
                        | _ -> assert false)
                      clause_binders
                  @ List.map
                      (fun (arg : C.local) ->
                        let name = Option.value ~default:"_" arg.name in
                        Krml.Helpers.fresh_binder ~mut:true name (typ_of_ty env arg.local_ty))
                      args
                in

                L.log "AstOfLlbc" "type of binders: %a" ptyps
                  (List.map (fun o -> o.K.typ) arg_binders);
                let body =
                  with_locals env return_type (return_var :: locals) (fun env ->
                      expression_of_block env return_var.index body)
                in
                let flags =
                  match item_meta.attr_info.inline with
                  | Some Hint -> [ Krml.Common.Inline ]
                  | Some Always -> [ Krml.Common.MustInline ]
                  | Some Never -> [ Krml.Common.NoInline ]
                  | _ -> []
                in
                (* This is kind of a hack here: we indicate that this function is intended to be
                   specialized, at monomorphization-time (which happens quite early on), on the cg
                   binders but also on the clause binders... This is ok because even though the
                   clause binders are not in env.cg_binders, well, types don't refer to clause
                   binders, so we won't have translation errors. *)
                let n_cg = List.length generics.const_generics in
                let n = List.length generics.types in
                if
                  item_meta.started_from && item_meta.attr_info.public && src = C.NormalFun
                  && n_cg = 0 && n = 0
                  &&
                  match Hashtbl.find_opt lid_full_generic name with
                  | Some (_, [], [], []) -> true
                  | _ -> false
                then
                  public_function_roots := Krml.Idents.LidSet.add name !public_function_roots;
                Some
                  (K.DFunction
                     ( None,
                       flags @ flags_of_meta item_meta,
                       n_cg,
                       n,
                       return_type,
                       name,
                       arg_binders,
                       body ))))
  | IdGlobal id when Option.is_some (extern_symbol_constant (env.get_nth_global id).value) ->
      (* No object exists at the Rust declaration's nominal Option type. Rebuild its value from
         the optional native function address at each read, rather than loading function bytes. *)
      ignore (expression_of_typed_constant env (env.get_nth_global id).value);
      None
  | IdGlobal id when Option.is_none (Charon.GAstUtils.init_fun_id_of_global (env.get_nth_global id))
    ->
      (* Evaluated globals retain the storage mutability of their original declaration. *)
      let global = env.get_nth_global id in
      let body = expression_of_global_constant env id in
      let flags =
        thread_local_flags global @ [ Krml.Common.Private ]
        @ (if global_needs_writable_storage env global then
             []
           else
             [ Krml.Common.Const "" ])
        @
        match global.global_kind with
        | (NamedConst | AnonConst) when not (is_aggregate_constant global.value) ->
            [ Krml.Common.Macro ]
        | _ -> []
      in
      Some (K.DGlobal (flags, lid_of_name env global.item_meta.name, 0, body.typ, body))
  | IdGlobal id ->
      let global = env.get_nth_global id in
      let { C.item_meta; ty; def_id; _ } = global in
      let name = item_meta.name in
      let def = env.get_nth_global def_id in
      L.log "AstOfLlbc" "Visiting global: %s\n%s" (string_of_name env name)
        (Charon.Print.global_decl_to_string env.format_env "  " "  " def);
      let ty = typ_of_ty env ty in
      let flags =
        thread_local_flags global
        @ (if global_needs_writable_storage env global then
             []
           else
             [ Krml.Common.Const "" ])
        @
        match global.global_kind with
        | NamedConst | AnonConst ->
            (* This is trickier: const can be evaluated at compile-time, so in theory, we could just
               emit a macro, except (!) in C, arrays need to be top-level declarations (not macros)
               because even with compound literals, you can't do `((int[1]){0})[0]` in expression
               position.

               We can't use the test "is_bufcreate" because the expression might only be a bufcreate
               *after* simplification, so we rely on the type here. *)
            if Krml.Helpers.is_array ty then
              []
            else
              [ Macro ]
        | Static _ | VTableGlobal ->
            (* This one needs to have an address, so definitely not emitting it as a macro. *)
            []
      in
      let fn_id = Option.get (Charon.GAstUtils.init_fun_id_of_global global) in
      let body = env.get_nth_function fn_id in
      L.log "AstOfLlbc" "Corresponding body:%s"
        (Charon.Print.fun_decl_to_string env.format_env "  " "  " body);
      begin match body.body with
      | StructuredBody body ->
          let ret_var = List.hd body.locals.locals in
          let body =
            with_locals env ty body.locals.locals (fun env ->
                expression_of_block env ret_var.index body.body)
          in
          Some (K.DGlobal (flags, lid_of_name env name, 0, ty, body))
      | _ ->
          Some (K.DExternal (None, thread_local_flags global, 0, 0, lid_of_name env name, ty, []))
      end
  | IdTraitDecl _ | IdTraitImpl _ -> None

let name_of_id env (id : C.item_id) =
  match id with
  | IdType id -> (env.get_nth_type id).item_meta.name
  | IdFun id -> (env.get_nth_function id).item_meta.name
  | IdGlobal id -> (env.get_nth_global id).item_meta.name
  | _ -> failwith "unsupported"

let known_failures =
  List.map Charon.NameMatcher.parse_pattern
    [
      (* Failure("TODO: TraitTypes Self::Output") *)
      "core::array::{core::ops::index::Index<[@T; @N], @I, @C>}::index";
      (* Failure("TODO: TraitTypes parent(Self)::TraitClause@0::Output") *)
      "core::array::{core::ops::index::IndexMut<[@T; @N], @I, @C>}::index_mut";
      (* Failure("TODO: TraitTypes core::marker::DiscriminantKind<T@0>::Discriminant") *)
      "core::intrinsics::discriminant_value";
      (* Failure("TODO: TraitTypes Self::Output") *)
      "core::slice::index::{core::ops::index::Index<[@T], @I, @C>}::index";
      (* Failure("TODO: TraitTypes Self::Output") *)
      "core::slice::index::{core::ops::index::IndexMut<[@T], @I, @C>}::index_mut";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::Range<usize>, [@T], \
       [@T]>}::get_unchecked";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::Range<usize>, [@T], \
       [@T]>}::get_unchecked_mut";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::RangeFrom<usize>, \
       [@T], [@T]>}::get_unchecked";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::RangeFrom<usize>, \
       [@T], [@T]>}::get_unchecked_mut";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::RangeTo<usize>, [@T], \
       [@T]>}::get_unchecked";
      (* File "lib/AstOfLlbc.ml", line 389, characters 6-12: Assertion failed *)
      "core::slice::index::{core::slice::index::SliceIndex<core::ops::range::RangeTo<usize>, [@T], \
       [@T]>}::get_unchecked_mut";
      (* Failure("TODO: TraitTypes core::marker::DiscriminantKind<T@0>::Discriminant") *)
      "issue_123::{core::cmp::PartialEq<issue_123::E2, issue_123::E2>}::eq";
      (* Failure("Can't handle arbitrary closures") *)
      "mismatch::{mismatch::MlKemKeyPairUnpacked<@Vector, @K>}::default";
    ]

let replacements =
  List.map
    (fun (p, d) -> Charon.NameMatcher.parse_pattern p, d)
    [
      "core::result::{core::result::Result<@T, @E>}::unwrap", Builtin.unwrap;
      "core::slice::{[@T]}::swap", Builtin.slice_swap;
      "alloc::vec::{alloc::vec::Vec<@T>}::try_with_capacity", Builtin.try_with_capacity;
      "core::ptr::null_mut", Builtin.null_mut;
    ]

(* Catch-all error handler (last resort) *)
let decl_of_id env decl =
  match
    List.find_map
      (fun (p, d) ->
        match
          Charon.NameMatcher.match_name env.name_ctx RustNames.config p (name_of_id env decl)
        with
        | true -> Some d
        | false -> None
        | exception _ -> None)
      replacements
  with
  | Some d ->
      let lid = lid_of_name env (name_of_id env decl) in
      L.log "AstOfLlbc" "Found replacement for %a" plid lid;
      Some (d lid)
  | None -> (
      try decl_of_id env decl
      with e ->
        let backtrace = Printexc.get_backtrace () in
        let name = try Some (name_of_id env decl) with _ -> None in
        let matches p =
          match name with
          | None -> false
          | Some name -> (
              try Charon.NameMatcher.match_name env.name_ctx RustNames.config p name
              with _ -> false)
        in
        if not (List.exists matches known_failures) then begin
          Printf.eprintf "ERROR translating %s: %s\n%s"
            (match name with
            | Some name -> diagnostic_name env name
            | None -> "<missing declaration metadata>")
            (Printexc.to_string e) backtrace;
          if not !Options.keep_going then
            exit 255
          else
            None
        end
        else
          None)

let flatten_declarations (d : C.declaration_group list) : C.item_id list =
  List.flatten (List.map declaration_group_to_list d)

let decls_of_declarations (env : env) (d : C.item_id list) : K.decl list =
  incr seen;
  L.log "Progress" "%s: %d/%d" env.crate_name !seen !total;
  Krml.KList.filter_some @@ List.map (decl_of_id env) d

(*
let impl_obligation (ob: decl_obligation) : K.decl =
    match ob with ObliArray (lid, t_array) ->
      L.log "AstOfLlbc" "append new decl of struct: %a" plid lid;
      K.DType (lid, [], 1, 1, Flat [(Some "data",(t_array,true))])

let impl_obligations (obpairs : (decl_obligation * unit) list) : K.decl list =
  List.map impl_obligation (List.map fst obpairs)
  *)

(** Distinct nested closures can arrive with the same name but different declaration IDs and capture
    layouts. Give only colliding closure names fresh disambiguators before using names as C
    identities. Update both printer name tables so embedded type names stay consistent. *)
let disambiguate_closure_names (crate : C.crate) =
  let counts = Hashtbl.create 17 in
  let max_disambiguator = ref 0 in
  C.TypeDeclId.Map.iter
    (fun _ (decl : C.type_decl) ->
      let name = decl.item_meta.name in
      let count = Option.value ~default:0 (Hashtbl.find_opt counts name) in
      Hashtbl.replace counts name (count + 1);
      List.iter
        (function
          | C.PeBuiltin (C.PeClosure, d) ->
              max_disambiguator := max !max_disambiguator (C.Disambiguator.to_int d)
          | _ -> ())
        name)
    crate.type_decls;
  let renamed = Hashtbl.create 17 in
  let type_decls =
    C.TypeDeclId.Map.mapi
      (fun id (decl : C.type_decl) ->
        match decl.src with
        | C.ClosureType _ when Hashtbl.find counts decl.item_meta.name > 1 ->
            let d = C.Disambiguator.of_int (!max_disambiguator + C.TypeDeclId.to_int id + 1) in
            let rec rename = function
              | C.PeBuiltin (C.PeClosure, _) :: rest -> C.PeBuiltin (C.PeClosure, d) :: rest
              | elem :: rest -> elem :: rename rest
              | [] -> failwith "Closure declaration has no closure path element"
            in
            let name = List.rev (rename (List.rev decl.item_meta.name)) in
            Hashtbl.add renamed (C.IdType id) name;
            { decl with item_meta = { decl.item_meta with name } }
        | _ -> decl)
      crate.type_decls
  in
  let update (id, name) = id, Option.value ~default:name (Hashtbl.find_opt renamed id) in
  {
    crate with
    type_decls;
    item_names = List.map update crate.item_names;
    short_names = List.map update crate.short_names;
  }

(** Give synthetic constructors a distinct value name when they share a Rust path with a type.
    Charon references functions by ID, so updating their names and printer tables preserves calls.
    Avoid existing names instead of relying on a fixed suffix being globally unused. *)
let disambiguate_constructor_names (crate : C.crate) =
  let types = Hashtbl.create 17 and occupied = Hashtbl.create 17 in
  C.TypeDeclId.Map.iter
    (fun _ (decl : C.type_decl) ->
      Hashtbl.replace types decl.item_meta.name ();
      Hashtbl.replace occupied decl.item_meta.name ())
    crate.type_decls;
  C.FunDeclId.Map.iter
    (fun _ (decl : C.fun_decl) -> Hashtbl.replace occupied decl.item_meta.name ())
    crate.fun_decls;
  C.GlobalDeclId.Map.iter
    (fun _ (decl : C.global_decl) -> Hashtbl.replace occupied decl.item_meta.name ())
    crate.global_decls;
  let renamed = Hashtbl.create 17 in
  let fun_decls =
    C.FunDeclId.Map.mapi
      (fun id (decl : C.fun_decl) ->
        match decl.src with
        | AdtConstructorFun when Hashtbl.mem types decl.item_meta.name ->
            let rec fresh n =
              let suffix =
                if n = 0 then
                  "_constructor"
                else
                  "_constructor_" ^ string_of_int n
              in
              let rec rename = function
                | C.PeIdent (name, d) :: rest -> C.PeIdent (name ^ suffix, d) :: rest
                | C.PeInstantiated args :: rest -> C.PeInstantiated args :: rename rest
                | _ -> failwith "Unexpected synthetic constructor name"
              in
              let name = List.rev (rename (List.rev decl.item_meta.name)) in
              if Hashtbl.mem occupied name then
                fresh (n + 1)
              else
                name
            in
            let name = fresh 0 in
            Hashtbl.add occupied name ();
            Hashtbl.add renamed id name;
            { decl with item_meta = { decl.item_meta with name } }
        | _ -> decl)
      crate.fun_decls
  in
  let update = function
    | C.IdFun id, name -> C.IdFun id, Option.value ~default:name (Hashtbl.find_opt renamed id)
    | entry -> entry
  in
  {
    crate with
    fun_decls;
    item_names = List.map update crate.item_names;
    short_names = List.map update crate.short_names;
  }

(** Keep addressed globals as actual static objects. Expanding a struct constant to a compound
    literal macro inside a function would give a returned reference only automatic storage. *)
let preserve_addressed_globals decls =
  let addressed = ref Krml.Idents.LidSet.empty in
  let rec discover (e : K.expr) =
    match e.node with
    | K.EQualified lid -> addressed := Krml.Idents.LidSet.add lid !addressed
    | K.EField (base, _) | K.EBufRead (base, _) | K.ECast (base, _) -> discover base
    | _ -> ()
  in
  let visitor =
    object
      inherit [_] K.iter as super

      method! visit_EAddrOf env e =
        discover e;
        super#visit_EAddrOf env e
    end
  in
  List.iter (visitor#visit_decl ()) decls;
  List.map
    (function
      | K.DGlobal (flags, lid, n, typ, body) when Krml.Idents.LidSet.mem lid !addressed ->
          K.DGlobal (List.filter (( <> ) Krml.Common.Macro) flags, lid, n, typ, body)
      | d -> d)
    decls

(** Emit available type definitions referenced by the translated AST but missing from Charon's
    ordered groups. Mono opaque containers can hide their element dependencies from that ordering;
    Eurydice may recover those elements for real layout queries. Follow only referenced types,
    preserve existing declarations, and mark before recursion to handle recursive references. *)
let complete_type_declarations env declarations =
  let known = Hashtbl.create 41 in
  List.iter
    (function
      | K.DType (lid, _, _, _, _) -> Hashtbl.replace known lid ()
      | _ -> ())
    declarations;
  let available = Hashtbl.create 41 in
  C.TypeDeclId.Map.iter
    (fun id (decl : C.type_decl) ->
      Hashtbl.replace available (lid_of_name env decl.item_meta.name) id)
    env.crate.type_decls;
  let added = ref [] in
  let visitor =
    object (self)
      inherit [_] Krml.Ast.iter

      method private discover lid =
        if not (Hashtbl.mem known lid) then begin
          Hashtbl.add known lid ();
          match Hashtbl.find_opt available lid with
          | None -> ()
          | Some id ->
              begin match decl_of_id env (C.IdType id) with
              | None -> ()
              | Some declaration ->
                  self#visit_decl () declaration;
                  added := declaration :: !added
              end
        end

      method! visit_TQualified () lid = self#discover lid

      method! visit_TApp () lid arguments =
        self#discover lid;
        List.iter (self#visit_typ ()) arguments
    end
  in
  List.iter (visitor#visit_decl ()) declarations;
  List.rev !added @ declarations

(** Recover immutable, padding-free callback tables from explicit constant pointer casts. Every
    native function pointer word must retain matching provenance, zero offset and ordered bytes.
    Unknown layouts, competing typed views and raw aggregate copies remain unsupported. *)
let discover_provenance_global_storage env =
  let views = Hashtbl.create 7 in
  let pointer_size =
    lazy
      (match env.crate.target_information with
      | (_, first) :: rest
        when first.target_pointer_size > 0
             && List.for_all
                  (fun (_, (other : C.target_info)) ->
                    other.target_pointer_size = first.target_pointer_size)
                  rest -> first.target_pointer_size
      | _ -> failwith "Provenance storage requires a consistent target pointer width")
  in
  let register id target (reference : C.type_decl_ref) bytes =
    let declaration = env.get_nth_type reference.C.id in
    match declaration.kind with
    | C.Struct fields when fields <> [] ->
        let types =
          Charon.Substitute.type_decl_get_instantiated_field_types declaration None
            reference.generics
        in
        if
          List.for_all
            (function
              | C.TFnPtr _ -> true
              | _ -> false)
            types
        then begin
          let pointer_size = Lazy.force pointer_size in
          let expected_size = pointer_size * List.length fields in
          let matching (_, (layout : C.layout)) =
            (match layout.size.chosen with
              | Some (C.SizeExprConstant { kind = C.CInteger count; _ }) ->
                  Z.equal (Charon.Scalars.get_val count) (Z.of_int expected_size)
              | _ -> false)
            &&
            match layout.variant_layouts with
            | [ Some variant ] ->
                List.length variant.field_offsets = List.length fields
                && List.mapi
                     (fun index (offset : C.offset_expr) ->
                       offset.chosen = Some (index * pointer_size))
                     variant.field_offsets
                   |> List.for_all Fun.id
            | _ -> false
          in
          if
            List.length bytes <> expected_size
            || declaration.layout = []
            || not (List.for_all matching declaration.layout)
          then
            failwith "Callback-table provenance requires a padding-free matching Rust layout";
          let decode ty bytes : C.constant_expr =
            match bytes with
            | C.Provenance ((C.ProvFunction (pointer, source) as provenance), offset, 0) :: _
              when Z.equal (Charon.Scalars.get_val offset) Z.zero
                   && erase_cast_regions source = erase_cast_regions ty
                   && List.mapi
                        (fun index -> function
                          | C.Provenance (same, off, ordinal) ->
                              same = provenance
                              && Z.equal (Charon.Scalars.get_val off) Z.zero
                              && ordinal = index
                          | _ -> false)
                        bytes
                      |> List.for_all Fun.id -> { C.kind = C.CFnPtr pointer; ty }
            | _ -> failwith "Callback-table field requires intact matching function provenance"
          in
          let rec decode_fields types bytes =
            match types with
            | [] -> []
            | ty :: rest ->
                let word, remaining = Krml.KList.split pointer_size bytes in
                decode ty word :: decode_fields rest remaining
          in
          let value : C.constant_expr =
            { C.kind = C.CAdt (None, decode_fields types bytes); ty = target }
          in
          begin match Hashtbl.find_opt provenance_global_storage id with
          | None -> Hashtbl.add provenance_global_storage id value
          | Some previous when previous = value -> ()
          | Some _ -> failwith "Raw provenance allocation has incompatible typed table views"
          end
        end
    | _ -> ()
  in
  let visitor =
    object
      inherit [_] Charon.LlbcAstUtils.iter_crate as super

      method! visit_constant_expr () constant =
        (match constant.C.kind with
        | C.CCast
            ( {
                kind =
                  C.CPtr
                    ( C.RShared,
                      { global_place_kind = C.GlobalPlaceGlobal (C.ProvGlobal global); _ },
                      None );
                _;
              },
              C.CastRawPtr
                ( C.TRef (_, (C.TAdt reference as target), C.RShared)
                | C.TRawPtr ((C.TAdt reference as target), _) ) ) ->
            let storage = env.get_nth_global global.id in
            begin match storage.value.kind with
            | C.CRawMemory bytes
              when List.exists
                     (function
                       | C.Provenance _ -> true
                       | _ -> false)
                     bytes ->
                Hashtbl.replace views global.id
                  (target :: Option.value ~default:[] (Hashtbl.find_opt views global.id));
                let anonymous_immutable =
                  match storage.global_kind, List.rev storage.item_meta.name with
                  | C.AnonConst, _ -> true
                  | C.Static (false, _, false), C.PeBuiltin (C.PePromotedConst, _) :: _ -> true
                  | _ -> false
                in
                if not anonymous_immutable then
                  failwith "Typed provenance tables require immutable anonymous allocation storage";
                (* A mutable raw pointer does not make its immutable backing allocation writable.
                   Keep the actual C object const; mutable references are deliberately excluded. *)
                register global.id target reference bytes
            | _ -> ()
            end
        | _ -> ());
        super#visit_constant_expr () constant
    end
  in
  visitor#visit_crate () env.crate;
  Hashtbl.iter
    (fun id (value : C.constant_expr) ->
      if
        not
          (List.for_all
             (fun target -> erase_cast_regions target = erase_cast_regions value.C.ty)
             (Hashtbl.find views id))
      then
        failwith "Raw provenance allocation has competing aggregate pointer views")
    provenance_global_storage

let file_of_crate (crate : Charon.LlbcAst.crate) : Krml.Ast.file =
  Hashtbl.clear weak_symbol_functions;
  Hashtbl.clear type_identity_objects;
  Hashtbl.clear provenance_global_storage;
  Hashtbl.clear constant_storage_types;
  constant_storage_decls := [];
  let crate = disambiguate_constructor_names crate in
  let crate = disambiguate_closure_names crate in
  let {
    C.name;
    declarations;
    type_decls;
    fun_decls;
    global_decls;
    trait_decls;
    trait_impls;
    options;
    _;
  } =
    crate
  in
  if options.preset <> Some Eurydice then begin
    Printf.eprintf "ERROR: Eurydice expects Charon to be invoked with `--preset=eurydice`\n";
    exit 255
  end;
  let declarations = flatten_declarations (Option.get declarations) in
  seen := 0;
  total := List.length declarations;
  let format_env = Charon.Print.crate_to_fmt_env crate in
  let get_nth_function id =
    match C.FunDeclId.Map.find_opt id fun_decls with
    | Some f -> f
    | None -> fail "Function id not found: %s" (Charon.Print.fun_decl_id_to_string format_env id)
  in
  let get_nth_type id =
    match C.TypeDeclId.Map.find_opt id type_decls with
    | Some ty -> ty
    | None -> fail "Type id not found: %s" (Charon.Print.type_decl_id_to_string format_env id)
  in
  let get_nth_global id =
    match C.GlobalDeclId.Map.find_opt id global_decls with
    | Some g -> g
    | None -> fail "Global id not found: %s" (Charon.Print.global_decl_id_to_string format_env id)
  in
  let get_nth_trait_impl id =
    match C.TraitImplId.Map.find_opt id trait_impls with
    | Some impl -> impl
    | None ->
        fail "Trait impl id not found: %s" (Charon.Print.trait_impl_id_to_string format_env id)
  in
  let get_nth_trait_decl id =
    match C.TraitDeclId.Map.find_opt id trait_decls with
    | Some decl -> decl
    | None ->
        fail "Trait decl id not found: %s" (Charon.Print.trait_decl_id_to_string format_env id)
  in
  let name_ctx = Charon.NameMatcher.ctx_from_crate crate in
  let env =
    {
      get_nth_function;
      get_nth_type;
      get_nth_global;
      get_nth_trait_impl;
      get_nth_trait_decl;
      crate;
      cg_binders = [];
      binders = [];
      type_binders = [];
      format_env;
      crate_name = name;
      name_ctx;
      generic_params = Charon.TypesUtils.empty_generic_params;
    }
  in
  discover_provenance_global_storage env;
  let trans_decls = decls_of_declarations env declarations in
  let weak_symbols =
    Hashtbl.fold
      (fun (symbol, signature) name declarations ->
        K.DExternal
          ( None,
            [ Private; Krml.Common.CWeak; Krml.Common.CLinkName symbol ],
            0,
            0,
            name,
            signature,
            [] )
        :: declarations)
      weak_symbol_functions []
    |> List.sort (fun left right -> compare (K.lid_of_decl left) (K.lid_of_decl right))
  in
  let identity_objects =
    Hashtbl.fold
      (fun _ name declarations ->
        let token_type = K.TBuf (K.TInt UInt8, false) in
        K.DGlobal ([ Private ], name, 0, token_type, K.with_type token_type K.EBufNull)
        :: declarations)
      type_identity_objects []
    |> List.sort (fun left right -> compare (K.lid_of_decl left) (K.lid_of_decl right))
  in
  let trans_decls = identity_objects @ weak_symbols @ trans_decls in
  let trans_decls = complete_type_declarations env trans_decls in
  name, preserve_addressed_globals (List.rev !constant_storage_decls @ trans_decls)
