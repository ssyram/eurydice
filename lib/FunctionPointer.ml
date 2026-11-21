open Krml.Ast
module H = Krml.Helpers

(** Preserve pointer identity while adapting known, ABI-compatible function pointer bitcasts. C
    permits storing a converted function pointer but not calling it at an incompatible type. Record
    its original target, then route indirect calls through a typed dispatcher. [origins] associates
    new dispatchers with their callers for declaration ordering; [files] contains all translated
    call sites. Dynamic targets, scalar ABI changes and typed native callback escapes are rejected
    rather than silently emitted as undefined C. *)
let lower origins files =
  let needed =
    object
      inherit [_] reduce
      method private zero = false
      method private plus = ( || )
      method! visit_EQualified _ name = name = Builtin.function_pointer_transmute.name
    end
  in
  if not (needed#visit_files () files) then
    files
  else
    let functions =
      Krml.Idents.LidSet.of_list
        (List.concat_map
           (fun (_, declarations) ->
             List.filter_map
               (function
                 | DFunction (_, _, _, _, _, name, _, _) | DExternal (_, _, _, _, name, _, _) ->
                     Some name
                 | _ -> None)
               declarations)
           files)
    in
    let occupied =
      ref
        (Krml.Idents.LidSet.of_list
           (List.concat_map (fun (_, declarations) -> List.map lid_of_decl declarations) files))
    in
    let next = ref 0 in
    (* Allocate deterministic dispatcher names without colliding with input declarations. *)
    let fresh () =
      let rec find () =
        let name = [ "Eurydice" ], "function_pointer_call_" ^ string_of_int !next in
        incr next;
        if Krml.Idents.LidSet.mem name !occupied then
          find ()
        else begin
          occupied := Krml.Idents.LidSet.add name !occupied;
          name
        end
      in
      find ()
    in
    (* Change a representation view explicitly, retaining identity when the views already agree. *)
    let cast value target =
      if value.typ = target then
        value
      else
        with_type target (ECast (value, target))
    in
    (* After datatype lowering, only identical components and thin pointer views share this ABI. *)
    let compatible source target =
      source = target
      ||
      match source, target with
      | TBuf _, TBuf _ -> true
      | _ -> false
    in
    let closed =
      object
        inherit [_] reduce
        method private zero = true
        method private plus = ( && )
        method! visit_EBound _ _ = false
        method! visit_EOpen _ _ _ = false
        method! visit_TBound _ _ = false
        method! visit_CgVar _ _ = false
      end
    in
    (* Resolve closed function declarations and protected local aliases, not mutable global values. *)
    let rec known values value =
      match value.node with
      | EBound index -> Option.join (List.nth_opt values index)
      | EQualified name when Krml.Idents.LidSet.mem name functions && closed#visit_expr_w () value
        -> Some value
      | ETApp ({ node = EQualified name; _ }, _, _, _)
        when Krml.Idents.LidSet.mem name functions && closed#visit_expr_w () value -> Some value
      | ECast (original, TArrow _) -> known values original
      | _ -> None
    in
    let mutable_use =
      object
        inherit [_] reduce as super
        method private zero = false
        method private plus = ( || )
        method! extend depth _ = depth + 1

        method! visit_EAssign ((depth, _) as environment) target value =
          (match target.node with
            | EBound index -> index = depth
            | _ -> false)
          || super#visit_EAssign environment target value

        method! visit_EAddrOf ((depth, _) as environment) value =
          (match value.node with
            | EBound index -> index = depth
            | _ -> false)
          || super#visit_EAddrOf environment value
      end
    in
    (* Destination signature -> dispatcher name, owning file, original typed function targets. *)
    let entries = Hashtbl.create 17 in
    let entry_order = ref [] in
    let origin = ref ([], "") in
    let owner = ref "" in
    (* Validate a static target and record the original function address for a destination signature. *)
    let register target source =
      let source_return, source_arguments = H.flatten_arrow source.typ in
      let target_return, target_arguments = H.flatten_arrow target in
      if
        List.length source_arguments <> List.length target_arguments
        || (not (List.for_all2 compatible source_arguments target_arguments))
        || not (compatible source_return target_return)
      then
        failwith
          (Krml.KPrint.bsprintf
             "Function pointer transmute changes a non-pointer ABI component: %a -> %a (%a)"
             Krml.PrintAst.Ops.ptyp source.typ Krml.PrintAst.Ops.ptyp target Krml.PrintAst.Ops.pexpr
             source);
      let name, _, targets =
        match Hashtbl.find_opt entries target with
        | Some entry -> entry
        | None ->
            let name = fresh () in
            DeclOrder.add_origin origins ~from_lid:!origin ~to_lid:name;
            let entry = name, !owner, ref [] in
            Hashtbl.add entries target entry;
            entry_order := target :: !entry_order;
            entry
      in
      if not (List.mem source !targets) then
        targets := source :: !targets;
      ignore name;
      cast source target
    in
    let discover =
      object (self)
        inherit [_] map as super
        method! extend values _ = None :: values

        method! visit_ELet (values, _) binder rhs body =
          let rhs = self#visit_expr_w values rhs in
          let value =
            match known values rhs with
            | Some value when not (binder.node.mut && mutable_use#visit_expr_w 0 body) -> Some value
            | _ -> None
          in
          ELet (binder, rhs, self#visit_expr_w (value :: values) body)

        method! visit_expr ((values, _) as environment) expression =
          let expression = super#visit_expr environment expression in
          match expression.node with
          | EApp ({ node = ETApp ({ node = EQualified name; _ }, _, _, _); _ }, [ value ])
            when name = Builtin.function_pointer_transmute.name ->
              if value.typ = expression.typ then
                value
              else
                begin match
                  known values value
                with
                | Some source ->
                    if source.typ = expression.typ then
                      source
                    else
                      register expression.typ source
                | None ->
                    failwith
                      (Krml.KPrint.bsprintf
                         "Cannot adapt a dynamically sourced function pointer transmute in %a: %a"
                         Krml.PrintAst.Ops.plid !origin Krml.PrintAst.Ops.pexpr value)
                end
          | _ -> expression
      end
    in
    let files =
      List.map
        (fun (name, declarations) ->
          owner := name;
          ( name,
            List.map
              (fun declaration ->
                origin := lid_of_decl declaration;
                discover#visit_decl [] declaration)
              declarations ))
        files
    in
    let foreign = Hashtbl.create 17 in
    let definitions = Hashtbl.create 17 in
    List.iter
      (fun (_, declarations) ->
        List.iter
          (function
            | DExternal (_, flags, _, _, name, _, _)
              when List.exists
                     (function
                       | Krml.Common.CLinkName _ -> true
                       | _ -> false)
                     flags -> Hashtbl.replace foreign name ()
            | DType (name, _, _, _, definition) -> Hashtbl.replace definitions name definition
            | _ -> ())
          declarations)
      files;
    (* Follow visible native argument storage with a cycle guard; typed callback escapes cannot be adapted. *)
    let rec contains_erased seen typ =
      Hashtbl.mem entries typ
      ||
      match typ with
      | TBuf (element, _) | TArray (element, _) | TCgArray (element, _) ->
          contains_erased seen element
      | TApp (_, arguments) -> List.exists (contains_erased seen) arguments
      | TQualified name when not (List.mem name seen) ->
          let visit = contains_erased (name :: seen) in
          begin match Hashtbl.find_opt definitions name with
          | Some (Abbrev typ) -> visit typ
          | Some (Flat fields) -> List.exists (fun (_, (typ, _)) -> visit typ) fields
          | Some (Union fields) -> List.exists (fun (_, typ) -> visit typ) fields
          | Some (Variant branches) ->
              List.exists
                (fun (_, fields) -> List.exists (fun (_, (typ, _)) -> visit typ) fields)
                branches
          | _ -> false
          end
      | _ -> false
    in
    let rewrite =
      object
        inherit [_] map as super

        method! visit_expr environment expression =
          let expression = super#visit_expr environment expression in
          match expression.node with
          | EApp
              ( { node = EQualified name | ETApp ({ node = EQualified name; _ }, _, _, _); _ },
                arguments )
            when Hashtbl.mem foreign name
                 && List.exists (fun value -> contains_erased [] value.typ) arguments ->
              failwith
                (Krml.KPrint.bsprintf
                   "An erased function pointer cannot escape to native code through %a; its \
                    indirect calls cannot be adapted"
                   Krml.PrintAst.Ops.plid name)
          | EApp ({ node = EQualified name | ETApp ({ node = EQualified name; _ }, _, _, _); _ }, _)
            when Krml.Idents.LidSet.mem name functions -> expression
          | EApp (callee, arguments) ->
              begin match Hashtbl.find_opt entries callee.typ with
              | None -> expression
              | Some (name, _, _) ->
                  let typ =
                    H.fold_arrow
                      (callee.typ :: List.map (fun value -> value.typ) arguments)
                      expression.typ
                  in
                  with_type expression.typ
                    (EApp (with_type typ (EQualified name), callee :: arguments))
              end
          | _ -> expression
      end
    in
    (* Call registered addresses at their original types; ordinary destination-typed pointers keep the fallback. *)
    let dispatch target =
      let name, owner, targets = Hashtbl.find entries target in
      let result, parameters = H.flatten_arrow target in
      let count = List.length parameters in
      let binders =
        H.fresh_binder "function" target
        :: List.mapi
             (fun index typ -> H.fresh_binder ("argument" ^ string_of_int index) typ)
             parameters
      in
      let function_value = with_type target (EBound count) in
      let arguments =
        List.mapi (fun index typ -> with_type typ (EBound (count - index - 1))) parameters
      in
      let fallback = with_type result (EApp (function_value, arguments)) in
      let body =
        List.fold_right
          (fun source fallback ->
            let _, original_parameters = H.flatten_arrow source.typ in
            let erased = TArrow (TUnit, TUnit) in
            let condition =
              with_type TBool
                (EApp
                   ( Builtin.expr_of_builtin Builtin.function_pointer_equal,
                     [ cast function_value erased; cast source erased ] ))
            in
            let arguments = List.map2 cast arguments original_parameters in
            let source_result, _ = H.flatten_arrow source.typ in
            let call = cast (with_type source_result (EApp (source, arguments))) result in
            with_type result (EIfThenElse (condition, call, fallback)))
          (List.rev !targets) fallback
      in
      owner, DFunction (None, [ Krml.Common.Private ], 0, 0, result, name, binders, body)
    in
    let dispatchers = List.map dispatch (List.rev !entry_order) in
    let files =
      List.map
        (fun (name, declarations) ->
          ( name,
            List.map (rewrite#visit_decl ()) declarations
            @ List.filter_map
                (fun (owner, declaration) ->
                  if owner = name then
                    Some declaration
                  else
                    None)
                dispatchers ))
        files
    in
    if
      Hashtbl.length entries = 0
      || List.exists
           (fun (_, declarations) ->
             List.exists
               (fun declaration -> lid_of_decl declaration = Builtin.function_pointer_equal.name)
               declarations)
           files
    then
      files
    else
      let helper = Builtin.function_pointer_equal in
      let declaration =
        DExternal (None, [ Krml.Common.Private ], 0, 0, helper.name, helper.typ, helper.arg_names)
      in
      match files with
      | (name, declarations) :: rest -> (name, declaration :: declarations) :: rest
      | [] -> assert false
