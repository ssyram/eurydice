open Krml.Ast
module H = Krml.Helpers

let break_marker = [ "Eurydice"; "LoopControl" ], "break_outer"
let continue_marker = [ "Eurydice"; "LoopControl" ], "continue_outer"

(** Represent an LLBC jump across [depth] enclosing loops until the full function is available.
    Local jumps remain ordinary AST nodes; invalid negative depths are rejected. *)
let jump is_continue depth =
  if depth < 0 then
    invalid_arg "Negative loop jump depth"
  else if depth = 0 then
    with_type TAny
      (if is_continue then
         EContinue
       else
         EBreak)
  else
    let argument = with_type (TInt SizeT) (EConstant (SizeT, string_of_int depth)) in
    let callee =
      with_type
        (TArrow (argument.typ, TAny))
        (EQualified
           (if is_continue then
              continue_marker
            else
              break_marker))
    in
    with_type TAny (EApp (callee, [ argument ]))

(** Lower nonlocal loop jumps using a function-local pending target. Each crossed loop propagates
    the jump immediately, and only its target clears it. Ordinary functions are unchanged; an
    out-of-scope target fails instead of silently behaving as an innermost break/continue. *)
let lower files =
  let needed =
    object
      inherit [_] reduce
      method private zero = false
      method private plus = ( || )
      method! visit_EQualified _ name = name = break_marker || name = continue_marker
    end
  in
  let lower_body body =
    if not (needed#visit_expr_w () body) then
      body
    else
      let binder = H.fresh_binder ~mut:true "loop_control" (TInt SizeT) in
      let control = with_type binder.typ (EOpen (binder.node.name, binder.node.atom)) in
      let number n = with_type binder.typ (EConstant (SizeT, string_of_int n)) in
      let assign value = H.with_unit (EAssign (control, number value)) in
      let equals n = with_type TBool (EApp (H.mk_op Eq binder.typ, [ control; number n ])) in
      let nonzero = with_type TBool (EApp (H.mk_op Neq binder.typ, [ control; number 0 ])) in
      let sequence es = H.with_unit (ESequence es) in
      let visitor =
        object (self)
          inherit [_] map as super

          method! visit_EApp ((depth, _) as env) callee arguments =
            match callee.node, arguments with
            | EQualified name, [ { node = EConstant (SizeT, target); _ } ]
              when name = break_marker || name = continue_marker ->
                let crossed = int_of_string target in
                if crossed <= 0 || crossed >= depth then
                  failwith "Nonlocal loop jump target is outside its function";
                let target =
                  (2 * (depth - crossed))
                  +
                  if name = continue_marker then
                    1
                  else
                    0
                in
                ESequence [ assign target; with_type TAny EBreak ]
            | _ -> super#visit_EApp env callee arguments

          method! visit_EWhile (depth, _) condition loop_body =
            let condition = self#visit_expr_w depth condition in
            let loop_body = self#visit_expr_w (depth + 1) loop_body in
            let loop = H.with_unit (EWhile (condition, loop_body)) in
            if depth = 0 then
              loop.node
            else
              let propagate =
                H.with_unit
                  (EIfThenElse
                     ( nonzero,
                       H.with_unit
                         (EIfThenElse
                            ( equals ((2 * depth) + 1),
                              sequence [ assign 0; with_type TAny EContinue ],
                              sequence
                                [
                                  H.with_unit (EIfThenElse (equals (2 * depth), assign 0, H.eunit));
                                  with_type TAny EBreak;
                                ] )),
                       H.eunit ))
              in
              (sequence [ loop; propagate ]).node
        end
      in
      let body = visitor#visit_expr_w 0 body in
      let body = with_type body.typ (ESequence [ assign 0; body ]) in
      with_type body.typ (ELet (binder, H.any, Krml.DeBruijn.close_binder binder body))
  in
  List.map
    (fun (name, declarations) ->
      ( name,
        List.map
          (function
            | DFunction (cc, flags, n_cgs, n, ret, lid, binders, body) ->
                DFunction (cc, flags, n_cgs, n, ret, lid, binders, lower_body body)
            | declaration -> declaration)
          declarations ))
    files
