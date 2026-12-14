(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2020-2022 Inria,
   contributor: Denis Merigoux <denis.merigoux@inria.fr>, Alain Delaët-Tixeuil
   <alain.delaet--tixeuil@inria.fr>, Louis Gesbert <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(** Functions handling the expressions of [shared_ast] *)

open Catala_utils
open Definitions

(** {2 Boxed constructors} *)

val box : ('a, 'm) gexpr -> ('a, 'm) boxed_gexpr
(** Box the expression from the outside *)

val unbox : ('a, 'm) boxed_gexpr -> ('a, 'm) gexpr
(** For closed expressions, similar to [Bindlib.unbox] *)

val unbox_closed : ('a any, 'm) boxed_gexpr -> ('a, 'm) gexpr
(** Similar to [unbox], but with an added assertion check on the expression
    being closed *)

val rebox : ('a any, 'm) gexpr -> ('a, 'm) boxed_gexpr
(** Rebuild the whole term, re-binding all variables and exposing free variables
*)

val evar : var -> 'm mark -> ('a, 'm) boxed_gexpr

val eexternal :
  name:external_ref Mark.pos ->
  'm mark ->
  (< explicitScopes : no ; .. >, 'm) boxed_gexpr

val bind : var array -> ('a, 'm) boxed_gexpr -> ('a, 'm) gexpr binder box
val etuple : ('a, 'm) boxed_gexpr list -> 'm mark -> ('a any, 'm) boxed_gexpr

val etupleaccess :
  e:('a, 'm) boxed_gexpr ->
  index:int ->
  size:int ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val earray : ('a, 'm) boxed_gexpr list -> 'm mark -> ('a any, 'm) boxed_gexpr
val elit : lit -> 'm mark -> ('a any, 'm) boxed_gexpr

val eabs :
  ('a, 'm) gexpr binder box ->
  typ list ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val eapp :
  f:('a, 'm) boxed_gexpr ->
  args:('a, 'm) boxed_gexpr list ->
  tys:typ list ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val eassert :
  ('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< reifiedPos : no ; .. > as 'a), 'm) boxed_gexpr

val efatalerror :
  Catala_runtime.error -> 'm mark -> (< reifiedPos : no ; .. >, 'm) boxed_gexpr

val efatalerror_pos :
  error:Catala_runtime.error ->
  pos_expr:('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< reifiedPos : yes ; .. > as 'a), 'm) boxed_gexpr

val epos : Pos.t -> 'm mark -> ('a any, 'm) boxed_gexpr

val eappop :
  op:'a operator Mark.pos ->
  args:('a, 'm) boxed_gexpr list ->
  tys:typ list ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val edefault :
  excepts:('a, 'm) boxed_gexpr list ->
  just:('a, 'm) boxed_gexpr ->
  cons:('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< defaultTerms : yes ; .. > as 'a), 'm) boxed_gexpr

val epuredefault :
  ('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< defaultTerms : yes ; .. > as 'a), 'm) boxed_gexpr

val eifthenelse :
  ('a, 'm) boxed_gexpr ->
  ('a, 'm) boxed_gexpr ->
  ('a, 'm) boxed_gexpr ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val eempty : 'm mark -> (< defaultTerms : yes ; .. >, 'm) boxed_gexpr

val eerroronempty :
  ('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< defaultTerms : yes ; .. > as 'a), 'm) boxed_gexpr

val elocation : 'a glocation -> 'm mark -> ((< .. > as 'a), 'm) boxed_gexpr

val estruct :
  name:StructName.t ->
  fields:('a, 'm) boxed_gexpr StructField.Map.t ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val edstructamend :
  name_opt:StructName.t option ->
  e:('a, 'm) boxed_gexpr ->
  fields:('a, 'm) boxed_gexpr MarkedIdent.Map.t ->
  'm mark ->
  ((< syntacticNames : yes ; .. > as 'a), 'm) boxed_gexpr

val edstructaccess :
  name_opt:StructName.t option ->
  field:MarkedIdent.t ->
  e:('a, 'm) boxed_gexpr ->
  'm mark ->
  ((< syntacticNames : yes ; .. > as 'a), 'm) boxed_gexpr

val estructaccess :
  name:StructName.t ->
  field:StructField.t ->
  e:('a, 'm) boxed_gexpr ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val einj :
  name:EnumName.t ->
  cons:EnumConstructor.t ->
  e:('a, 'm) boxed_gexpr ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val ematch :
  name:EnumName.t ->
  e:('a, 'm) boxed_gexpr ->
  cases:('a, 'm) boxed_gexpr EnumConstructor.Map.t ->
  'm mark ->
  ('a any, 'm) boxed_gexpr

val escopecall :
  scope:ScopeName.t ->
  args:(Pos.t * ('a, 'm) boxed_gexpr) ScopeVar.Map.t ->
  'm mark ->
  ((< explicitScopes : yes ; .. > as 'a), 'm) boxed_gexpr

val ecustom :
  Obj.t ->
  Type.t list ->
  Type.t ->
  'm mark ->
  (< custom : Definitions.yes ; .. >, 'm) boxed_gexpr

val ebad : 'm mark -> ('a any, 'm) boxed_gexpr

val etag :
  ?pos:Pos.t ->
  tag ->
  ((< polymorphic : yes ; .. > as 'a), 'm) boxed_gexpr ->
  ('a, 'm) boxed_gexpr
(** Wraps the given expression with a [Tag] unary operator application. *)

val etag_nobox :
  ?pos:Pos.t ->
  tag ->
  ((< polymorphic : yes ; .. > as 'a), 'm) gexpr ->
  ('a, 'm) gexpr

val fun_id : ?var_name:string -> 'm mark -> ('a any, 'm) boxed_gexpr
(** The type of the mark, if typed, is assumed to correspond to the argument
    type, not the function type *)

(** {2 Manipulation of marks} *)

val get_attr :
  ('a, 'm) gexpr -> (Catala_utils.Pos.attr -> 'b option) -> 'b option

val get_attrs :
  ('a, 'm) gexpr -> (Catala_utils.Pos.attr -> 'b option) -> 'b list

val set_attrs :
  ('a, 'm) gexpr -> (attr_path * attr_value Mark.pos) list -> ('a, 'm) gexpr

val take_attr :
  ('a, 'm) gexpr -> (Pos.attr -> 'b option) -> 'b option * ('a, 'm) gexpr

val no_attrs_pos : Pos.t -> Pos.t
(** Discards the attributes: useful when copying a mark around. *)

val no_attrs : 'm mark -> 'm mark
(** Discards the attributes: useful when copying a mark around. *)

val no_mark : 'm mark -> 'm mark
(** Returns an empty mark, using the argument as type witness. Note that the
    custom part is kept on [Custom] marks *)

val mark_pos : 'm mark -> Pos.t
val with_pos : Pos.t -> 'm mark -> 'm mark

val with_ty : 'm mark -> ?pos:Pos.t -> typ -> 'm mark
(** Adds the given type information only on typed marks *)

val map_ty : (typ -> typ) -> 'm mark -> 'm mark
(** Identity on untyped marks*)

val map_mark : (Pos.t -> Pos.t) -> (typ -> typ) -> 'm mark -> 'm mark

val map_mark2 :
  (Pos.t -> Pos.t -> Pos.t) ->
  (typed -> typed -> typ) ->
  'm mark ->
  'm mark ->
  'm mark
(** Raises Invalid_arg on custom marks*)

val fold_marks :
  (Pos.t list -> Pos.t) -> (typed list -> typ) -> 'm mark list -> 'm mark
(** Raises Invalid_arg on custom marks*)

val maybe_ty : ?typ:naked_typ -> 'm mark -> typ
(** Returns the corresponding type on a typed expr, or [typ] (defaulting to
    [TForAll]) at the current position on an untyped one *)

val untyped : untyped mark
(** Type witness for untyped marks *)

val typed : typed mark
(** Type witness for untyped marks *)

(** {2 Predefined types} *)

val option_enum_config : typ EnumConstructor.Map.t
val pos_to_runtime : Pos.t -> Catala_runtime.code_location
val runtime_to_pos : Catala_runtime.code_location -> Pos.t

(** Manipulation of marked expressions *)

val pos : ('a, 'm) marked -> Pos.t
val ty : ('e, typed) marked -> typ
val set_ty : typ -> ('a, 'm) marked -> ('a, typed) marked
val untype : ('a, 'm) gexpr -> ('a, untyped) boxed_gexpr

(** {2 Traversal functions} *)

val map :
  ?typ:(typ -> typ) ->
  ?op:('a operator Mark.pos -> 'b operator Mark.pos) ->
  f:(('a, 'm1) gexpr -> ('b, 'm2) boxed_gexpr) ->
  (('a, 'b, 'm1) base_gexpr, 'm2) marked ->
  ('b, 'm2) boxed_gexpr
(** Shallow mapping on expressions (non recursive): applies the given function
    to all sub-terms of the given expression, and rebuilds the node.

    This function makes it very concise to transform only certain nodes of the
    AST. For instance, if you want to remove all errors on empty, you can write

    {[
    let remove_error_empty e =
      let rec f e =
        match Mark.remove e with
        | EErrorOnEmpty e1 -> Expr.map ~f e1
        | _ -> Expr.map ~f e
      in
      f e
    ]}

    This can even be used to translate between different kinds of ASTs: see
    [Lcalc.Compile_without_exceptions] for an example. The structure is like
    this:

    {[
    let rec translate = function
      | SpecificCase e -> TargetCase (translate e)
      | (All | Other | Common | Cases) as e -> Expr.map ~f:translate e
    ]}

    The [e] parameter passed to [map] here needs to have only the common cases
    in its shallow type, but can still contain any node from the starting AST
    deeper inside: this is where the second type parameter to [base_gexpr]
    becomes useful.

    The [typ] argument, if specified, will apply a transformation both on type
    annotations, if present, and on types appearing within the AST nodes.

    The [op] argument must be specified for the [EAppOp] case to be handled. *)

val map_unboxed :
  ?typ:(typ -> typ) ->
  ?op:('a operator Mark.pos -> 'b operator Mark.pos) ->
  f:(('a, 'm1) gexpr -> ('b, 'm2) gexpr) ->
  (('a, 'b, 'm1) base_gexpr, 'm2) marked ->
  ('b, 'm2) gexpr
(** Similar to [map], but doesn't keep track of free variables and handles
    unboxed types directly *)

val map_top_down :
  f:(('a, 'm1) gexpr -> (('a, 'm1) naked_gexpr, 'm2) marked) ->
  ('a, 'm1) gexpr ->
  ('a, 'm2) boxed_gexpr
(** Recursively applies [f] to the nodes of the expression tree. The type
    returned by [f] is hybrid since the mark at top-level has been rewritten,
    but not yet the marks in the subtrees. *)

val map_marks :
  f:('m1 mark -> 'm2 mark) -> ('a, 'm1) gexpr -> ('a, 'm2) boxed_gexpr

val shallow_fold :
  (('a, 'm) gexpr -> 'acc -> 'acc) -> ('a, 'm) gexpr -> 'acc -> 'acc
(** Applies a function on all sub-terms of the given expression. Does not
    recurse. It opens binders unless you avoid sending binders to the function
    like the example below. Useful as helper for recursive calls within
    traversal functions. This can be used to compute free variables with e.g.:

    {[
    let rec free_vars = function
      | EVar v, _ -> Var.Set.singleton v
      | EAbs { binder; _ }, _ ->
        let vs, body = Bindlib.unmbind binder in
        Array.fold_right Var.Set.remove vs (free_vars body)
      | e -> shallow_fold (fun e -> Var.Set.union (free_vars e)) e Var.Set.empty
    ]} *)

val map_gather :
  ?typ:(typ -> typ) ->
  acc:'acc ->
  join:('acc -> 'acc -> 'acc) ->
  f:(('a, 'm1) gexpr -> 'acc * ('a, 'm2) boxed_gexpr) ->
  (('a, 'm1) naked_gexpr, 'm2) marked ->
  'acc * ('a, 'm2) boxed_gexpr
(** Shallow mapping similar to [map], but additionally allows to gather an
    accumulator bottom-up. [acc] is the accumulator value returned on terminal
    nodes, and [join] is used to merge accumulators from the different sub-terms
    of an expression. [acc] is assumed to be a neutral element for [join].
    Typically used with a set of variables used in the rewrite:

    {[
    let rec rewrite e =
      match Mark.remove e with
      | Specific_case -> Var.Set.singleton x, some_rewrite_fun e
      | _ -> Expr.map_gather ~acc:Var.Set.empty ~join:Var.Set.union ~f:rewrite e
    ]}

    See [Lcalc.closure_conversion] for a real-world example. *)

(** {2 Expression building helpers} *)

val make_var : var -> 'm mark -> ('a, 'm) boxed_gexpr

val make_abs :
  var list ->
  ('a, 'm) boxed_gexpr ->
  typ list ->
  Pos.t ->
  ('a any, 'm) boxed_gexpr
(** Warning: assumes no polymorphism, no type variables will be quantified *)

val make_app :
  ('a any, 'm) boxed_gexpr ->
  ('a, 'm) boxed_gexpr list ->
  typ list ->
  Pos.t ->
  ('a any, 'm) boxed_gexpr

val make_puredefault :
  ('a, 'm) boxed_gexpr -> ((< defaultTerms : yes ; .. > as 'a), 'm) boxed_gexpr

val make_pos : Pos.t -> 'm mark -> (< reifiedPos : yes ; .. >, 'm) boxed_gexpr
(** [m] is used as type witness, but both position and type are overriden *)

val make_erroronempty :
  ('a, 'm) boxed_gexpr -> ((< defaultTerms : yes ; .. > as 'a), 'm) boxed_gexpr

val empty_thunked_term :
  'm mark -> (< defaultTerms : yes ; .. >, 'm) boxed_gexpr

val thunk_term : ('a any, 'b) boxed_gexpr -> ('a, 'b) boxed_gexpr

val unthunk_term_nobox : ('a any, 'm) gexpr -> ('a, 'm) gexpr
(** Remove thunking around an expression (this assumes it's the right form,
    raises Invalid_argument otherwise) *)

val make_let_in :
  var ->
  typ ->
  ('a, 'm) boxed_gexpr ->
  ('a, 'm) boxed_gexpr ->
  Pos.t ->
  ('a any, 'm) boxed_gexpr

val make_multiple_let_in :
  var list ->
  typ list ->
  ('a, 'm) boxed_gexpr list ->
  ('a, 'm) boxed_gexpr ->
  Pos.t ->
  ('a any, 'm) boxed_gexpr

val make_seq : ('a, 'm) boxed_gexpr list -> ('a any, 'm) boxed_gexpr

val seq_last_element : ('a, 'm) gexpr -> ('a any, 'm) gexpr
(** Retrieves the "return value" [z] in a sequence [x; y; z]. More exactly, (λ
    (). z) ((λ (). y) x) --> z *)

val make_tuple :
  ('a any, 'm) boxed_gexpr list -> 'm mark -> ('a, 'm) boxed_gexpr
(** Builds a tuple; the mark argument is only used as witness and for position
    when building 0-uples *)

val make_tupleaccess :
  ('a any, 'm) boxed_gexpr -> int -> int -> Pos.t -> ('a, 'm) boxed_gexpr

(** {2 Transformations} *)

val skip_wrappers : ('a, 'm) gexpr -> ('a, 'm) gexpr
(** Removes surface logging calls and [EErrorOnEmpty] nodes. Shallow function *)

val remove_tags :
  ((< polymorphic : yes ; .. > as 'a), 'm) gexpr -> ('a, 'm) boxed_gexpr
(** Removes all calls to [Tag] unary operators in the AST, replacing them by
    their argument. *)

val detuplify_application :
  ('a any, 'm) boxed_gexpr list ->
  typ list ->
  (('a, 'm) boxed_gexpr list -> ('a, 'm) boxed_gexpr) ->
  ('a, 'm) boxed_gexpr
(** [detuplify_application args arg_typs mkapp] reconstructs a function
    application using [mkapp], but transforming [args] into its individual tuple
    elements in the case where [arg_typs] expects multiple arguments but [args]
    is a single tuple *)

val distribute_negation :
  Pos.t ->
  ((< monomorphic : yes ; polymorphic : yes ; .. > as 'a), 'm) gexpr ->
  ('a, 'm) gexpr
(** from [e], returns [not e] where the [not] has been distributed to
    conjunctions, disjunctions and boolean literals *)

(** {2 Formatting} *)

val format : Format.formatter -> ('a, 'm) gexpr -> unit
(** Simple printing without debug, use [Print.expr ()] instead to follow the
    command-line debug setting *)

(** {2 Analysis and tests} *)

val equal_lit : lit -> lit -> bool
val compare_lit : lit -> lit -> int
val equal_location : 'a glocation Mark.pos -> 'a glocation Mark.pos -> bool
val compare_location : 'a glocation Mark.pos -> 'a glocation Mark.pos -> int

val equal : ('a, 'm) gexpr -> ('a, 'm) gexpr -> bool
(** Determines if two expressions are equal, omitting their position information
*)

val compare : ('a, 'm) gexpr -> ('a, 'm) gexpr -> int
(** Standard comparison function, suitable for e.g. [Set.Make]. Ignores position
    information *)

val is_value : ('a any, 'm) gexpr -> bool
val free_vars : ('a any, 'm) gexpr -> Var.Set.t

val free_vars_marked : ('a any, 'm) gexpr -> 'm mark Var.Map.t
(** Returns the free variables of the given expression with their marked
    expression. Note that only it only returns the first occurence of duplicate
    variables. *)

val size : ('a, 'm) gexpr -> int
(** Used by the optimizer to know when to stop *)

val is_pure : ('a, 'm) gexpr -> bool
(** If [true], the expression is guaranteed not to have any side-effect
    (logging, possible failure, or debug print) *)

val binder_arity : 'a binder -> int

val binder_elements : 'a binder -> var array * 'a * Var.Subst.t

val stage_subst : Var.Subst.t -> (('a, 'm) gexpr as 'e) -> 'e
(** Applies the given variable substitution to the expression. The substitution
    is directly applied to variables, but staged on binders, so that a full
    descent of the AST is not required, and this remains linear when applied
    during a traversal. *)

val unbind_subst : (('a, 'm) gexpr as 'e) binder -> var array * 'e
(** Opens a binder with automatic substitution of bound variables with fresh
    instances. The resulting expression may contain [Dirty] binders that require
    further use of the [unbind] functions (rather than being matched on
    directly) *)

val unbind_nosubst : (('a, 'm) gexpr as 'e) binder -> var array * 'e
(** Opens a binder without substitution (except possibly the one present in
    pending [Dirty] binders). On clean binders, it is safe to directly match
    with [Bind {vars; body}] instead. *)

val subst_vars :
  ('a, 'm) naked_gexpr Var.Map.t -> ('a, 'm) gexpr -> ('a, 'm) gexpr

val subst_binder : (('a, 'm) gexpr as 'e) binder -> 'e array -> 'e
(** Substitutes the variables of a binder. Complexity is O(n) in the size of the
    binder body: do not apply during recursion.

    The retained marks are the ones of the variables (the marks in the arguments
    array are ignored).

    Raises an internal error if the size of the array doesn't match
    the arity of the binder *)

(** {2 Low-level handling of boxed expressions} *)
module Box : sig
  (** This module contains helper functions for Bindlib, and wrappers to use
      boxed expressions.

      We use the [boxed_expr = naked_expr box marked] type throughout, rather
      than the more straightforward [expr box = naked_expr marked box], because
      the latter would force us to resolve the box every time we need to recover
      the annotation, which happens often. It's more efficient and convenient to
      add the annotation outside of the box, and delay its injection (using
      [lift]) to when the parent term gets built. *)

  val lift : ('a, 'm) boxed_gexpr -> ('a, 'm) gexpr boxed
  (** Obsolete and present for temporary compat reasons ; this is the identity *)

  val app0 : ('a, 'm) naked_gexpr -> 'm mark -> ('a, 'm) boxed_gexpr
  (** The [app*] functions allow building boxed expressions using
      [Bindlib.apply_box] and its variants, while correctly handling the
      expression annotations. Note that the function provided as argument should
      return a [naked_gexpr] and the expression annotation (['t]) is provided as
      a separate argument. *)

  val app1 :
    ('a, 'm1) boxed_gexpr ->
    (('a, 'm1) gexpr -> ('a, 'm2) naked_gexpr) ->
    'm2 mark ->
    ('a, 'm2) boxed_gexpr

  val app2 :
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr ->
    (('a, 'm) gexpr -> ('a, 'm) gexpr -> ('a, 'm) naked_gexpr) ->
    'm mark ->
    ('a, 'm) boxed_gexpr

  val app3 :
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr ->
    (('a, 'm) gexpr -> ('a, 'm) gexpr -> ('a, 'm) gexpr -> ('a, 'm) naked_gexpr) ->
    'm mark ->
    ('a, 'm) boxed_gexpr

  val appn :
    ('a, 'm) boxed_gexpr list ->
    (('a, 'm) gexpr list -> ('a, 'm) naked_gexpr) ->
    'm mark ->
    ('a, 'm) boxed_gexpr

  val app1n :
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr list ->
    (('a, 'm) gexpr -> ('a, 'm) gexpr list -> ('a, 'm) naked_gexpr) ->
    'm mark ->
    ('a, 'm) boxed_gexpr

  val app2n :
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr ->
    ('a, 'm) boxed_gexpr list ->
    (('a, 'm) gexpr ->
    ('a, 'm) gexpr ->
    ('a, 'm) gexpr list ->
    ('a, 'm) naked_gexpr) ->
    'm mark ->
    ('a, 'm) boxed_gexpr
end

val assert_closed : 'a box -> unit
(** [assert_closed b] check there is no free variables in the term. It raises an
    internal error if it is not the case, printing all free variables. *)

val embed_value : decl_ctx -> ('a, 'm) gexpr -> Catala_runtime.Value.t
(** Create a runtime-compatible typed value embedding from an expression that
    encodes a value. (NOTE TODO: functions not implemented yet!)

    If the [ctx] is unspecified, the embedded value will be suitable **only for
    printing**: enum constructors will have incorrect indexing. *)

val embed_option :
  ((('a any, 'm) gexpr as 'e) -> Catala_runtime.Value.t) ->
  EnumConstructor.t ->
  'e ->
  Catala_runtime.Value.t
