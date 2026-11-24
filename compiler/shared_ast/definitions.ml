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

(** This module defines generic types for types, literals and expressions shared
    through several of the different ASTs. *)

(* Doesn't define values, so OK to have without an mli *)

open Catala_utils
module ModuleName = Uid.Module

module ScopeName =
  Uid.Gen_qualified
    (struct
      let style = Ocolor_types.(Fg (C4 hi_magenta))
    end)
    ()

module TopdefName =
  Uid.Gen_qualified
    (struct
      let style = Ocolor_types.(Fg (C4 hi_green))
    end)
    ()

module StructName =
  Uid.Gen_qualified
    (struct
      let style = Ocolor_types.(Fg (C4 cyan))
    end)
    ()

module StructField =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 hi_black))
    end)
    ()

module EnumName =
  Uid.Gen_qualified
    (struct
      let style = Ocolor_types.(Fg (C4 cyan))
    end)
    ()

module EnumConstructor =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 magenta))
    end)
    ()

module AbstractType =
  Uid.Gen_qualified
    (struct
      let style = Ocolor_types.(Fg (C4 cyan))
    end)
    ()

(** Only used by surface *)

module RuleName =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 hi_white))
    end)
    ()

module LabelName =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 hi_cyan))
    end)
    ()

(** Used for unresolved structs/maps in desugared *)

module Ident = String
module MarkedIdent = Uid.MarkedString

(** Only used by desugared/scopelang *)

module ScopeVar =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 hi_white))
    end)
    ()

type scope_var_or_subscope =
  | ScopeVar of ScopeVar.t
  | SubScope of ScopeVar.t * ScopeName.t

module StateName =
  Uid.Gen
    (struct
      let style = Ocolor_types.(Fg (C4 hi_cyan))
    end)
    ()

module ConstantNames : sig
  val option_enum : EnumName.t

  val option_struct : StructName.t
  (** Only used in some backends where enums piggy-back on structs (e.g. C) *)

  (* Warning: order of these definitions is important, binary injection assumes
     that None is first *)
  val none_constr : EnumConstructor.t
  val some_constr : EnumConstructor.t

  val source_pos_struct : StructName.t
  (** Fake structure (there is no corresponding decl) used for categorising
      [PosLit] terms in scalc *)
end = struct
  let option_enum = EnumName.fresh [] ("Optional", Pos.void)
  let option_struct = StructName.fresh [] ("Soption", Pos.void)
  let none_constr = EnumConstructor.fresh ("Absent", Pos.void)
  let some_constr = EnumConstructor.fresh ("Present", Pos.void)
  let source_pos_struct = StructName.fresh [] ("SourcePosition", Pos.void)
end

(** {1 Abstract syntax tree} *)

(** Define a common base type for the expressions in most passes of the compiler
*)

(** {2 Phantom types used to select relevant cases on the generic AST}

    we instantiate them with a polymorphic variant to take advantage of
    sub-typing. The values aren't actually used. *)

(** These types allow to select the features present in any given expression
    type *)

type yes = Yes

type no =
  | No
      (** Phantom types used in the definitions below. We don't make them
          abstract, because the typer needs to know that their intersection is
          empty. *)

type desugared =
  < monomorphic : yes
  ; polymorphic : yes
  ; overloaded : yes
  ; resolved : no
  ; syntacticNames : yes
  ; scopeVarStates : yes
  ; scopeVarSimpl : no
  ; explicitScopes : yes
  ; defaultTerms : yes
  ; reifiedPos : no
  ; custom : no >
(* Technically, desugared before name resolution has [syntacticNames: yes;
   resolvedNames: no], and after name resolution has the opposite; but the
   disambiguation being done by the typer, we don't encode this invariant at the
   type level.

   Indeed, unfortunately, we cannot express the [<resolvedNames: _; 'a> ->
   <resolvedNames: yes; 'a>] that would be needed for the typing function. *)

type scopelang =
  < monomorphic : yes
  ; polymorphic : yes
  ; overloaded : no
  ; resolved : yes
  ; syntacticNames : no
  ; scopeVarStates : no
  ; scopeVarSimpl : yes
  ; explicitScopes : yes
  ; defaultTerms : yes
  ; reifiedPos : no
  ; custom : no >

type dcalc =
  < monomorphic : yes
  ; polymorphic : yes
  ; overloaded : no
  ; resolved : yes
  ; syntacticNames : no
  ; scopeVarStates : no
  ; scopeVarSimpl : no
  ; explicitScopes : no
  ; defaultTerms : yes
  ; reifiedPos : no
  ; custom : no >

type lcalc =
  < monomorphic : yes
  ; polymorphic : yes
  ; overloaded : no
  ; resolved : yes
  ; syntacticNames : no
  ; scopeVarStates : no
  ; scopeVarSimpl : no
  ; explicitScopes : no
  ; defaultTerms : no
  ; reifiedPos : yes
  ; custom : no >

type 'a any = < .. > as 'a
(** ['a any] is 'a, but adds the constraint that it should be restricted to
    valid AST kinds *)

type dcalc_lcalc_features =
  < monomorphic : yes
  ; polymorphic : yes
  ; overloaded : no
  ; resolved : yes
  ; syntacticNames : no
  ; scopeVarStates : no
  ; scopeVarSimpl : no
  ; explicitScopes : no >
(** Features that are common to Dcalc and Lcalc *)

type ('d, 'r) dcalc_lcalc =
  < dcalc_lcalc_features ; defaultTerms : 'd ; reifiedPos : 'r ; custom : no >
(** This type regroups Dcalc and Lcalc ASTs. *)

type ('d, 'r, 'c) interpr_kind =
  < dcalc_lcalc_features ; defaultTerms : 'd ; reifiedPos : 'r ; custom : 'c >
(** This type corresponds to the types handled by the interpreter: it regroups
    Dcalc and Lcalc ASTs and may have custom terms *)

(** {2 Types} *)

type typ_lit = TUnit | TBool | TInt | TMoney | TRat | TDate | TDuration | TPos

module TVar =
  Var.Make (struct
    let style = Ocolor_types.(Fg (C4 cyan))
  end)
    ()

type tvar = TVar.t

type typ = naked_typ Mark.pos

and naked_typ =
  | TError
  | TLit of typ_lit
  | TArrow of typ list * typ
  | TTuple of typ list
  | TStruct of StructName.t
  | TEnum of EnumName.t
  | TAbstract of AbstractType.t
  | TOption of typ
  | TArray of typ
  | TDefault of typ
  | TVar of TVar.t
  | TForAll of TVar.t * typ (** Universal quantification of type variables *)
  | TClosureEnv  (** Hides an existential type needed for closure conversion *)

module TypeIdent : sig
  type t =
    | Struct of StructName.t
    | Enum of EnumName.t
    | Abstract of AbstractType.t

  include Map.OrderedType with type t := t

  val get_info : t -> Uid.MarkedString.info
  val equal : t -> t -> bool
  val hash : t -> int

  module Set : Set.S with type elt = t
  module Map : Map.S with type key = t
end = struct
  module Ordering = struct
    type t =
      | Struct of StructName.t
      | Enum of EnumName.t
      | Abstract of AbstractType.t

    let compare x y =
      match x, y with
      | Struct x, Struct y -> StructName.compare x y
      | Enum x, Enum y -> EnumName.compare x y
      | Abstract x, Abstract y -> AbstractType.compare x y
      | Struct _, _ -> 1
      | _, Struct _ -> -1
      | Enum _, _ -> 1
      | _, Enum _ -> -1

    let equal x y =
      match x, y with
      | Struct x, Struct y -> StructName.compare x y = 0
      | Enum x, Enum y -> EnumName.compare x y = 0
      | Abstract x, Abstract y -> AbstractType.compare x y = 0
      | _ -> false

    let format (fmt : Format.formatter) (x : t) : unit =
      match x with
      | Struct x -> StructName.format fmt x
      | Enum x -> EnumName.format fmt x
      | Abstract x -> AbstractType.format fmt x
  end

  include Ordering

  let hash x =
    match x with
    | Struct x -> StructName.id x
    | Enum x -> Hashtbl.hash (`Enum (EnumName.id x))
    | Abstract x -> Hashtbl.hash (`Abstract (AbstractType.id x))

  let get_info (x : t) =
    match x with
    | Struct x -> StructName.get_info x
    | Enum x -> EnumName.get_info x
    | Abstract x -> AbstractType.get_info x

  module Set = Set.Make (Ordering)
  module Map = Map.Make (Ordering)
end

(** {2 Constants and operators} *)

type date = Catala_runtime.date
type date_rounding = Catala_runtime.date_rounding
type duration = Catala_runtime.duration

(** C.f. [Catala_runtime.trace_kind] *)
type tag =
  | ScopeCall of ScopeName.t
  | ScopeVarDef of { var : ScopeVar.t; io : Catala_runtime.io_log }
  | LocalVarDef of { name : Ident.t; decl_pos : Pos.t }
  | LocalTupDef of { names : Ident.t Mark.pos list }
  | FunCall of TopdefName.t
  | BranchingCondition
  | Branching of Ident.t option
  | Assertion
  | Exception of {
      label : MarkedIdent.t option;
      cons_pos : Pos.t;
      var : MarkedIdent.t option;
          (** [Some] only for sub-scope inputs, whose callee variable the caller
              does not otherwise know *)
    }

module Op = struct
  (** Classification of operators on how they should be typed *)

  type monomorphic = < monomorphic : yes >
  (** Operands and return types of the operator are fixed *)

  type polymorphic = < polymorphic : yes >
  (** The operator is truly polymorphic: it's the same runtime function that may
      work on multiple types. We require that resolving the argument types from
      right to left trivially resolves all type variables declared in the
      operator type. *)

  type overloaded = < overloaded : yes >
  (** The operator is ambiguous and requires the types of its arguments to be
      known before it can be typed, using a pre-defined table *)

  type resolved = < resolved : yes >
  (** Explicit monomorphic versions of the overloaded operators *)

  type _ t =
    (* unary *)
    (* * monomorphic *)
    | Not : < monomorphic ; .. > t
    | ValueFromJson : typ * string -> < monomorphic ; .. > t
    (* * polymorphic *)
    | Length : < polymorphic ; .. > t
    | Tag : tag -> < polymorphic ; .. > t
    | ToClosureEnv : < polymorphic ; .. > t
    | FromClosureEnv : < polymorphic ; .. > t
    | ArrayAccess : int -> < polymorphic ; .. > t
    | ConstructorCheck :
        (EnumName.t * EnumConstructor.t)
        -> < polymorphic ; .. > t
    | DebugPrint : string -> < polymorphic ; .. > t
    (* * overloaded *)
    | Minus : < overloaded ; .. > t
    | Minus_int : < resolved ; .. > t
    | Minus_rat : < resolved ; .. > t
    | Minus_mon : < resolved ; .. > t
    | Minus_dur : < resolved ; .. > t
    | ToInt : < overloaded ; .. > t
    | ToInt_rat : < resolved ; .. > t
    | ToInt_mon : < resolved ; .. > t
    | ToRat : < overloaded ; .. > t
    | ToRat_int : < resolved ; .. > t
    | ToRat_mon : < resolved ; .. > t
    | ToMoney : < overloaded ; .. > t
    | ToMoney_rat : < resolved ; .. > t
    | ToMoney_int : < resolved ; .. > t
    | Round : < overloaded ; .. > t
    | Round_rat : < resolved ; .. > t
    | Round_mon : < resolved ; .. > t
    (* binary *)
    (* * monomorphic *)
    | And : < monomorphic ; .. > t
    | Or : < monomorphic ; .. > t
    | Xor : < monomorphic ; .. > t
    (* * polymorphic *)
    | Eq : < polymorphic ; .. > t
    | Lt : < polymorphic ; .. > t
    | Lte : < polymorphic ; .. > t
    | Gt : < polymorphic ; .. > t
    | Gte : < polymorphic ; .. > t
    | Concat : < polymorphic ; .. > t
    | Map : < polymorphic ; .. > t
    | Filter : < polymorphic ; .. > t
    | Find : < polymorphic ; .. > t
    | Reduce : < polymorphic ; .. > t
    | Sort : [ `Asc | `Desc ] -> < polymorphic ; .. > t
    (* * overloaded *)
    | Add : < overloaded ; .. > t
    | Add_int_int : < resolved ; .. > t
    | Add_rat_rat : < resolved ; .. > t
    | Add_mon_mon : < resolved ; .. > t
    | Add_dat_dur : date_rounding -> < resolved ; .. > t
    | Add_dur_dur : < resolved ; .. > t
    | Sub : < overloaded ; .. > t
    | Sub_int_int : < resolved ; .. > t
    | Sub_rat_rat : < resolved ; .. > t
    | Sub_mon_mon : < resolved ; .. > t
    | Sub_dat_dat : < resolved ; .. > t
    | Sub_dat_dur : date_rounding -> < resolved ; .. > t
    | Sub_dur_dur : < resolved ; .. > t
    | Mult : < overloaded ; .. > t
    | Mult_int_int : < resolved ; .. > t
    | Mult_rat_rat : < resolved ; .. > t
    | Mult_mon_int : < resolved ; .. > t
    | Mult_mon_rat : < resolved ; .. > t
    | Mult_dur_int : < resolved ; .. > t
    | Div : < overloaded ; .. > t
    | Div_int_int : < resolved ; .. > t
    | Div_rat_rat : < resolved ; .. > t
    | Div_mon_int : < resolved ; .. > t
    | Div_mon_rat : < resolved ; .. > t
    | Div_mon_mon : < resolved ; .. > t
    | Div_dur_dur : < resolved ; .. > t
    (* ternary *)
    (* * polymorphic *)
    | Map2 : < polymorphic ; .. > t
    | Fold : < polymorphic ; .. > t
    | HandleExceptions : < polymorphic ; .. > t
end

type 'a operator = 'a Op.t

type attr_path = string list Mark.pos
(** {2 Position-embedded attributes} *)

type attr_value = ..
type attr_value += String of string Mark.pos | Unit

type doc_syntax =
  | Doc_comment  (** [## text] *)
  | Doc_attribute  (** [#[doc = "text"]] *)

type Pos.attr +=
  | Src of attr_path * attr_value * Pos.t
        (** An attribute as written, before it is checked and translated *)
  | Src_doc of doc_syntax * attr_value * Pos.t
        (** A piece of a docstring as written, before it is checked and
            translated into [Doc]. Both syntaxes have the same meaning. *)
  | DebugPrint of { label : string option }
  | Test
  | Doc of string * Pos.t
        (** A piece of a docstring: one per [##] line, or one per [#[doc]]
            attribute. *)
  | ImplicitPosArg
  | ErrorMessage of string
  | JsonPayload of string
  | Description of string
  | Label of string

(** {2 Markings} *)

type untyped = { pos : Pos.t } [@@caml.unboxed]
type typed = { pos : Pos.t; ty : typ }
type 'a custom = { pos : Pos.t; custom : 'a }

(** Using empty markings will ensure terms can't be constructed: used for
    example in interfaces to ensure that they don't contain any expressions *)
type nil = |

(** The generic type of AST markings. Using a GADT allows functions to be
    polymorphic in the marking, but still do transformations on types when
    appropriate. The [Custom] case can be used within passes that need to store
    specific information, e.g. typing *)
type _ mark =
  | Untyped : untyped -> untyped mark
  | Typed : typed -> typed mark
  | Custom : 'a custom -> 'a custom mark

type ('a, 'm) marked = ('a, 'm mark) Mark.ed
(** Type of values marked with the above standard mark GADT *)

(** {2 Generic expressions} *)

(** Define a common base type for the expressions in most passes of the compiler
*)

(** Literals are the same throughout compilation. *)
type lit =
  | LBool of bool
  | LInt of Catala_runtime.integer
  | LRat of Catala_runtime.decimal
  | LMoney of Catala_runtime.money
  | LUnit
  | LDate of date
  | LDuration of duration

(** External references are resolved to strings that point to functions or
    constants in the end, but we need to keep different references for typing *)
type external_ref =
  | External_value of TopdefName.t
  | External_scope of ScopeName.t

(** Locations are handled differently in [desugared] and [scopelang] *)
type 'a glocation =
  | DesugaredScopeVar : {
      name : ScopeVar.t Mark.pos;
      state : StateName.t option;
    }
      -> < scopeVarStates : yes ; .. > glocation
  | ScopelangScopeVar : {
      name : ScopeVar.t Mark.pos;
    }
      -> < scopeVarSimpl : yes ; .. > glocation
  | ToplevelVar : {
      name : TopdefName.t Mark.pos;
      is_external : bool;
    }
      -> < explicitScopes : yes ; .. > glocation

module Var0 = Var.Make (struct
    let style = Ocolor_types.Bold
  end)
    ()

(* Temporary compat place-holder *)
module Var = struct
  include Var0
  type nonrec 'a var = t
  type nonrec 'a t = t
  let translate v = v
end
(* type 'a var = 'a Var.t *)

(* Temporary compat place-holder *)
module Bindlib = struct
  type nonrec 'a var = 'a Var.t

  type ctxt = unit

  type 'a mvar = 'a var array

  type ('a,'b) binder = 'a var * 'b

  type ('a,'b) mbinder = 'a var array * 'b

  type 'a box = 'a

  let name_of = Var.name
  let uid_of = Var.id

  let box x = x
  let unbox x = x
  let apply_box : ('a -> 'b) box -> 'a box -> 'b box
    = fun f x -> f x

  (** [box_apply f ba] applies the function [f] to a boxed argument [ba].  It is
      equiletent to [apply_box (box f) ba], but is more efficient. *)
  let box_apply : ('a -> 'b) -> 'a box -> 'b box
    = fun f x -> f x

  (** [box_apply2 f ba bb] applies the function [f] to two boxed arguments: [ba]
      and [bb]. It is equiletent to [apply_box (apply_box (box f) ba) bb] but it
      is more efficient. *)
  let box_apply2 : ('a -> 'b -> 'c) -> 'a box -> 'b box -> 'c box
    = fun f x y -> f x y
  let box_apply3 = fun f x y z -> f x y z

  let box_list l = l

  (** [bind_var x b] binds the variable [x] in [b], producing a boxed binder. *)
  let bind_var : 'a var -> 'b box -> ('a, 'b) binder box
    = fun v x -> v, x

  (** [bind_mvar xs b] binds the variables of [xs] in [b] to get a boxed binder.
      It is the equiletent of [bind_var] to build a multiple binder. *)
  let bind_mvar : 'a mvar -> 'b box -> ('a, 'b) mbinder box
    = fun mv x -> mv, x

  let mbinder_arity (vs, _) = Array.length vs

  let eq_vars = Var.equal

  let unbind (v, x) = v, x
  let unmbind (arr, x) = arr, x

  let unbind2 (v1, x1) (v2, x2) =
    assert (Var.equal v1 v2); (v1, x1, x2)

  let unmbind2 (arr1, x1) (arr2, x2) =
    assert (Array.for_all2 Var.equal arr1 arr2); (arr1, x1, x2)

  let compare_vars = Var.compare

  let eq_mbinder eq (v1, x1) (v2, x2) =
    v1 = v2 && eq x1 x2 (* TODO: up to alpha-conversion *)

  module Lift (S: sig
      type 'a t
      val map : ('a -> 'b) -> 'a t -> 'b t
    end
  ) = struct
    let lift_box x = ignore S.map; x
  end
end

type ('a, 'm) gexpr = (('a, 'm) naked_gexpr, 'm) marked

and ('a, 'm) naked_gexpr = ('a, 'a, 'm) base_gexpr
(** General expressions: groups all expression cases of the different ASTs, and
    uses a GADT to eliminate irrelevant cases for each one. The ['t] annotations
    are also totally unconstrained at this point. The dcalc exprs, for ex ample,
    are then defined with [type naked_expr = dcalc naked_gexpr] plus the
    annotations.

    A few tips on using this GADT:

    - To write a function that handles cases from different ASTs, explicit the
      type variables: [fun (type a) (x: a naked_gexpr) -> ...]
    - For recursive functions, you may need to additionally explicit the
      generalisation of the variable: [let rec f: type a . a naked_gexpr -> ...]
    - Always think of using the pre-defined map/fold functions in [Expr] rather
      than completely defining your recursion manually.

    The first argument of the base_gexpr type caracterises the "deep" type of
    the AST, while the second is the shallow type. They are always equal for
    well-formed AST types, but differentiating them ephemerally allows us to do
    well-typed recursive transformations on the AST that change its type *)

and ('a, 'b, 'm) base_gexpr =
  (* Constructors common to all ASTs *)
  | ELit : lit -> ('a, < .. >, 'm) base_gexpr
  | EApp : {
      f : ('a, 'm) gexpr;
      args : ('a, 'm) gexpr list;
          (** length may be 1 even if arity > 1 in desugared. scopelang performs
              detuplification, so length = arity afterwards *)
      tys : typ list;  (** Set to [[]] before disambiguation *)
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EAppOp : {
      op : 'a operator Mark.pos;
      args : ('a, 'm) gexpr list;
      tys : typ list;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EArray : ('a, 'm) gexpr list -> ('a, < .. >, 'm) base_gexpr
  | EVar : ('a, 'm) naked_gexpr Bindlib.var -> ('a, _, 'm) base_gexpr
  | EAbs : {
      binder : (('a, 'a, 'm) base_gexpr, ('a, 'm) gexpr) Bindlib.mbinder;
      pos : Pos.t list;
      tys : typ list;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EIfThenElse : {
      cond : ('a, 'm) gexpr;
      etrue : ('a, 'm) gexpr;
      efalse : ('a, 'm) gexpr;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EStruct : {
      name : StructName.t;
      fields : ('a, 'm) gexpr StructField.Map.t;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EInj : {
      name : EnumName.t;
      e : ('a, 'm) gexpr;
      cons : EnumConstructor.t;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EMatch : {
      name : EnumName.t;
      e : ('a, 'm) gexpr;
      cases : ('a, 'm) gexpr EnumConstructor.Map.t;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | ETuple : ('a, 'm) gexpr list -> ('a, < .. >, 'm) base_gexpr
  | ETupleAccess : {
      e : ('a, 'm) gexpr;
      index : int;
      size : int;
    }
      -> ('a, < .. >, 'm) base_gexpr
  | EAssert : ('a, 'm) gexpr -> ('a, < reifiedPos : no ; .. >, 'm) base_gexpr
  (* Early stages *)
  | ELocation : 'b glocation -> ('a, (< .. > as 'b), 'm) base_gexpr
  | EScopeCall : {
      scope : ScopeName.t;
      args : (Pos.t * ('a, 'm) gexpr) ScopeVar.Map.t;
          (* Map elements contain their variable's surface position *)
    }
      -> ('a, < explicitScopes : yes ; .. >, 'm) base_gexpr
  | EDStructAmend : {
      name_opt : StructName.t option;
      e : ('a, 'm) gexpr;
      fields : ('a, 'm) gexpr MarkedIdent.Map.t;
    }
      -> ('a, < syntacticNames : yes ; .. >, 'm) base_gexpr
  | EDStructAccess : {
      name_opt : StructName.t option;
      e : ('a, 'm) gexpr;
      field : MarkedIdent.t;
    }
      -> ('a, < syntacticNames : yes ; .. >, 'm) base_gexpr
      (** [desugared] has ambiguous struct fields *)
  | EStructAccess : {
      name : StructName.t;
      e : ('a, 'm) gexpr;
      field : StructField.t;
    }
      -> ('a, < .. >, 'm) base_gexpr
      (** Resolved struct/enums, after name resolution in [desugared] *)
  (* Lambda-like *)
  | EExternal : {
      name : external_ref Mark.pos;
    }
      -> ('a, < explicitScopes : no ; .. >, 't) base_gexpr
  | EFatalError :
      Catala_runtime.error
      -> ('a, < reifiedPos : no ; .. >, 'm) base_gexpr
  | EFatalError_pos : {
      error : Catala_runtime.error;
      pos_expr : ('a, 'm) gexpr;
    }
      -> ('a, < reifiedPos : yes ; .. >, 'm) base_gexpr
  | EPos : Pos.t -> ('a, < .. >, 'm) base_gexpr
  (* Default terms *)
  | EDefault : {
      excepts : ('a, 'm) gexpr list;
      just : ('a, 'm) gexpr;
      cons : ('a, 'm) gexpr;
    }
      -> ('a, < defaultTerms : yes ; .. >, 'm) base_gexpr
  | EPureDefault :
      ('a, 'm) gexpr
      -> ('a, < defaultTerms : yes ; .. >, 'm) base_gexpr
      (** "return" of a pure term, so that it can be typed as [default] *)
  | EEmpty : ('a, < defaultTerms : yes ; .. >, 'm) base_gexpr
  | EErrorOnEmpty :
      ('a, 'm) gexpr
      -> ('a, < defaultTerms : yes ; .. >, 'm) base_gexpr
  (* Only used during evaluation *)
  | ECustom : {
      obj : Obj.t;
      targs : typ list;
      tret : typ;
    }
      -> ('a, < custom : yes ; .. >, 't) base_gexpr
      (** A value or function of the given type, as a runtime OCaml object. For
          values, [targs] must be the empty list, and [tret] is the actual type.
          The specified types for arguments and result must be the Catala types
          corresponding to the runtime types . *)
  (* Other *)
  | EBad : ('a, < .. >, 't) base_gexpr
      (** An internal-only node used to progress through the passes to report
          multiple errors. It should not appear to the user. *)

(** Useful for errors and printing, for example *)
type any_expr = AnyExpr : ('a, _) gexpr -> any_expr

type ('a, 'm) boxed_gexpr = (('a, 'm) naked_gexpr Bindlib.box, 'm) marked
(** The annotation is lifted outside of the box for expressions *)

type 'e boxed = ('a, 'm) boxed_gexpr constraint 'e = ('a, 'm) gexpr
(** [('a, 'm) gexpr boxed] is [('a, 'm) boxed_gexpr]. The difference with
    [('a, 'm) gexpr Bindlib.box] is that the annotations is outside of the box,
    and can therefore be accessed without the need to resolve the box *)

type ('e, 'b) binder = (('a, 'm) naked_gexpr, 'b) Bindlib.binder
  constraint 'e = ('a, 'm) gexpr
(** The expressions use the {{:https://lepigre.fr/ocaml-bindlib/} Bindlib}
    library, based on higher-order abstract syntax *)

type ('e, 'b) mbinder = (('a, 'm) naked_gexpr, 'b) Bindlib.mbinder
  constraint 'e = ('a, 'm) gexpr

(** {2 Higher-level program structure} *)

(** Constructs scopes and programs on top of expressions. The ['e] type
    parameter throughout is expected to match instances of the [gexpr] type
    defined above. Markings are constrained to the [mark] GADT defined above.
    Note that this structure is at the moment only relevant for [dcalc] and
    [lcalc], as [scopelang] has its own scope structure, as the name implies. *)

(** A linked list, but with a binder for each element into the next:
    [x := let a = e1 in e2] is thus [Cons (e1, {a. Cons (e2, {x. Nil})})] *)
type ('e, 'elt, 'last) bound_list =
  | Last of 'last
  | Cons of 'elt * ('e, ('e, 'elt, 'last) bound_list) binder

(** This kind annotation signals that the let-binding respects a structural
    invariant. These invariants concern the shape of the expression in the
    let-binding, and are documented below. *)
type scope_let_kind =
  | DestructuringInputStruct  (** [let x = input.field]*)
  | ScopeVarDefinition  (** [let x = error_on_empty e]*)
  | CallingSubScope  (** [let result = s ({ x = s.x; y = s.x; ...}) ]*)
  | DestructuringSubScopeResults  (** [let s.x = result.x ]**)
  | Assertion  (** [let () = assert e]*)

type 'e scope_let = {
  scope_let_kind : scope_let_kind;
  scope_let_typ : typ;
  scope_let_expr : 'e;
  scope_let_pos : Pos.t;
}
  constraint 'e = ('a any, _) gexpr
(** This type is parametrized by the expression type so it can be reused in
    later intermediate representations. *)

type visibility = Private | Public

type 'e scope_body_expr = ('e, 'e scope_let, 'e) bound_list
  constraint 'e = ('a any, _) gexpr
(** A scope let-binding has all the information necessary to make a proper
    let-binding expression, plus an annotation for the kind of the let-binding
    that comes from the compilation of a {!module: Scopelang.Ast} statement. *)

type 'e scope_body = {
  scope_body_input_struct : StructName.t;
  scope_body_output_struct : StructName.t;
  scope_body_expr : ('e, 'e scope_body_expr) binder;
  scope_body_visibility : visibility;
}
  constraint 'e = ('a any, _) gexpr
(** Instead of being a single expression, we give a little more ad-hoc structure
    to the scope body by decomposing it in an ordered list of let-bindings, and
    a result expression that uses the let-binded variables. The first binder is
    the argument of type [scope_body_input_struct]. *)

type 'e code_item =
  | ScopeDef of ScopeName.t * 'e scope_body
  | Topdef of TopdefName.t * typ * visibility * 'e

type code_export_kind =
  | KScope of ScopeName.t
  | KTopdef of TopdefName.t
  | KTest of ScopeName.t

type 'e code_export = code_export_kind * 'e constraint 'e = ('a any, _) gexpr
(** Contains the code for the call to registered test scopes (useful e.g. for
    crafting a "main" function) *)

type 'e code_item_list = ('e, 'e code_item, 'e code_export list) bound_list
(* The bound_list is terminated with a list of code_exports. These are
   expressions that must contain the corresponding bound variables (so that
   Bindlib correctly understands them as being used), and, in the case of test
   scopes, should contain the calling expression that may be used in a [main]
   function. *)

type struct_ctx = typ StructField.Map.t StructName.Map.t
type enum_ctx = typ EnumConstructor.Map.t EnumName.Map.t

type scope_info = {
  in_struct_name : StructName.t;
  out_struct_name : StructName.t;
  out_struct_fields : StructField.t ScopeVar.Map.t;
  visibility : visibility;
}

type module_intf_id = { hash : Hash.t; is_stdlib : bool; is_external : bool }

type module_tree_node = { deps : module_tree; intf_id : module_intf_id }

and module_tree = module_tree_node ModuleName.Map.t
(** In practice, this is a DAG: beware of repeated names *)

type decl_ctx = {
  ctx_enums : enum_ctx;
  ctx_structs : struct_ctx;
  ctx_abstract_types : AbstractType.Set.t;
  ctx_scopes : scope_info ScopeName.Map.t;
  ctx_topdefs : (typ * visibility) TopdefName.Map.t;
  ctx_public_types : TypeIdent.Set.t;
      (** types that need to be exported in the backend interfaces *)
  ctx_struct_fields : StructField.t StructName.Map.t Ident.Map.t;
      (** needed for disambiguation (desugared -> scope) *)
  ctx_enum_constrs : EnumConstructor.t EnumName.Map.t Ident.Map.t;
  ctx_scope_index : ScopeName.t Ident.Map.t;
      (** only used to lookup scopes (in the root module) specified from the cli
      *)
  ctx_modules : module_tree;
}

type 'e program = {
  decl_ctx : decl_ctx;
  code_items : 'e code_item_list;
  lang : Global.backend_lang;
  module_name : (ModuleName.t * module_intf_id) option;
}
