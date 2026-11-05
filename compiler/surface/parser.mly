(*
  This file is part of the Catala compiler, a specification language for tax and social benefits
  computation rules.
  Copyright (C) 2020-2025 Inria, contributors: Denis Merigoux <denis.merigoux@inria.fr>,
  Emile Rolley <emile.rolley@tuta.io>, Louis Gesbert <louis.gesbert@inria.fr>

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
*)

(*
  Note: this file uses the Menhir "new syntax":
  https://gallium.inria.fr/~fpottier/menhir/manual.html#sec25

  In particular, `<>` returns the variables bound by the rule (single variable or as a tuple); and `~` binds to a same-named variable.
*)

%{
  open Catala_utils

  let get_pos lpos =
    Pos.overwrite_law_info (Pos.from_lpos lpos)
      (Parser_state.get_current_heading ())

  let type_from_args
      (args :
         (Ast.lident Mark.pos * Ast.base_typ Mark.pos) list Mark.pos option)
      (return_typ : Ast.base_typ Mark.pos) : Ast.typ =
    match args with
    | None -> Mark.map (fun r -> Ast.Base r) return_typ
    | Some (arg_typ, _) ->
      Mark.add (Mark.get return_typ) (Ast.Func { arg_typ; return_typ })

  let move_attrs ~from =
    let moved_attrs, kept_attrs =
      List.partition
        Shared_ast.(function Src _ | Src_doc _ -> true | _ -> false)
        (Pos.attrs from)
    in
    let set_attrs target =
      Mark.map_mark (fun pos -> Pos.add_attrs pos moved_attrs) target
    in
    Pos.set_attrs from kept_attrs, set_attrs

  (* Attributes after the last element of a block (e.g. the fields of a
     structure) can't be told apart from attributes of the next declaration,
     and are given to the latter. Warn when their indentation suggests that
     they were meant for the element above: on a line of their own, and indented
    more than the declaration. *)
  let warn_misaligned_attrs ~item_pos pending_attrs =
    List.iter (function
        | Shared_ast.(Src (_, _, pos) | Src_doc (_, _, pos)) as attr
          when Pos.get_start_line pos < Pos.get_start_line item_pos
               && Pos.get_start_column pos > Pos.get_start_column item_pos ->
          Message.warning ~pos
            "This %a is indented@ as@ if@ it@ belonged@ \
             to@ the@ element@ above,@ but@ it@ applies@ to@ the@ \
             declaration@ that@ follows."
            Shared_ast.Print.src_attr_name attr
        | _ -> ())
      pending_attrs

  let no_trailing_attrs (x, pending_attrs) =
    (match pending_attrs with
     | (Shared_ast.(Src (_, _, pos) | Src_doc (_, _, pos)) as attr) :: _ ->
       Message.delayed_error () "Unattached trailing %a ignored"
         ~pos Shared_ast.Print.src_attr_name attr
     | _ -> ());
    x

  let detuplify_collection names (coll, pos) =
    Ast.ListZip(names, coll), pos
%}

%parameter<Localisation: sig
  val lex_builtin: string -> Ast.builtin_expression option
  val lex_primitive_type: string -> Ast.primitive_typ option
  val lex_builtin_constr: string -> Ast.builtin_constr option
  val sum_string: string
end>

%right LAW_HEADING

(* The token is returned for every line of law text, make them right-associative
   so that we concat them efficiently as much as possible. *)
%right LAW_TEXT

%right top_decl

%right ATTR_START DOCSTRING

(* Precedence of expression constructions *)
%right top_expr
%right ALT
%right let_expr
%right AND OR XOR (* Desugaring enforces proper parens later on *)
%nonassoc GREATER GREATER_EQUAL LESSER LESSER_EQUAL EQUAL NOT_EQUAL
%left PLUS MINUS PLUSPLUS
%left MULT DIV
%right apply OF CONTAINS WITH BUT_REPLACE OR_IF_LIST_EMPTY WILDCARD AND_THEN
%right WITH_V
%right COMMA
%right unop_expr
%right CONTENT IS
%nonassoc UIDENT
%left DOT

(* Types of all rules, in order. Without this, Menhir type errors are nearly
   impossible to debug because of inlining *)

%type<Pos.t> pos(CONDITION)
%type<Ast.naked_expression Mark.pos> addpos(naked_expression)
%type<Ast.uident Mark.pos> addpos(UIDENT)
%type<Shared_ast.attr_value> attribute_value
%type<Ast.expression> attr(noattr_expression)
%type<Pos.attr> attribute
%type<Ast.base_typ_data Mark.pos> posattr(typ_data)
%type<Ast.primitive_typ> primitive_typ
%type<Ast.base_typ_data> typ_data
%type<Ast.base_typ> typ
%type<Ast.uident Mark.pos> uident
%type<Ast.lident Mark.pos> lident
%type<Ast.scope_var> scope_var
%type<Ast.path * Ast.uident Mark.pos> quident
%type<Ast.path * Ast.lident Mark.pos> qlident
%type<Ast.expression> expression
%type<Ast.naked_expression> naked_expression
%type<Ast.lident Mark.pos * expression> struct_content_field
%type<Ast.naked_expression> struct_or_enum_inject
%type<Ast.literal_number> num_literal
%type<Ast.literal_unit> unit_literal
%type<Ast.literal> literal
%type<(Ast.lident Mark.pos * expression) list> scope_call_args
%type<bool> minmax
%type<Ast.unop> unop
%type<Ast.binop> binop
%type<Ast.match_case_pattern> constructor_binding
%type<Ast.match_case> match_arm
%type<Ast.expression> condition_consequence
%type<Ast.scope_var Mark.pos * Ast.lident Mark.pos list Mark.pos option> rule_expr
%type<bool> rule_consequence
%type<Ast.scope_use_item> rule
%type<Ast.lident Mark.pos list> definition_parameters
%type<Ast.lident Mark.pos> label
%type<Ast.lident Mark.pos> state
%type<Ast.exception_to> exception_to
%type<Ast.scope_use_item> definition
%type<Ast.variation_typ> variation_type
%type<Ast.scope_use_item> assertion
%type<Ast.scope_use_item> scope_item
%type<Ast.lident Mark.pos * Ast.base_typ Mark.pos> struct_scope_base
%type<Ast.struct_decl_field> struct_scope
%type<Ast.io_input option> scope_decl_item_attribute_input
%type<bool> scope_decl_item_attribute_output
%type<Ast.io_input option Mark.pos * bool Mark.pos * Ast.lident Mark.pos> scope_decl_item_attribute
%type<Ast.scope_decl_context_io * Ast.lident Mark.pos> scope_decl_item_attribute_mandatory
%type<Ast.scope_decl_context_item> scope_decl_item
%type<Ast.enum_decl_case> enum_decl_line
%type<Ast.code_item * Pos.attr list> code_item
%type<Ast.code_block> code
%type<Ast.code_block * string Mark.pos> metadata_block
%type<Ast.law_heading> law_heading
%type<string> law_text
%type<Ast.law_structure> source_file_item
%type<Ast.law_structure list> source_file

%start source_file

%%

let pos(x) ==
| x ; { get_pos $loc }

let addpos(x) ==
| a = x ; { (a, get_pos $loc(a)) }

let attribute_value ==
| ~ = addpos(STRING); <Shared_ast.String>
| ~ = expression; <Ast.Expression>

let attribute :=
| ATTR_START ;
  tag = addpos(separated_nonempty_list(DOT,LIDENT)) ;
  value = option(preceded(EQUAL, attribute_value)) ;
  RBRACKET ; {
  let value = Option.value ~default:Shared_ast.Unit value in
  match tag with
  | ["doc"], _ -> Shared_ast.(Src_doc (Doc_attribute, value, get_pos $loc))
  | _ -> Shared_ast.Src (tag, value, get_pos $loc)
}
| s = DOCSTRING ; {
  let pos = get_pos $loc in
  Shared_ast.(Src_doc (Doc_comment, String (s, pos), pos))
}

let attr(x) ==
| a = list(attribute) ; ~ = x ; {
  fst x, Pos.add_attrs (snd x) a
}

let posattr(x) ==
| attr(addpos(x))

let rev_list_with_attr(x) :=
| l = rev_list_with_attr(x) ; a = attribute ; {
  let l, a1 = l in l, a::a1
}
| rest = rev_list_with_attr(x) ; x = addpos(x) ; {
  let prev, attrs = rest in
  (fst x, Pos.add_attrs (snd x) attrs) :: prev, []
}
| { [], [] }

let list_with_attr(x) ==
| l = rev_list_with_attr(x) ; {
  let l, pending_attrs = l in
  List.rev l, List.rev pending_attrs
}

let primitive_typ :=
| DATE ; { Date }
| name = addpos(LIDENT) ; {
  match Localisation.lex_primitive_type (fst name) with
  | Some ty -> ty
  | None ->
    Message.delayed_error ()
      ~kind:Parsing
      ~pos:(snd name) "Unknown built-in type";
    Integer
}
| c = quident ; { let path, uid = c in Named (path, uid) }
| WILDCARD; { Var None }
| WILDCARD; OF; TYPE ; id = lident; { Var (Some id) }

let typ_data :=
| t = primitive_typ ; <Primitive>
| LIST ; t = posattr(typ_data) ; <Collection>
| OPTION ; t = posattr(typ_data) ; <Option>
| LPAREN ; tl = separated_nonempty_list(COMMA,posattr(typ_data)) ; RPAREN ; {
  match tl with
  | [t, _] -> t
  | ts -> TTuple ts
}

let typ == t = typ_data ; <Data>

let uident == addpos(UIDENT)

let lident :=
| i = LIDENT ; {
  match Localisation.lex_builtin i with
  | Some _ ->
     Message.delayed_error
       (i, get_pos $sloc)
       ~kind:Parsing
       ~pos:(get_pos $sloc)
        "Reserved builtin name"
  | None ->
      (i, get_pos $sloc)
}
| SUM ; {
  (* TEMPORARY: this is for backwards-compat with the deprecated
     "sum integer of..." syntax.
     When that is removed, the SUM keyword will go *)
  (Localisation.sum_string, get_pos $sloc)
}

let scope_var == separated_nonempty_list(DOT, addpos(LIDENT))

let quident :=
| uid = uident ; DOT ; quid = quident ; {
  let path, quid = quid in uid :: path, quid
}
| id = uident ; { [], id }

let qlident :=
| uid = uident ; DOT ; qlid = qlident ; {
  let path, lid = qlid in uid :: path, lid
}
| id = lident ; { [], id }

let mbinder :=
| id = attr(lident) ; { [id] }
| LPAREN ; ids = separated_nonempty_list(COMMA,attr(lident)) ; RPAREN ; <>

let state_qualifier ==
| STATE ; posattr(LIDENT)

let expression == attr(noattr_expression)

let noattr_expression := addpos(naked_expression)
(* Required for leading expressions to explicitely apply to the outermost expression *)

let naked_expression ==
| id = addpos(LIDENT) ; state = option(state_qualifier) ; {
  match Localisation.lex_builtin (Mark.remove id), state with
  | Some b, None -> Builtin b
  | Some b, Some _ ->
      Message.delayed_error (Builtin b) ~kind:Parsing ~pos:
        (get_pos $loc(id))
        "Invalid use of built-in @{<bold>%s@}" (Mark.remove id)
  | None, state -> Ident ([], id, state)
}
| uid = uident ; DOT ; qlid = qlident ; {
  let path, lid = qlid in Ident (uid :: path, lid, None)
}
| l = literal ; {
  Literal l
}
| LPAREN ; el = separated_nonempty_list(COMMA, expression) ; RPAREN ; {
  match el with
  | [e] -> Paren e
  | es -> Tuple es
}
| e = noattr_expression ;
  DOT ; i = addpos(qlident) ; <Dotted>
| e = noattr_expression ; DOT ; arg = addpos(INT_LITERAL) ; {
  let n_str, pos_n = arg in
  let n = int_of_string n_str in
  if n <= 0 then
    Message.delayed_error ()
      ~kind:Parsing
      ~pos:pos_n "Tuple indices must be >= 1";
  TupleAccess (e, (n, pos_n))
}
| LBRACKET ; l = list_body; RBRACKET ; <ArrayLit>
| struct_or_enum_inject
| e1 = noattr_expression ;
  OF ;
  args = funcall_args ; {
  FunCall (e1, args)
}
| OUTPUT ; OF ;
  c = addpos(quident) ;
  fields = scope_call_args ; {
  ScopeCall (c, fields)
}
| e = noattr_expression ;
  WITH ; c = constructor_binding ; {
  TestMatchCase (e, ([c, get_pos $sloc], get_pos $sloc))
}
| e = noattr_expression ;
  WITH ; LPAREN ;
  cs = separated_nonempty_list(OR, addpos(constructor_binding)) ;
  RPAREN ; {
  TestMatchCase (e, (cs, get_pos $sloc))
}
| e = noattr_expression ;
  BUT_REPLACE ;
  LBRACE ;
  fields = nonempty_list(preceded (ALT, struct_content_field)) ;
  RBRACE ; {
  StructReplace (e, fields)
}
| coll = noattr_expression ;
  pos = pos(CONTAINS) ;
  element = expression ; {
  Binop ((ListMember, pos), coll, element)
} %prec apply
| pos = pos(SUM) ; typ = addpos(primitive_typ) ;
  OF ; coll = expression ; {
  Unop ((ListSum typ, pos), coll)
} %prec apply
| pos = pos(MAP_EACH) ; i = mbinder ;
  AMONG ; coll = expression ;
  TO ; f = expression ; {
  Binop ((ListMap, pos), (Lambda(i, f), get_pos $loc), detuplify_collection i coll)
} %prec top_expr
| pos = pos(COMBINE) ; ALL ; i = mbinder ; AMONG ; coll = expression ;
  IN ; acc = mbinder ; INITIALLY ; init = expression ;
  WITH_V ; f = expression ; {
  Ternop ((ListFold, pos),
          (Lambda (acc, (Lambda(i, f), get_pos $loc)), get_pos $sloc),
          init,
          detuplify_collection i coll)
} %prec top_expr
| pos = pos(SORT) ; coll = expression ; order = sort_order ; {
  (* let order = Option.value ~default:`Asc order in *)
  Binop ((ListSort order, pos),
         (Lambda (["x", pos], (Ident ([], ("x", pos), None), pos)), pos),
         detuplify_collection ["x", pos] coll)
}
| pos = pos(SORT) ; ALL; i = mbinder ; AMONG ; coll = expression ; order = sort_order ; OF ; crit = ordering_criteria ; {
  let crit = match crit with
    | [c] -> c
    | cl -> Tuple cl, get_pos $loc(crit)
  in
  Binop ((ListSort order, pos),
         (Lambda (i, crit), get_pos $loc(crit)),
         detuplify_collection i coll)
}
| maxp = addpos(minmax) ;
  OF ; coll = expression ; default = opt_or_if_empty ; {
  let max, pos = maxp in
  Binop (((if max then ListMax else ListMin), pos), coll, default)
}
| op = addpos(unop) ; e = expression ; {
  Unop (op, e)
} %prec unop_expr
| e1 = noattr_expression ;
  binop = addpos(binop) ;
  e2 = expression ; {
  Binop (binop, e1, e2)
}
| pos = pos(EXISTS) ; i = mbinder ;
  AMONG ; coll = expression ;
  SUCH ; THAT ; f = expression ; {
  Binop ((ListExists, pos), (Lambda(i, f), get_pos $loc), detuplify_collection i coll)
} %prec let_expr
| pos = pos(FOR) ; ALL ; i = mbinder ;
  AMONG ; coll = expression ;
  WE_HAVE ; f = expression ; {
  Binop ((ListForall, pos), (Lambda(i, f), get_pos $loc), detuplify_collection i coll)
} %prec let_expr
| MATCH ; e = expression ;
  WITH ;
  arms = addpos(nonempty_list(addpos(preceded(ALT, match_arm)))) ; {
  MatchWith (e, arms)
}
| IF ; e1 = expression ;
  THEN ; e2 = expression ;
  ELSE ; e3 = expression ; {
  IfThenElse (e1, e2, e3)
} %prec let_expr
| LET ; ids = mbinder ;
  DEFINED_AS ; e1 = expression ;
  IN ; e2 = expression ; {
  LetIn (ids, e1, e2)
} %prec let_expr
| pos = pos(LIST); ids = mbinder ;
  AMONG ; coll = expression ;
  SUCH ; THAT ; f = expression ; {
  Binop ((ListFilter, pos),
         (Lambda (ids, f), get_pos $sloc),
         detuplify_collection ids coll)
} %prec top_expr
| pos = pos(MAP_EACH) ; i = mbinder ;
  AMONG ; coll = expression ;
  psuch = pos(SUCH) ; THAT ; ffilt = expression ;
  TO ; fmap = expression ; {
  Binop ((ListMap, pos),
         (Lambda (i, fmap), get_pos $sloc),
         (Binop ((ListFilter, psuch),
                 (Lambda (i, ffilt), get_pos $sloc),
                 detuplify_collection i coll), get_pos $sloc))
} %prec top_expr
| pos = pos(CONTENT); OF; ids = mbinder ;
  AMONG ; coll = expression ;
  SUCH ; THAT ; f = expression ;
  minmax_default = minmax_default ; {
  match minmax_default with
  | None ->
      Binop ((ListFind, pos), (Lambda (ids, f), Mark.get f), coll)
  | Some (max, default) ->
      Ternop (((if max then ListArgMax else ListArgMin), pos),
              (Lambda (ids, f), get_pos $loc),
              detuplify_collection ids coll,
              default)
}
| p1 = pos(ASSERTION) ; check = expression ; IN ; next = expression ; {
  let pos = Pos.join p1 (Mark.get check) in
  Assert (check, next, pos)
} %prec let_expr

let minmax_default ==
| IS; max = minmax; default = opt_or_if_empty; <Some>
| {None} %prec top_expr

let opt_or_if_empty ==
| OR_IF_LIST_EMPTY ; THEN ; default = expression ; {
  Tuple [default], Mark.get default
} %prec apply
| { Tuple [], get_pos $sloc } %prec apply

let struct_content_field :=
| field = lident ; COLON ; e = expression ; <>

let struct_or_enum_inject ==
| uid = addpos(quident) ;
  data = option(preceded(CONTENT,expression)) ; {
  match uid with
  | ([], (id, _)), pos ->
      (match Localisation.lex_builtin_constr id with
      | Some c ->
          EnumInject((CBuiltin c, pos), data)
      | None ->
          EnumInject((CConstr ([], (id, pos)), pos), data))
  | (path, uid), pos -> EnumInject((CConstr (path, uid), pos), data)
}
| c = addpos(quident) ;
  LBRACE ;
  fields = nonempty_list(preceded(ALT, struct_content_field)) ;
  RBRACE ; {
  StructLit(c, fields)
}

let list_body :=
| { [] }
| hd = expression ; SEMICOLON ; tl = list_body ; { hd :: tl }
| e = expression ; { [e] }

let sort_order ==
| ORDER_INCREASING ; { `Asc }
| ORDER_DECREASING ; { `Desc }

let ordering_criteria :=
| e1 = expression ; AND_THEN ; e2 = ordering_criteria ; {
  e1 :: e2
}
| e = expression ; { [e] } %prec apply

let num_literal ==
| d = INT_LITERAL ; <Int>
| d = DECIMAL_LITERAL ; {
  let (d1, d2) = d in Dec (d1, d2)
}

let unit_literal ==
| PERCENT ; { Percent }
| YEAR ; { Year}
| MONTH ; { Month }
| DAY ; { Day }

let literal :=
| l = addpos(num_literal); u = option(addpos(unit_literal)) ; <LNumber>
| money = MONEY_AMOUNT ; {
  let (sign, units, cents) = money in
  LMoneyAmount {
    money_amount_sign = sign;
    money_amount_units = units;
    money_amount_cents = cents;
  }
}
| d = DATE_LITERAL ; {
  let (y,m,d) = d in
  LDate {
    literal_date_year = y;
    literal_date_month = m;
    literal_date_day = d;
  }
}
| TRUE ; { LBool true }
| FALSE ; { LBool false }

let scope_call_args ==
| { [] }
| WITH_V ;
  LBRACE ;
  fields = list(preceded (ALT, struct_content_field)) ;
  RBRACE ; {
  fields
}

let funcall_args :=
| e = expression; { [e] } %prec apply
| e = expression; COMMA; el = funcall_args ; { e :: el }

let minmax ==
| MAXIMUM ; { true }
| MINIMUM ; { false }

let unop ==
| NOT ; { Not }
| k = MINUS ; <Minus>

let binop ==
| k = MULT ; <Mult>
| k = DIV ; <Div>
| k = PLUS ; <Add>
| k = MINUS ; <Sub>
| PLUSPLUS ; { ListConcat }
| k = LESSER ; <Lt>
| k = LESSER_EQUAL ; <Lte>
| k = GREATER ; <Gt>
| k = GREATER_EQUAL ; <Gte>
| EQUAL ; { Eq }
| NOT_EQUAL ; { Neq }
| AND ; { And }
| OR ; { Or }
| XOR ; { Xor }

let constructor_binding :=
| uid = addpos(quident) ; CONTENT ; id = mbinder ; {
  let constr =
    match uid with
    | ([], (id, _)), pos ->
        (match Localisation.lex_builtin_constr id with
        | Some c -> CBuiltin c, pos
        | None -> CConstr ([], (id, pos)), pos)
    | (path, uid), pos -> CConstr (path, uid), pos
  in
  ([constr], id)
}
| uid = addpos(quident) ; {
  let constr =
    match uid with
    | ([], (id, _)), pos ->
        (match Localisation.lex_builtin_constr id with
        | Some c -> CBuiltin c, pos
        | None -> CConstr ([], (id, pos)), pos)
    | (path, uid), pos -> CConstr (path, uid), pos
  in
  ([constr], [])
}

let match_arm :=
| WILDCARD ; COLON ; ~ = expression ; <WildCard>
  %prec ALT
| pats = separated_nonempty_list(OR, addpos(constructor_binding)) ;
  COLON ; e = expression ; {
  MatchCase {
    match_case_pattern = pats;
    match_case_expr = e;
  }
} %prec ALT

let condition_consequence :=
| UNDER_CONDITION ; c = expression ; CONSEQUENCE ; <>

let rule_expr ==
| i = posattr(scope_var) ; p = option(posattr(definition_parameters)) ; <>

let rule_consequence :=
| FILLED ; { true }
| NOT; FILLED ; { false }

let rule :=
| label = ioption(label) ;
  except = ioption(exception_to) ;
  _rule = RULE ;
  name_and_param = rule_expr ;
  state = option(state) ;
  cond = option(condition_consequence) ;
  consequence = addpos(rule_consequence) ; {
  let (name, params_applied) = name_and_param in
  let cons : bool Mark.pos = consequence in
  let rule_exception = match except with
    | None -> NotAnException
    | Some x -> x
  in
  let pos_start =
    match label with Some _ -> get_pos $loc(label)
    | None -> match except with Some _ -> get_pos $loc(except)
    | None -> get_pos $loc(_rule)
  in
  Rule {
    rule_label = label;
    rule_exception_to = rule_exception;
    rule_parameter = params_applied;
    rule_condition = cond;
    rule_name = name;
    rule_id = Shared_ast.RuleName.fresh
      (String.concat "." (List.map (fun i -> Mark.remove i) (Mark.remove name)),
       Pos.join pos_start (Mark.get name));
    rule_consequence = cons;
    rule_state = state;
  }
}

let definition_parameters :=
| OF ; separated_nonempty_list(COMMA,lident)


let label ==
| LABEL ; lident

let state :=
| STATE ; lident

let exception_to ==
| EXCEPTION ; i = ioption(lident) ; {
  match i with
  | None -> UnlabeledException
  | Some x -> ExceptionToLabel x
}

let definition :=
| label = ioption(label) ;
  except = ioption(exception_to) ;
  _def = DEFINITION ;
  name = scope_var ;
  params = option(addpos(definition_parameters)) ;
  state = option(state) ;
  cond = option(condition_consequence) ;
  DEFINED_AS ;
  e = expression ; {
  let def_exception = match except with
    | None -> NotAnException
    | Some x -> x
  in
  let name_pos = $loc(name) in
  let start_pos = match label with
    | Some _ -> fst $loc(label)
    | None -> match except with
      | Some _ -> fst $loc(except)
      | None -> fst $loc(_def)
  in
  let pos = get_pos (start_pos, snd $loc(name)) in
  Definition {
    definition_label = label;
    definition_exception_to = def_exception;
    definition_name = name, get_pos name_pos;
    definition_parameter = params;
    definition_condition = cond;
    definition_id =
      Shared_ast.RuleName.fresh
        (String.concat "." (List.map (fun i -> Mark.remove i) name),
         pos);
    definition_expr = e;
    definition_state = state;
  }
}

let assertion :=
| ASSERTION ; e = expression ; <Assertion>

let variation_type :=
| INCREASING ; { Increasing }
| DECREASING ; { Decreasing }

let date_rounding :=
| DATE ; i = LIDENT ; v = addpos(variation_type); {
  (* Round is a builtin, we need to check which one it is *)
  match Localisation.lex_builtin i with
  | Some Round ->
    DateRounding v
  | _ ->
    Message.delayed_error
      (DateRounding v)
      ~kind:Parsing ~pos:(get_pos $loc(i))
      "Expected the form 'date round up' or 'date round down'"
}

let scope_item ==
| rule
| definition
| assertion
| date_rounding

let scope_item_list ==
| items = list_with_attr(scope_item) ; {
  let items, pending_attrs = items in
  List.map (fun (item, apos) ->
    let apos_noattr, set_attrs = move_attrs ~from:apos in
    match item with
    | Rule r ->
      Rule {r with rule_id =
            Shared_ast.RuleName.map_info set_attrs r.rule_id},
      apos_noattr
    | Definition d ->
      Definition { d with definition_id =
                   Shared_ast.RuleName.map_info set_attrs d.definition_id },
      apos_noattr
    | Assertion a -> Assertion a, apos
    | DateRounding r -> DateRounding r, apos
  ) items,
  pending_attrs
} %prec ATTR_START

let struct_scope_base :=
| DATA ; i = lident ;
  CONTENT ; t = posattr(typ) ; <>
| pos = pos(CONDITION) ; i = lident ; {
  (i, (Condition, pos))
}

let struct_scope :=
| name_and_typ = struct_scope_base ;
  args = depends_stance; {
  let (name, typ) = name_and_typ in
  {
    struct_decl_field_name = name;
    struct_decl_field_typ = type_from_args args typ;
  }
}

let scope_decl_item_attribute_input ==
| CONTEXT ; { Some Context }
| INPUT ; { Some Input }
| INTERNAL ; { Some Internal }
| { None }

let scope_decl_item_attribute_output ==
| OUTPUT ; { true }
| { false }

let scope_decl_item_attribute ==
| input = addpos(scope_decl_item_attribute_input) ;
  output = addpos(scope_decl_item_attribute_output) ;
  i = lident ; {
  match input, output with
  | (Some Internal, _), (true, pos) ->
     Message.delayed_error
       (input, output, i)
       ~kind:Parsing ~pos
      "A variable cannot be declared both 'internal' and 'output'."
  | input, output -> input, output, i
}

let scope_decl_item_attribute_mandatory ==
| iattr = scope_decl_item_attribute ; {
  let in_attr_opt, out_attr, i = iattr in
  let in_attr = match in_attr_opt, out_attr with
    | (None, _), (false, _) ->
       Message.delayed_error
         (Internal, get_pos $loc(iattr))
         ~kind:Parsing ~pos:(get_pos $loc(iattr))
         "Variable declaration requires input qualification \
          ('internal', 'input' or 'context')"
    | (None, pos), (true, _) -> Internal, pos
    | (Some i, pos), _ -> i, pos
  in
  {
    scope_decl_context_io_input = in_attr;
    scope_decl_context_io_output = out_attr;
  }, i
}

let scope_decl_item :=
| attr_i = scope_decl_item_attribute_mandatory ;
  CONTENT ; t = addpos(typ) ;
  args_typ = depends_stance ;
  states = list(state) ; {
  let attr, i = attr_i in
  ContextData {
  scope_decl_context_item_name = i;
  scope_decl_context_item_attribute = attr;
  scope_decl_context_item_parameters =
    Option.map
      (Mark.map
         (List.map (fun (lbl, (base_t, m)) -> lbl, (Base base_t, m))))
      args_typ;
  scope_decl_context_item_typ = type_from_args args_typ t;
  scope_decl_context_item_states = states;
  }
}
| attr = scope_decl_item_attribute ;
  SCOPE ; c = addpos(quident) ; {
  let in_attr_opt, out_attr, i = attr in
  let attr = match in_attr_opt, out_attr with
    | (None, pos), out -> {
        scope_decl_context_io_input = (Internal, pos);
        scope_decl_context_io_output = out;
      };
    | (Some _, pos), out ->
       Message.delayed_error
         {
           scope_decl_context_io_input = (Internal, pos);
           scope_decl_context_io_output = out;
         }
         ~kind:Parsing ~pos
          "Scope declaration does not support input qualifiers ('internal', \
           'input' or 'context')"
  in
  ContextScope{
    scope_decl_context_scope_name = i;
    scope_decl_context_scope_sub_scope = c;
    scope_decl_context_scope_attribute = attr;
  }
}
| attr_i = scope_decl_item_attribute_mandatory ;
  pos_condition = pos(CONDITION) ;
  args = depends_stance ;
  states = list(state) ; {
  let attr, i = attr_i in
  ContextData {
    scope_decl_context_item_name = i;
    scope_decl_context_item_attribute = attr;
    scope_decl_context_item_parameters =
      Option.map
        (Mark.map
           (List.map (fun (lbl, (base_t, m)) -> lbl, (Base base_t, m))))
        args;
    scope_decl_context_item_typ =
      type_from_args args (Condition, pos_condition);
    scope_decl_context_item_states = states;
  }
}

let enum_decl_line :=
| ALT ; c = uident ;
  t = option(preceded(CONTENT,posattr(typ))) ; {
  {
    enum_decl_case_name = c;
    enum_decl_case_typ =
      Option.map (fun (t, t_pos) ->  Base t, t_pos) t;
  }
}

let var_content ==
| ~ = attr(lident) ; CONTENT ; ty = posattr(typ) ; <>
let depends_stance ==
| DEPENDS ; args = separated_nonempty_list(COMMA,var_content) ; {
  Some (args, get_pos $sloc)
}
| DEPENDS ; LPAREN ; args = separated_nonempty_list(COMMA,var_content) ; RPAREN ; {
  Some (args, get_pos $sloc)
}
| { None }

let code_item :=
| SCOPE ; c = uident ;
  e = option(preceded(UNDER_CONDITION,expression)) ;
  COLON ; items = scope_item_list ; {
  let items, pending_attrs = items in
  ScopeUse {
    scope_use_name = c;
    scope_use_condition = e;
    scope_use_items = items;
  }, pending_attrs
}
| DECLARATION ; STRUCT ; c = attr(uident) ;
  COLON ; scopes = list_with_attr(struct_scope) ; {
  let scopes, pending_attrs = scopes in
  StructDecl {
    struct_decl_name = c;
    struct_decl_fields =
      List.map (fun (field, pos) ->
          let pos_noattr, set_attrs = move_attrs ~from:pos in
          { field with struct_decl_field_name = set_attrs field.struct_decl_field_name },
          pos_noattr)
        scopes;
  }, pending_attrs
} %prec top_decl
| DECLARATION ; SCOPE ; c = uident ;
  COLON ; context = list_with_attr(scope_decl_item) ; {
  let context, pending_attrs = context in
  ScopeDecl {
    scope_decl_name = c;
    scope_decl_context =
      List.map (fun (ctx, pos) ->
          let pos_noattr, set_attrs = move_attrs ~from:pos in
          (match ctx with
           | ContextData d ->
               ContextData { d with scope_decl_context_item_name =
                             set_attrs d.scope_decl_context_item_name }
           | ContextScope s ->
               ContextScope { s with scope_decl_context_scope_name =
                             set_attrs s.scope_decl_context_scope_name }),
          pos_noattr)
        context;
  }, pending_attrs
} %prec top_decl
| DECLARATION ; ENUM ; c = uident ;
  COLON ; cases = list_with_attr(enum_decl_line) ; {
  let cases, pending_attrs = cases in
  EnumDecl {
    enum_decl_name = c;
    enum_decl_cases =
      List.map (fun (case, pos) ->
          let pos_noattr, set_attrs = move_attrs ~from:pos in
          { case with enum_decl_case_name = set_attrs case.enum_decl_case_name },
          pos_noattr)
        cases;
  }, pending_attrs
} %prec top_decl
| DECLARATION ; name = lident ;
  CONTENT ; ty = addpos(typ) ;
  args = depends_stance ;
  topdef_expr = option(opt_def) ; {
  Topdef {
    topdef_name = name;
    topdef_args = args;
    topdef_type = type_from_args args ty;
    topdef_expr;
  }, []
}
| DECLARATION ; TYPE; name = uident ; COLON ; EXTERNAL ; {
  AbstractTypeDecl name, []
}

let opt_def ==
| DEFINED_AS; expression

let code ==
| items = list_with_attr(code_item) ; {
  let items = no_trailing_attrs items in
  List.rev @@ no_trailing_attrs @@
  List.fold_left (fun (acc, pending_attrs) ((item, trailing_attrs), pos) ->
    warn_misaligned_attrs ~item_pos:pos pending_attrs;
    let pos = Pos.add_attrs pos pending_attrs in
    let pos_noattr, set_attrs = move_attrs ~from:pos in
    let item =
      match item with
      | ScopeUse su -> ScopeUse { su with scope_use_name = set_attrs su.scope_use_name }
      | StructDecl sd -> StructDecl { sd with struct_decl_name = set_attrs sd.struct_decl_name }
      | ScopeDecl sd -> ScopeDecl { sd with scope_decl_name = set_attrs sd.scope_decl_name }
      | EnumDecl ed -> EnumDecl { ed with enum_decl_name = set_attrs ed.enum_decl_name }
      | AbstractTypeDecl ad -> AbstractTypeDecl (set_attrs ad)
      | Topdef td -> Topdef { td with topdef_name = set_attrs td.topdef_name }
    in
    (item, pos_noattr) :: acc, trailing_attrs
  ) ([], []) items
}

let metadata_block :=
| BEGIN_METADATA ; option(law_text) ;
  ~ = code ;
  text = END_CODE ; {
  (code, (text, get_pos $sloc))
}

let law_heading :=
| headings = nonempty_list(addpos(LAW_HEADING)) ; {
  let rec collapse = function
    | ((title1, id1, arch1, level1), pos1) ::
      ((title2, id2, arch2, level2), pos2) :: r
      when level1 = level2 ->
        let h =
          title1 ^ " " ^ title2,
          (match id2 with None -> id1 | some -> some),
          arch1 || arch2,
          level1
        in
        collapse ((h, Pos.join pos1 pos2) :: r)
    | h :: r -> h :: collapse r
    | [] -> []
  in
  List.map (fun (h, pos) -> Parser_state.new_heading h pos) (collapse headings)
  |> List.rev |> List.hd
}

let law_text :=
| lines = nonempty_list(LAW_TEXT) ; { String.trim (String.concat "" lines) }

let directive :=
| LAW_INCLUDE ; COLON ;
  args = nonempty_list(DIRECTIVE_ARG) ;
  page = option(AT_PAGE) ; {
  let filename = String.trim (String.concat "" args) in
  let pos = get_pos $sloc in
  let jorftext = Re.Pcre.regexp "(JORFARTI\\d{12}|LEGIARTI\\d{12}|CETATEXT\\d{12})" in
  if Re.Pcre.pmatch ~rex:jorftext filename && page = None then
    LawInclude (Ast.LegislativeText (filename, pos))
  else if Filename.extension filename = ".pdf" || page <> None then
    LawInclude (Ast.PdfFile ((filename, pos), page))
  else
    LawInclude (Ast.CatalaFile (filename, pos))
}
| MODULE_DEF ; module_name = addpos(DIRECTIVE_ARG) ;
  ext = option (EXTERNAL) ; {
  ModuleDef { module_name; module_is_external = ext <> None }
}
| MODULE_USE ; m = addpos(DIRECTIVE_ARG) ;
  alias = option (preceded(MODULE_ALIAS,addpos(DIRECTIVE_ARG))) ; {
  ModuleUse (m, alias)
}

let source_file_item :=
| text = law_text ; { LawText text }
| LINESKIP ; { LawText "" }
| BEGIN_CODE ;
  ~ = code ;
  text = END_CODE ; {
  CodeBlock { code; source = (text, get_pos $sloc); is_metadata = false }
}
| heading = law_heading ; {
  LawHeading (heading, [])
}
| code = metadata_block ; {
  let (code, source) = code in
  CodeBlock { code; source; is_metadata = true }
}
| BEGIN_DIRECTIVE ; ~ = directive ; END_DIRECTIVE ; { directive }

let source_file :=
| hd = source_file_item ; tl = source_file ; { hd::tl }
| EOF ; { [] }
