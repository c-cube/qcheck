open Ppxlib
module G = QCheck_generators
module O = G.Observable

(** {1. ppx_deriving_qcheck} *)

(** ppx_deriving_qcheck is a ppx deriver for QCheck generators. It does a
    traversal map on type declarations annoted with [QCheck].

    Example:
    {[
    module Tree : sig
      type t
      val gen_sized : int -> t QCheck.Gen.t
      val gen : t QCheck.Gen.t
      val arb_sized : int -> t QCheck.arbitrary
      val arb : t QCheck.arbitrary
    end = struct
      type t = Leaf | Node of int * t * t
      [@@deriving qcheck]
    end
    ]}
*)

(** {2. Misc. helpers} *)

(** [name s] produces the generator name based on [s] *)
let name ?(sized = false) s =
  let prefix = "gen" in
  (match s with "t" -> prefix | s -> prefix ^ "_" ^ s) ^
    (if sized then "_sized" else "")

(** [pat ~loc s] creates a pattern for a generator based on {!name}. *)
let pat ~loc ?sized s =
  let (module A) = Ast_builder.make loc in
  let s = name ?sized s in
  A.pvar s

(** [name_gen_to_arb name] creates the arb name based on the generator [name] *)
let name_gen_to_arb = function
  | "gen" -> "arb"
  | name ->
     let n = String.length name in
     let suffix = String.sub name 3 (n - 3) in
     "arb" ^ suffix

(** [pattern_name pat] tries to find the [pattern] name. *)
let pattern_name pat : string =
  let loc = pat.ppat_loc in
  match pat.ppat_desc with
  | Ppat_var var -> var.txt
  | _ ->
     Ppxlib.Location.raise_errorf ~loc
       "Could not extract name from this pattern"

(** [args_and_body expr] extracts the args used in [expr] with
    the actual body using these args. *)
let rec args_and_body expr : (string list * expression) =
  match expr.pexp_desc with
  | Pexp_function (fargs, _constraint, Pfunction_body expr) ->
     let (args, body) = args_and_body expr in
     let pats =
       List.filter_map (function
         | { pparam_desc = Pparam_val (Nolabel, _, p); _ } -> Some (pattern_name p)
         | _ -> None
       ) fargs
     in
     (pats @ args, body)
  | _ -> ([], expr)

(** {2. Recursive generators} *)

(** Recursive generators must be treated separatly:

    {[
    type 'a list = Cons of 'a * 'a list | Nil
    ]}

    becomes:

    {[
    let rec gen_list_sized gen_a n =
      match n with
      | 0 -> pure Nil
      | n -> map2 (fun x xs -> Cons (x, xs) gen_a (gen_list_sized gen_a (n/2))

    let gen_list_sized gen_a = sized @@ (gen_list_sized gen_a)
    ]}

    In the basic derivation {[ 'a list ]} would be translated to {[gen_list]}.
    However, we want the generator to call itsef.
 *)

module Env = struct
  (** [env] contains:
      - the list of recursive types during the derivation
      - the list of types to derive (i.e. mutual types)
      - the current type to derive
      - the generator names of the current type parameters

      It also contains the current version of QCheck we derive  *)
  type env = {
      version : [`QCheck | `QCheck2];
      rec_types : string list;
      curr_types : string list;
      curr_type : string;
      tyvars : (string * string) list;
    }

  let is_rec env x = List.mem x env.rec_types

  (** [tyvar_name env s] is the name of the generator bound for the type
      parameter ['s] *)
  let tyvar_name env s =
    match List.assoc_opt s env.tyvars with
    | Some n -> n
    | None -> name s

  let get_version env = env.version
end

let rec longident_to_str = function
  | Lident s -> s
  | Ldot (lg, s) -> Printf.sprintf "%s.%s" (longident_to_str lg) s
  | Lapply (lg1, lg2) ->
      Printf.sprintf "%s %s" (longident_to_str lg1) (longident_to_str lg2)

let rec is_rec_typ env = function
  | { ptyp_desc = Ptyp_constr ({ txt = x; _ }, args); _ } ->
     List.exists (fun typ_name -> longident_to_str x = typ_name) env.Env.curr_types ||
     List.exists (is_rec_typ env) args
  | { ptyp_desc = Ptyp_tuple xs; _ } -> List.exists (is_rec_typ env) xs
  | { ptyp_desc = Ptyp_variant (rws, _, _); _ } ->
     List.exists (is_rec_row_field env) rws
  | _ -> false

and is_rec_row_field env rw =
  match rw.prf_desc with
  | Rtag (lab, _, cts) ->
     List.exists (fun typ_name -> lab.txt = typ_name) env.Env.curr_types ||
       List.exists (is_rec_typ env) cts
  | Rinherit ct -> is_rec_typ env ct

let is_rec_constr_decl env cd =
  match cd.pcd_args with
  | Pcstr_tuple cts -> List.exists (is_rec_typ env) cts
  | Pcstr_record ldcls -> List.exists (fun ldcl -> is_rec_typ env ldcl.pld_type) ldcls

(** [is_rec_type_decl env typ] looks for elements of [env.curr_types]
    recursively in [typ]. *)
let is_rec_type_decl env typ =
  let in_type_kind =
    match typ.ptype_kind with
    | Ptype_variant cstrs -> List.exists (is_rec_constr_decl env) cstrs
    | _ -> false
  in
  let in_manifest =
    match typ.ptype_manifest with
    | Some x -> is_rec_typ env x
    | None -> false
  in
  in_type_kind || in_manifest


(** is_n_used looks for `n` (size indication) in an expression.

    For instance:
    {[
    type foo = A of bar | B of bar
    and bar = Any
    [@@deriving qcheck]

    let rec gen_sized_foo n =
      let open QCheck.Gen in
      oneof_weighted [
        (map (fun x -> A x) gen_bar);
        (map (fun x -> B x) gen_bar);
        ]
    and gen_bar = p
      let open QCheck.Gen in
      pure Any
    ]}

    The type [foo] is recursive because it has a dependency to [bar] but does
    not use the fuel as there is no "leaves" for this type.

    We begin by looking for occurences of variables `n`, iff we did not find
    any occurences, we replace `n` by `_n` in the generator's parameters. Thus,
    avoiding an unused variable.
 *)
exception N_is_used

class is_n_used (expr : expression) =
object(self)
  inherit Ast_traverse.map as super

  method! expression expr =
    match expr with
    | [%expr n ] ->
       raise N_is_used
    | _ -> super#expression expr

  method go () =
    match self#expression expr |> ignore with
    | exception N_is_used -> true
    | () -> false
end

let is_n_used expr = (new is_n_used expr)#go ()

(** {2. Generator constructors} *)

(** [gen_longident lg args] creates a generator using [lg].

    The longident can either be a:
    - Lident s: We transform to gen_s (or gen if s = "t")
    - Ldot (lg, s): We transform to qualified generator (e.g. B.gen)
*)
let gen_longident ~loc ~env lg args =
  let (module A) = Ast_builder.make loc in
  match lg with
  | Lident s ->
     if Env.is_rec env s then
       name ~sized:true s |> A.evar |>
         Args.apply_args ~loc args |>
         Args.apply_args ~loc [ [%expr (n / 2)] ]
     else
       name s |> A.evar |> Args.apply_args ~loc args
  | Ldot (lg, s) ->
     A.(pexp_ident (Located.mk @@ Ldot (lg, name s))) |>
       Args.apply_args ~loc args
  | Lapply (_, _) -> raise (Invalid_argument "gen received an Lapply")

(** [gen_sized typ_name is_rec to_gen xs] uses [is_rec] to determine recursive
    nodes in [xs].

    If no recursive node is found, the type is _not_ recursive, we build a
    generator using [oneof_weighted].

    However, if recursive nodes are found, we build a tree like generator using
    {!gen_sized}.

    The function is generalized for variants and polymorphic variants:

    {[
    type t = Leaf | Node of int * t * t

    (* or *)

    type t = [`Leaf | `Node of int * t * t]
    ]}

    Therefore, [is_rec] and [to_gen] are different for variants and polymorphic
    variants. *)
let gen_sized ~loc ~env (is_rec : 'a -> bool) (to_gen : 'a -> expression) (xs : 'a list) =
  let (module A) = Ast_builder.make loc in
  let (module G) = G.make (Env.get_version env) in
  let leaves =
    List.filter (fun x -> not (is_rec x)) xs |> List.map to_gen
  in
  let nodes = List.filter is_rec xs in

  if List.length nodes = 0 then
    G.oneof_weighted ~loc (A.elist leaves)
  else if List.length leaves = 0 then
    let nodes = List.map to_gen nodes in
    G.oneof_weighted ~loc (A.elist nodes)
  else
    let nodes = List.map to_gen nodes in
    let leaves = A.elist leaves |> G.oneof_weighted ~loc
    and nodes = A.elist (leaves @ nodes) |> G.oneof_weighted ~loc in
    [%expr
        match n with
        | 0 -> [%e leaves]
        | _ -> [%e nodes]
    ]

(** [gen_tuple ~loc ?f tys] transforms list of type [tys] into a tuple generator.

    [f] can be used to transform tuples, for instance:
    {[
    type t = Foo of int * int
    ]}

    Without [f]:
    {[
    let gen = QCheck.Gen.(map (fun (x, y) -> (x, y)) (pair int int))
    ]}

    With [f], building Foo:
    {[
    let gen = QCheck.Gen.(map (fun (x, y) -> Foo (x, y)) (pair int int))
    ]}
*)
let gen_tuple ~loc ~env ?(f = fun x -> x) tys =
  let tuple = Tuple.from_list tys in
  let gen = Tuple.to_gen ~loc ~version:(Env.get_version env) tuple in
  let expr = Tuple.to_expr ~loc tuple |> f in
  let pat = Tuple.to_pat ~loc tuple in
  G.map ~loc ~version:(Env.get_version env) pat expr gen

(** [gen_record loc gens ?f label_decls] transforms [gens] and [label_decls] to
    a record generator.

    Similarly to {!gen_tuple}, we can use [f] to transform records, for instance:
    {[
    type t = Foo of { left : int; right : int }
    ]}

    Without [f]:
    {[
    let gen = QCheck.Gen.(map (fun (x, y) -> {left = x; right = y}) (pair int int))
    ]}

    With [f], building Foo:
    {[
    let gen = QCheck.Gen.(map (fun (x, y) -> Foo {left = x; right = y}) (pair int int))
    ]}

*)
let gen_record ~loc ~env ~gens ?(f = fun x -> x) xs =
  let (module A) = Ast_builder.make loc in
  let tuple = Tuple.from_list gens in
  let gen = Tuple.to_gen ~loc ~version:(Env.get_version env) tuple in
  let pat = Tuple.to_pat ~loc tuple in
  (* TODO: this should be handled in {!Tuple} *)
  let gens =
    List.mapi
      (fun i _ ->
        let s = Printf.sprintf "gen%d" i in
        A.evar s)
      gens
  in
  let fields =
    List.map2
      (fun { pld_name; _ } value ->
        (A.Located.mk @@ Lident pld_name.txt, value))
      xs gens
  in
  let expr = A.pexp_record fields None |> f in

  G.map ~loc ~version:(Env.get_version env) pat expr gen

(** {2. Core derivation} *)

(** [gen_from_type typ] performs the AST traversal and derivation to qcheck generators *)
let rec gen_from_type ~loc ~env typ =
  let (module G) = G.make (Env.get_version env) in
  Option.value (Attributes.gen typ)
    ~default:
      (match typ with
      | [%type: unit] -> G.unit loc
      | [%type: int] -> G.int loc
      | [%type: string] | [%type: String.t] -> G.string loc
      | [%type: char] -> G.char loc
      | [%type: bool] -> G.bool loc
      | [%type: float] -> G.float loc
      | [%type: int32] | [%type: Int32.t] -> G.int32 loc
      | [%type: int64] | [%type: Int64.t] -> G.int64 loc
      | [%type: [%t? typ] option] -> G.option ~loc (gen_from_type ~loc ~env typ)
      | [%type: [%t? typ] list] -> G.list ~loc (gen_from_type ~loc ~env typ)
      | [%type: [%t? typ] array] -> G.array ~loc (gen_from_type ~loc ~env typ)
      | { ptyp_desc = Ptyp_tuple typs; _ } ->
          let tys = List.map (gen_from_type ~loc ~env) typs in
          gen_tuple ~loc ~env tys
      | { ptyp_desc = Ptyp_constr ({ txt = ty; _ }, args); _ } ->
          let args = List.map (gen_from_type ~loc ~env) args in
          gen_longident ~loc ~env ty args
      | { ptyp_desc = Ptyp_var s; _ } ->
          Ast_builder.Default.evar ~loc (Env.tyvar_name env s)
      | { ptyp_desc = Ptyp_variant (rws, _, _); _ } ->
          gen_from_variant ~loc ~env rws
      | { ptyp_desc = Ptyp_arrow (_, left, right); _ } ->
          gen_from_arrow ~loc ~env left right
      | _ ->
          Ppxlib.Location.raise_errorf ~loc
            "This type is not supported in ppx_deriving_qcheck")

and gen_from_constr ~loc ~env { pcd_name; pcd_args; pcd_attributes; _ } =
  let (module A) = Ast_builder.make loc in
  let constr_decl =
    A.constructor_declaration ~name:pcd_name ~args:pcd_args ~res:None
  in
  let mk_constr expr = A.econstruct constr_decl (Some expr) in
  let weight = Attributes.weight pcd_attributes in
  let gen =
    match pcd_args with
    | Pcstr_tuple [] | Pcstr_record [] ->
        G.pure ~loc ~version:(Env.get_version env) @@ A.econstruct constr_decl None
    | Pcstr_tuple xs ->
        let tys = List.map (gen_from_type ~loc ~env) xs in
        gen_tuple ~loc ~env ~f:mk_constr tys
    | Pcstr_record xs ->
        let tys = List.map (fun x -> gen_from_type ~loc ~env x.pld_type) xs in
        gen_record ~loc ~env ~f:mk_constr ~gens:tys xs
  in

  A.pexp_tuple [ Option.value ~default:[%expr 1] weight; gen ]

and gen_from_variant ~loc ~env rws =
  let (module A) = Ast_builder.make loc in
  let (module G) = G.make (Env.get_version env) in
  let is_rec = is_rec_row_field env in
  let to_gen (row : row_field) : expression =
    let w =
      Attributes.weight row.prf_attributes |> Option.value ~default:[%expr 1]
    in
    let gen =
      match row.prf_desc with
      | Rinherit typ -> gen_from_type ~loc ~env typ
      | Rtag (label, _, []) ->
         G.pure ~loc @@ A.pexp_variant label.txt None
      | Rtag (label, _, typs) ->
          let f expr = A.pexp_variant label.txt (Some expr) in
          gen_tuple ~loc ~env ~f (List.map (gen_from_type ~loc ~env) typs)
    in
    [%expr [%e w], [%e gen]]
  in
  let gen = gen_sized ~loc ~env is_rec to_gen rws in
  let typ_t = A.ptyp_constr (A.Located.mk @@ Lident env.curr_type) [] in
  let typ_gen = A.Located.mk G.ty in
  let typ = A.ptyp_constr typ_gen [ typ_t ] in
  [%expr ([%e gen] : [%t typ])]

and gen_from_arrow ~loc ~env left right =
  let (module Gen) = G.make (Env.get_version env) in
  let open Gen.Observable in
  let rec observable = function
    | [%type: unit] -> unit loc
    | [%type: bool] -> bool loc
    | [%type: int] -> int loc
    | [%type: float] -> float loc
    | [%type: string] -> string loc
    | [%type: char] -> char loc
    | [%type: [%t? typ] option] -> option ~loc (observable typ)
    | [%type: [%t? typ] array] -> array ~loc (observable typ)
    | [%type: [%t? typ] list] -> list ~loc (observable typ)
    | { ptyp_desc = Ptyp_tuple xs; _ } ->
        let obs = List.map observable xs in
        Tuple.from_list obs |> Tuple.to_obs ~version:(Env.get_version env) ~loc
    | { ptyp_loc = loc; _ } ->
        Ppxlib.Location.raise_errorf ~loc
          "This type is not supported in ppx_deriving_qcheck"
  in
  let rec aux = function
    | { ptyp_desc = Ptyp_arrow (_, x, xs); _ } ->
        let res, xs = aux xs in
        let obs = observable x in
        (res, [%expr [%e obs] @-> [%e xs]])
    | x -> (gen_from_type ~loc ~env x, [%expr o_nil])
  in
  let gen, right = aux right in
  let left = observable left in
  fun_nary ~loc left right gen

(** [type_constr_names td] lists the unqualified type constructors that
    appear in [td] *)
let type_constr_names td =
  let collect = object
    inherit [string list] Ast_traverse.fold as super
    method! core_type typ acc =
      let acc =
        match typ.ptyp_desc with
        | Ptyp_constr ({ txt = Lident s; _ }, _) -> s :: acc
        | _ -> acc
      in
      super#core_type typ acc
  end in
  collect#type_declaration td []

(** [tyvar_names env td tyvars] chooses the generator names of the type
    parameters [tyvars] of [td].

    The parameter ['a] is usually bound to [gen_a], but this name is already
    used for the type [a]. When [td] refers to such a type, as in
    [type 'a t = 'a * a], the parameter gets a fresh name. *)
let tyvar_names env td tyvars =
  let types = type_constr_names td @ env.Env.curr_types in
  let taken =
    List.map name types @ List.map (name ~sized:true) types
  in
  let defaults = List.map name tyvars in
  let rec fresh n =
    if List.mem n taken || List.mem n defaults then fresh (n ^ "'") else n
  in
  List.map
    (fun s ->
      let n = name s in
      (s, if List.mem n taken then fresh (n ^ "'") else n))
    tyvars

(** [gen_from_type_declaration loc td] creates a generator from the type declaration.

    It returns either `Recursive or `Normal.

    - `Normal of expression:
    The derived generator is not recursive, we return only the generator.

    - `Recursive of expression * expression
    The derived generator was recursive (i.e. val gen : n -> t Gen.t), we return
    the sized generator version, and a normal generator using this last with
    [Gen.sized].
*)
let gen_from_type_declaration ~loc ~env td =
  let (module A) = Ast_builder.make loc in
  let ty = env.Env.curr_type in
  let is_rec = Env.is_rec env ty in

  let tyvars =
    List.map
      (fun (typ, _) ->
        match typ.ptyp_desc with
        | Ptyp_var s -> s
        | _ -> assert false)
      td.ptype_params
  in
  let env = { env with Env.tyvars = tyvar_names env td tyvars } in
  let args =
    List.map
      (fun s ->
        let n = Env.tyvar_name env s in
        (A.pvar n, A.evar n))
      tyvars
  in
  let (args_pat, args_expr) = List.split args in

  let gen =
    match td.ptype_kind with
    | Ptype_variant xs ->
        let is_rec cd = is_rec_constr_decl env cd in
        gen_sized ~loc ~env is_rec (gen_from_constr ~loc ~env) xs
    | Ptype_record xs ->
        let gens = List.map (fun x -> gen_from_type ~loc ~env x.pld_type) xs in
        gen_record ~loc ~env ~gens xs
    | _ ->
        let typ = Option.get td.ptype_manifest in
        gen_from_type ~loc ~env typ
  in

  let pat_gen = pat ~loc ty in
  if not is_rec then
    let gen = Args.curry_args ~loc args_pat gen in
    `Normal [%stri let [%p pat_gen] = [%e gen]]
  else
    let args =
      if is_n_used gen then args_pat @ [A.pvar "n"]
      else args_pat @ [A.pvar "_n"]
    in
    let gen = Args.curry_args ~loc args gen in
    let pat_gen_sized = pat ~loc ~sized:true ty in
    let gen_sized = name ~sized:true ty |> A.evar in
    let gen_normal =
      Args.curry_args ~loc args_pat
        (G.sized ~loc ~version:(Env.get_version env) (Args.apply_args ~loc args_expr gen_sized))
    in
    `Recursive (
        [%stri let rec [%p pat_gen_sized] = [%e gen]],
        [%stri let [%p pat_gen] = [%e gen_normal]]
      )

let mutually_recursive_gens ~loc gens =
  let (module A) = Ast_builder.make loc in
  let to_mutualize_gens =
    List.map (function
        | `Recursive (x, _) -> x
        | `Normal x -> x) gens
  in
  let normal_gens =
    List.filter_map (function
        | `Recursive (_, x) -> Some x
        | `Normal _ -> None) gens
  in
  let gens =
    List.map (function
        | [%stri let [%p? pat] = [%e? expr]]
          | [%stri let rec [%p? pat] = [%e? expr]] ->
           A.value_binding ~pat ~expr
        | _ -> assert false) to_mutualize_gens
  in
  let mutual_gens = A.pstr_value Recursive gens in
  mutual_gens :: normal_gens

(** [derive_gens ~version ~loc xs] creates generators for type declaration in [xs].

    The generators can either be [QCheck.Gen.t] or [QCheck2.Gen.t] based on
    [version]. *)
let derive_gens ~version ~loc (xs : rec_flag * type_declaration list) : structure =
  let add_if_rec env typ x =
    if is_rec_type_decl env typ then
      Env.{ env with rec_types = x :: env.rec_types}
    else env
  in
  match xs with
  | (_, [ x ]) ->
     let typ_name = x.ptype_name.txt in
     let env = Env.{ curr_type = typ_name; rec_types = []; curr_types = [typ_name]; tyvars = []; version } in
     let env = add_if_rec env x typ_name in
     (match gen_from_type_declaration ~loc ~env x with
      | `Recursive (gen_sized, gen) -> [gen_sized; gen]
      | `Normal gen -> [gen])
  | _, xs ->
     let typ_names = List.map (fun x -> x.ptype_name.txt) xs in
     let env = Env.{ curr_type = ""; rec_types = typ_names; curr_types = typ_names; tyvars = []; version } in
     let gens =
       List.map (fun x ->
           let env = { env with curr_type = x.ptype_name.txt }in
           gen_from_type_declaration ~loc ~env x) xs
     in
     mutually_recursive_gens ~loc gens

(** [derive_arb gen] creates an arbitrary declaration based on [gen]. We call
    QCheck.make on the derived generator..

    It fetches the generator name and its parameters.

    e.g.
    {[
    type 'a list = Cons of 'a * 'a list | Nil
    [@@deriving qcheck]

    (* produces => *)

    let rec gen_list_sized gen_a =
      match n with
      | ...

    let gen_list_gen_a = QCheck.Gen.sized @@ (gen_list_sized gen_a)

    let arb_list_sized gen_a = QCheck.make @@ (gen_list_sized gen_a)

    let arb_list gen_a = QCheck.make @@ (gen_list gen_a)
    ]}
*)
let derive_arb gen =
  let loc = gen.pstr_loc in
  let (module A) = Ast_builder.make loc in
  let (args, body, gen_name) =
    match gen with
    | [%stri let [%p? pat] = [%e? body]]
    | [%stri let rec [%p? pat] = [%e? body]] ->
       let (args, body) = args_and_body body in
       let gen_name = pattern_name pat in
       (args, body, gen_name)
    | _ -> assert false
  in
  let args_pat = List.map A.pvar args in
  let args_expr = List.map A.evar args in

  let arb_pat = A.pvar (name_gen_to_arb gen_name) in
  let body =
    match body with
    | [%expr QCheck.sized @@ [%e? _]] ->
       A.evar gen_name |>
         Args.apply_args ~loc args_expr |>
         fun e -> [%expr QCheck.make @@ [%e e]]
    | _ ->
       A.evar gen_name |>
         Args.apply_args ~loc args_expr
  in
  let body = Args.curry_args ~loc args_pat [%expr QCheck.make @@ [%e body]] in
  [%stri let [%p arb_pat] = [%e body]]

let derive_arbs ~loc xs =
  let gens = derive_gens ~loc ~version:`QCheck xs in
  (* When generators are mutual, they are nested in a {[ let rec gen = ... and gen .. ]},
     we want an arbitrary for each generator, so, we flatten them in a list. *)
  let flatten_gens =
    List.fold_right (fun gen acc ->
        match gen.pstr_desc with
        | Pstr_value (_, vbs) ->
           List.map (fun vb -> [%stri let [%p vb.pvb_pat] = [%e vb.pvb_expr]]) vbs @ acc
        | _ -> gen :: acc
      ) gens []
  in
  gens @ List.map derive_arb flatten_gens

(** {2. Signature derivation} *)

(** [derive_gen_sigs ~version ~loc xs] creates generator signatures for type
    declarations in [xs]. The signatures can either use [QCheck.Gen.t] or
    [QCheck2.Gen.t] based on [version]. *)
let derive_gen_sigs ~version ~loc ((_rf, tds) : rec_flag * type_declaration list) : signature =
  let (module A) = Ast_builder.make loc in
  let gen_t = G.ty version in
  let sig_of_td td =
    let ty_name = td.ptype_name.txt in
    let gen_name = name ty_name in
    let params = List.map fst td.ptype_params in
    let applied_type =
      A.ptyp_constr (A.Located.mk (Lident ty_name)) params
    in
    let return_type =
      A.ptyp_constr (A.Located.mk gen_t) [applied_type]
    in
    let gen_type =
      List.fold_right (fun param acc ->
        A.ptyp_arrow Nolabel (A.ptyp_constr (A.Located.mk gen_t) [param]) acc
      ) params return_type
    in
    A.psig_value
      (A.value_description ~name:(A.Located.mk gen_name) ~type_:gen_type ~prim:[])
  in
  List.map sig_of_td tds

(** [derive_arb_sigs ~loc xs] creates generator and arbitrary signatures for
    type declarations in [xs].
    These only apply to the [QCheck] module that has these two generator types. *)
let derive_arb_sigs ~loc ((_rf, tds) as xs) : signature =
  let gen_sigs = derive_gen_sigs ~version:`QCheck ~loc xs in
  let (module A) = Ast_builder.make loc in
  let gen_t = G.ty `QCheck in
  let arb_t = Ldot (Lident "QCheck", "arbitrary") in
  let arb_sig_of_td td =
    let ty_name = td.ptype_name.txt in
    let arb_name = name_gen_to_arb (name ty_name) in
    let params = List.map fst td.ptype_params in
    let applied_type =
      A.ptyp_constr (A.Located.mk (Lident ty_name)) params
    in
    let return_type =
      A.ptyp_constr (A.Located.mk arb_t) [applied_type]
    in
    let arb_type =
      List.fold_right (fun param acc ->
        A.ptyp_arrow Nolabel (A.ptyp_constr (A.Located.mk gen_t) [param]) acc
      ) params return_type
    in
    A.psig_value
      (A.value_description ~name:(A.Located.mk arb_name) ~type_:arb_type ~prim:[])
  in
  gen_sigs @ List.map arb_sig_of_td tds

(** {2. Ppxlib machinery} *)

let create_gens version ~ctxt (decls : rec_flag * type_declaration list) : structure =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  derive_gens ~version ~loc decls

let create_arbs ~ctxt (decls : rec_flag * type_declaration list) : structure =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  derive_arbs ~loc decls

let create_gen_sigs version ~ctxt (decls : rec_flag * type_declaration list) : signature =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  derive_gen_sigs ~version ~loc decls

let create_arb_sigs ~ctxt (decls : rec_flag * type_declaration list) : signature =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  derive_arb_sigs ~loc decls

let gen_expander_qcheck = Deriving.Generator.V2.make_noarg create_arbs

let gen_expander_qcheck2 = Deriving.Generator.V2.make_noarg (create_gens `QCheck2)

let sig_expander_qcheck = Deriving.Generator.V2.make_noarg create_arb_sigs

let sig_expander_qcheck2 = Deriving.Generator.V2.make_noarg (create_gen_sigs `QCheck2)

let _ = Deriving.add "qcheck"
    ~str_type_decl:gen_expander_qcheck
    ~sig_type_decl:sig_expander_qcheck

let _ = Deriving.add "qcheck2"
    ~str_type_decl:gen_expander_qcheck2
    ~sig_type_decl:sig_expander_qcheck2
