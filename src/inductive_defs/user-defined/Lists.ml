(** Definitions of parametric list predicates. *)

open SL_builtins
open MemoryModel

module ID = InductiveDefinition
include ID

let mk_name kind structure fields =
  let fields = List.map Field.get_name fields in
  String.concat "__" @@ kind :: StructDef.get_name structure :: fields

(** TODO: simplify *)

(** Fields of the structure that are not links *)
let data_fields structure links =
  let mem field = List.exists (Field.equal field) in
  let fields = StructDef.get_fields structure in
  assert (List.for_all (fun link -> mem link fields) links);
  List.filter (fun field -> not @@ mem field links) fields

(** Existentially quantify terms of given sorts and data of a list node. The function [fn]
    gets the quantified terms and a constructor of the node with given values of links. *)
let mk_case structure links fn =
  let sorts = List.map Field.get_sort links in
  let data = data_fields structure links in
  SL.mk_exists' (sorts @ List.map Field.get_sort data) (fun terms ->
    let terms, data_terms = List.take (List.length sorts) terms, List.drop (List.length sorts) terms in
    let mk_node x link_terms =
      let values = List.combine (links @ data) (link_terms @ data_terms) in
      let value field = snd @@ List.find (fun (field', _) -> Field.equal field field') values in
      SL.mk_pto_struct x structure @@ List.map value (StructDef.get_fields structure)
    in
    fn terms mk_node
  )

(** {1 Singly-linked lists} *)

let ls ?(structure=struct_ls) ?(next=ls_next) () =
  let name = mk_name "ls" structure [next] in
  let sort = Field.get_sort next in
  let header = SL.Variable.mk_list sort ["x"; "y"] in
  let [x; y] = List.map SL.Term.of_var header in
  ID.mk name header @@
    SL.mk_or [
      SL.mk_eq [x; y];
      mk_case structure [next] (fun [n] mk_pto ->
        SL.mk_star [
          SL.mk_distinct [x; y];
          mk_pto x [n];
          SL.mk_predicate name [n; y]
    ])]

let ls_2plus ?(structure=struct_ls) ?(next=ls_next) () =
  let name = mk_name "ls_2plus" structure [next] in
  let name_aux = mk_name "ls" structure [next] in
  let sort = Field.get_sort next in
  let header = SL.Variable.mk_list sort ["x"; "y"] in
  let [x; y] = List.map SL.Term.of_var header in
  ID.mk name header @@
    mk_case structure [next] (fun [n] mk_node ->
      SL.mk_star [
        mk_node x [n];
        SL.mk_distinct [x; n; y];
        SL.mk_predicate name_aux [n; y];
    ])

(** {1 Doubly-linked lists} *)

let dls ?(structure=struct_dls) ?(next=dls_next) ?(prev=dls_prev) () =
  let sort_next = Field.get_sort next in
  let sort_prev = Field.get_sort prev in
  assert (Sort.equal sort_next sort_prev);
  let name = mk_name "dls" structure [next; prev] in
  let header = SL.Variable.mk_list sort_next ["x"; "y"; "xp"; "yp"] in
  let [x; y; x'; y'] = List.map SL.Term.of_var header in
  ID.mk name header @@
    SL.mk_or [
      SL.mk_and [SL.mk_eq2 x y; SL.mk_eq2 x' y'];
      mk_case structure [next; prev] (fun [n; _] mk_node ->
        SL.mk_star [
          SL.mk_distinct2 x y;
          SL.mk_distinct2 x' y';
          mk_node x [n; y'];
          SL.mk_predicate name [n; y; x'; x]
    ])]

let dls_simple ?(structure=struct_dls) ?(next=dls_next) ?(prev=dls_prev) () =
  let sort_next = Field.get_sort next in
  let sort_prev = Field.get_sort prev in
  assert (Sort.equal sort_next sort_prev);
  let name = mk_name "dls_simple" structure [next; prev] in
  let header = SL.Variable.mk_list sort_next ["x"; "y"; "yp"] in
  let [x; y; y'] = List.map SL.Term.of_var header in
  ID.mk name header @@
    SL.mk_or [
      SL.mk_eq2 x y;
      mk_case structure [next; prev] (fun [n; _] mk_node ->
        SL.mk_star [
          SL.mk_distinct2 x y;
          mk_node x [n; y'];
          SL.mk_predicate name [n; y; x]
    ])]

let dls_simple_2plus ?(structure=struct_dls) ?(next=dls_next) ?(prev=dls_prev) () =
  let sort_next = Field.get_sort next in
  let sort_prev = Field.get_sort prev in
  assert (Sort.equal sort_next sort_prev);
  let name = mk_name "dls_simple_2plus" structure [next; prev] in
  let name_aux = mk_name "dls_simple" structure [next; prev] in
  let header = SL.Variable.mk_list sort_next ["x"; "y"; "yp"] in
  let [x; y; y'] = List.map SL.Term.of_var header in
  ID.mk name header @@
      mk_case structure [next; prev] (fun [n; _] mk_node ->
        SL.mk_star [
          SL.mk_distinct [x; y; n];
          mk_node x [n; y'];
          SL.mk_predicate name_aux [n; y; x]
      ])

(** Doubly-linked list of length 3+ *)
let dls_3plus ?(structure=struct_dls) ?(next=dls_next) ?(prev=dls_prev) () =
  let name = mk_name "dls_3plus" structure [next; prev] in
  let name_aux = mk_name "dls" structure [next; prev] in
  let sort_next = Field.get_sort next in
  let sort_prev = Field.get_sort prev in
  assert (Sort.equal sort_next sort_prev);
  let header = SL.Variable.mk_list sort_next ["x"; "y"; "xp"; "yp"] in
  let [x; y; x'; y'] = List.map SL.Term.of_var header in
  ID.mk name header @@
    mk_case structure [next; prev] (fun [n; _] mk_node ->
      SL.mk_star [
        mk_node x [n; y'];
        SL.mk_distinct2 x y;
        SL.mk_distinct2 x' y';
        SL.mk_distinct2 n x';
        SL.mk_distinct2 x x';
        SL.mk_predicate name_aux [n; y; x'; x];
    ])

(** {1 Nested lists} *)

let nls ?(structure=struct_nls) ?(top=nls_top) ?(next=nls_next) ls =
  let name = mk_name "nls" structure [top; next] in
  let ls_sort = Field.get_sort next in
  let nls_sort = Field.get_sort top in
  let header = SL.Variable.mk_list nls_sort ["x"; "y"] @ [SL.Variable.mk "z" ls_sort] in
  let [x; y; z] = List.map SL.Term.of_var header in
  ID.mk name header @@
    SL.mk_or [
      SL.mk_eq [x; y];
      mk_case structure [top; next] (fun [t; n] mk_node ->
        SL.mk_star [
          SL.mk_distinct [x; y];
          mk_node x [t; n];
          SL.mk_predicate name [t; y; z];
          ID.mk_call ls [n; z];
    ])]

let nls_2plus ?(structure=struct_nls) ?(top=nls_top) ?(next=nls_next) ls =
  let name = mk_name "nls_2plus" structure [top; next] in
  let name_aux = mk_name "nls" structure [top; next] in
  let ls_sort = Field.get_sort next in
  let nls_sort = Field.get_sort top in
  let header = SL.Variable.mk_list nls_sort ["x"; "y"] @ [SL.Variable.mk "z" ls_sort] in
  let [x; y; z] = List.map SL.Term.of_var header in
  ID.mk name header @@
    mk_case structure [top; next] (fun [t; n] mk_node ->
      SL.mk_star [
        mk_node x [t; n];
        SL.mk_distinct [x; y; t];
        SL.mk_predicate name_aux [t; y; z];
        ID.mk_call ls [n; z];
    ])
