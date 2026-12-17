(* Set encoding based on bitvectors.
 *
 * Author: Tomas Dacik (xdacik00@fit.vutbr.cz), 2022 *)

module BV = Bitvector

open SMT

(* === Implementation of set interface === *)

let name = "bitvectors"

let mk_var = Variable.mk
let mk_fresh_var = Variable.mk_fresh

let get_elem_sort set = get_sort set

let mk_sort sort = sort

let compute_width set_sort = Sort.cardinality @@ Sort.get_dom_sort set_sort

let mk_empty = function
  | Sort.Bitvector n -> Bitvector.mk_zero n
  | other ->
    Exceptions.internal_error "Set encoding: invalid set sort"
      ~details: "Sort of abstract sets needs to be a bitvector sort, instead sort %s is used"

(** Singleton set {x} is represented by `1` shifted to position x. *)
let mk_singleton elem =
  let n = Bitvector.get_width elem in
  Bitvector.mk_shift_left (Bitvector.mk_one n) elem

(** Create representation of set enumeration using bitwise disjunction of bit-vectors
    representing singleton sets. *)
let mk_enumeration sort elems =
  let width = Sort.get_width sort in
  Bitvector.mk_or width (List.map mk_singleton elems)

(** Membership of `elem` in `set` is represented by extracting bit at position `elem`
    and testing it for being 1. *)
let mk_mem elem set = Bitvector.mk_bit_check set elem

let mk_subset set1 set2 =
  let n = Bitvector.get_width set1 in
  let bv_impl = Bitvector.mk_implies set1 set2 in
  mk_eq [bv_impl; Bitvector.mk_full_ones n]

let mk_disjoint set1 set2 =
  let width = Bitvector.get_width set1 in
  let bv_and = Bitvector.mk_and width [set1; set2] in
  mk_eq [bv_and; Bitvector.mk_zero width]

(* TODO: more efficiently? Add bit-disjoint (...) to SMT for easier debugging? *)
let mk_disjoint_list sets =
  List_utils.diagonal_product sets
  |> List.map (fun (set1, set2) -> mk_disjoint set1 set2)
  |> Boolean.mk_and

let mk_union sets sort = Bitvector.mk_or (Sort.get_width sort) sets
let mk_inter sets sort = Bitvector.mk_and (Sort.get_width sort) sets

let mk_diff set1 set2 =
  let width = Bitvector.get_width set1 in
  Bitvector.mk_and width [set1; Bitvector.mk_not set2]

let mk_compl set = Bitvector.mk_not set

let mk_eq_empty set = Bitvector.mk_eq [set; mk_empty (get_sort set)]

let mk_eq_singleton set x = Bitvector.mk_eq [set; mk_singleton x]

let get_elems set = failwith "TODO: get_elems"

let may_disjoint _ _ = true

(* === Implementation of rewritting === *)

let hex_to_bin str = BatString.fold_left (fun acc digit ->
  let bits = match digit with
  | '0' -> "0000"
  | '1' -> "0001"
  | '2' -> "0010"
  | '3' -> "0011"
  | '4' -> "0100"
  | '5' -> "0101"
  | '6' -> "0110"
  | '7' -> "0111"
  | '8' -> "1000"
  | '9' -> "1001"
  | 'a' -> "1010"
  | 'b' -> "1011"
  | 'c' -> "1100"
  | 'd' -> "1101"
  | 'e' -> "1110"
  | 'f' -> "1111"
  | 'x' | '#' -> ""
  | other -> failwith (Format.asprintf "Unexpected hex digit: %c" other)
  in
  acc ^ bits
) "" str

(** Translate a bitstring to the set which it encodes. *)
let inverse_translation (bitstring : String.t) width =
  let acc = Sets.mk_empty (Sort.Bitvector width) in
  let set = match String.get bitstring 1 with
  | 'b' ->
    BatString.fold_lefti
      (fun acc index bit ->
        if bit == '1'
        then Bitvector.mk_const_of_int ~width index :: acc
        else acc
      ) [] (BatString.rev bitstring)
  | 'x' ->
    let bitstring = hex_to_bin bitstring in
    BatString.fold_lefti
      (fun acc index bit ->
        if bit == '1'
        then Bitvector.mk_const_of_int ~width index :: acc
        else acc
      ) [] (BatString.rev bitstring)

  in
  Sets.mk_constant (Sort.Bitvector width) set

(** Rewriting of standart sets to bitvector sets.

    The function rewrites all set expressions to corresponding bitvector expressions and also
    need to correctly update all sorts. *)
let rec rewrite (t : SMT.t) =
  let rewrite_var var =
    let name, sort = SMT.Variable.describe var in
    if Sort.is_set sort then SMT.Variable.mk name (Sort.get_dom_sort sort)
    else var
  in
  SMT.map_view
    (function
      | Membership (x, set) -> `Modify (mk_mem x set)
      | Subset (set1, set2) -> `Modify (mk_subset set1 set2)
      | Disjoint sets -> `Modify (mk_disjoint_list sets)
      | Union (sets, Set sort) -> `Modify (mk_union sets sort)
      | Inter (sets, Set sort) -> `Modify (mk_inter sets sort)
      | Diff (set1, set2) -> `Modify (mk_diff set1 set2)
      | Compl set -> `Modify (mk_compl set)
      | Enumeration (elems, Set sort) ->
        let width = Sort.get_width sort in
        `Modify (mk_enumeration (Sort.mk_bitvector width) elems)
      | Variable var -> `Modify (SMT.of_var @@ rewrite_var var)
      | Exists2 (xs, ranges, phi) ->
        `Modify (SMT.Quantifier.mk_exists2_range (List.map rewrite_var xs) (Range.map rewrite ranges) phi)
      | Forall2 (xs, ranges, phi) ->
        `Modify (SMT.Quantifier.mk_forall2_range (List.map rewrite_var xs) (Range.map rewrite ranges) phi)
      | _ -> `Skip
    ) t

(** Rewritting of models. *)
let rewrite_back phi_orig (model : SMT.Model.t) =
  let rewrite_term = Constant.map
    (fun t -> match t with
      | Bitvector bv ->
        let bvs = BV.to_set bv in
        let bvs = List.map (fun bv -> Constant.mk_bitvector bv) bvs in
        Constant.mk_set bvs
    )
  in
  SMT.Model.fold
    (fun var term acc ->
      let name, sort = SMT.Variable.describe var in
      let sort', term' = match SMT.get_sort_in_term name phi_orig with
        | Set _ -> (Sort.Set sort, rewrite_term term)
        | _ -> (sort, term)
      in
      let var = SMT.Variable.mk name sort in
      SMT.Model.add var term' acc
    ) model SMT.Model.empty
