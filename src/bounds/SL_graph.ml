(* Operations over SL graph
 *
 * The representation of SL graph is in the module SL_graph0
 *
 * TODO: Sl-graph normalisation
 *
 * Author: Tomas Dacik (xdacik00@fit.vutbr.cz), 2022 *)

open MemoryModel

include SL_graph0
open SL_edge

(** ==== Edge contraction ==== *)

(** Reimplementation of the algorithm from Ocamlgraph which does not allow
    to provide vertex selection function.

    TODO: tests *)

let contract g (is_existential : SL.Term.t -> bool) =
  let module S = SL.Term.Set in
  let module M = SL.Term.MonoMap(S) in
  let eqs = projection_eq g in
  let vertex_map =
    G.fold_vertex (fun v acc -> M.add v (S.singleton v) acc) g M.empty
    |> G.fold_edges (fun src dst acc ->
        if is_existential src || is_existential dst then
          let src_set, dst_set = M.find src acc, M.find dst acc in
          let set = S.union src_set dst_set in
          S.fold (fun v acc -> M.add v set acc) set acc
        else acc
      ) eqs
  in
  G.fold_edges_e (fun e acc ->
    let src, label, dst = E.src e, E.label e, E.dst e in
      let lookup v v'=
        try S.min_elt @@ S.filter (fun x -> not @@ is_existential x) @@ M.find v vertex_map
        with Not_found -> S.min_elt @@ M.find v vertex_map
      in
      G.add_edge_e acc (lookup src dst, label, lookup dst src)
  ) g G.empty

(** ==== Reachability ==== *)

module Reachability = Graph.Fixpoint.Make(G)
  (struct
    type vertex = G.V.t
    type edge = G.E.t
    type g = G.t
    type data = bool
    let direction = Graph.Fixpoint.Forward
    let equal = (=)
    let join = (||)
    let analyze _ = (fun x -> x)
  end)

let reachable_nodes g start =
  let res = Reachability.analyze (SL.Term.equal start) g in
  G.fold_vertex (fun v acc -> if res v then v :: acc else acc) g []

let find_reachable g start targets =
  let reachable = reachable_nodes g start in
  BatList.at_opt (SL.Term.MonoList.inter targets reachable) 0

(** ==== Paths ==== *)

module W = struct
  type edge = G.E.t
  type t = int
  let weight _ = 1
  let compare = Int.compare
  let add = (+)
  let zero = 0
end

module Dijkstra = Graph.Path.Dijkstra(G)(W)

let find_path g x y =
  let edges, _ = Dijkstra.shortest_path g x y in
  List.map (fun e -> SL_edge.get_field @@ G.E.label e) edges

(** ==== Vertex substitution ==== *)

module GM = Graph.Gmap.Vertex(G)(struct include G let empty () = G.empty end)

let substitute g ~vertex ~by =
  if SL.Term.equal vertex by then g
  else
    let g0 = G.add_vertex g by in
    let g1 =
      try
        G.fold_succ_e (fun (_, label, dst) acc ->
          G.add_edge_e acc (by, label, dst)) g0 vertex g0
      with Invalid_argument _ -> g0
    in
    let g2 =
      try
        G.fold_pred_e (fun (src, label, _) acc ->
          G.add_edge_e acc (src, label, by)) g1 vertex g1
      with Invalid_argument _ -> g1
    in
    let g3 = G.remove_vertex g2 vertex in
    g3

let substitute_list g ~vertices ~by =
  BatList.fold_left2 (fun g vertex by -> substitute g ~vertex ~by) g vertices by

(** ==== SL-graph construction ==== *)

let all_equal xs =
  List_utils.diagonal_product xs
  |> List.map (function (x, y) -> (x, Equality, y))
  |> List.fold_left G.add_edge_e G.empty

let all_distinct xs =
  List_utils.diagonal_product xs
  |> List.map (function (x, y) -> (x, Disequality, y))
  |> List.fold_left G.add_edge_e G.empty

let paths g =
  let g = filter g (fun e -> SL_edge.is_spatial_any @@ G.E.label e) in
  try G.fold_edges_e List.cons g []
  with Invalid_argument _ -> []

let unpack = function (x, Pointer f, y) | (x, Path f, y) -> (x, f, y)

let update g1 g2 =
  let g = G.union g1 g2 in
  let paths1 = paths g1 in
  let paths2 = paths g2 in
  let product = BatList.cartesian_product paths1 paths2 in
    List.fold_left (fun g (e1, e2) ->
      let x1, f1, y1 = unpack e1 in
      let x2, f2, y2 = unpack e2 in
      if Field.equal f1 f2 then
        let g = G.add_edge_e g (x1, Disjoint (f1, x2), y1) in
        G.add_edge_e g (x2, Disjoint (f1, x1), y2)
      else g
    ) g product

let saturate_heap_terms phi g =
  let positive = match SL.view phi with
    | SL.GuardedNeg (lhs, _) -> lhs
    | _ -> phi
  in
  let heap_terms =
    SL.get_terms positive
    |> List.filter SL.Term.is_heap_term
  in
  List.fold_left (fun acc term ->
    let field, base = SL.Term.as_heap_term term in
    G.add_edge_e acc (base, Pointer field, term)
  ) g heap_terms

let disjoint_union ?(stars=true) graphs =
  List.fold_left
    (fun acc g ->
      let must_allocs1 = must_alloc g in
      let must_allocs2 = must_alloc acc in
      let disequalities = BatList.cartesian_product must_allocs1 must_allocs2 in
      let union = if stars then update acc g else G.union acc g in
      List.fold_left
        (fun g (x, y) ->
        G.add_edge_e g (x, Disequality, y)
      ) union disequalities
    ) G.empty graphs

(** Construct node with all *location*-fields. *)
let of_pointer x struct_def ys =
  let fields = StructDef.get_fields struct_def in
  List.fold_left2 (fun g field y ->
    if Sort.is_loc @@ Field.get_sort field
    then G.add_edge_e g (x, Pointer field, y)
    else g
  ) G.empty fields ys

let rec compute predicates stars phi =
  let compute = compute predicates stars in
  match SL.view phi with
  | SL.Emp | SL.Pure _ | SL.True | SL.False -> G.empty
  | SL.Eq xs -> all_equal xs
  | SL.Distinct xs -> all_distinct xs
  | SL.PointsTo (x, s, ys) -> of_pointer x s ys
  | SL.Predicate (id, xs, n, defs) when predicates -> GlobalSID.sl_graph id (xs, n, defs)
  | SL.Predicate _ -> G.empty

  | SL.Star psis -> disjoint_union ~stars (List.map compute psis)
  | SL.And psis -> List.fold_left G.union G.empty (List.map compute psis)
  | SL.Or psis -> List.fold_left G.intersect G.empty (List.map compute psis)
  | SL.GuardedNeg (psi1, psi2) -> compute psi1

  | SL.Septraction _ -> G.empty
  | SL.Not _ -> G.empty

  (** TODO: more precise? *)
  | SL.Ite (_, psi_then, psi_else) -> G.intersect (compute psi_then) (compute psi_else)


  (** TODO *)
  | SL.Exists (xs, psi) | SL.Forall (xs, psi) -> compute psi

let normalise g =
  let nil = SL.nil in
  let alloc = must_alloc g in
  let g =
    List.fold_left (fun g x -> G.add_edge_e g (x, Disequality, SL.Term.nil)) g alloc
  in
  let g_ptr = projection_pointer g in
  G.fold_edges_e (fun e acc ->
    G.fold_edges_e (fun e' acc ->
      let x, l, y = e in
      let x', l', y' = e' in
      if must_eq g x x' && SL_edge.is_pointer l && SL_edge.equal l l' then G.add_edge_e acc (y, Equality, y') (* TODO: on which graph should \musteq be checked? *)
      else acc
    ) g_ptr acc
  ) g_ptr g

exception Contradiction

let has_contradiction g =
  try
    G.iter_vertex (fun x ->
      G.iter_vertex (fun x' ->
        if must_eq g x x' && must_neq g x x' then
        raise Contradiction
      ) g
    ) g;
    false
  with Contradiction -> true

let do_normalise = normalise

let compute ?(predicates=true) ?(normalise=true) ?(stars=true) phi =
  let g =
    compute predicates stars phi
    |> saturate_heap_terms phi
  in
  if normalise then do_normalise g else g
