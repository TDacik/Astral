(* Simplification rule applied to the whole inductive definition.
 *
 * Currently, only a rule rewritting nonterminating predicates to false
 * is implemented.
 *
 * Author: Tomas Dacik (idacik@fit.vut.cz), 2026 *)

module Def = InductiveDefinition

let apply pred =
  let open Def in
  if GlobalSID.is_self_recursive pred.name && List.is_empty pred.base_cases then
    Def.mk pred.name (Def.header pred) SL.ff
  else pred
