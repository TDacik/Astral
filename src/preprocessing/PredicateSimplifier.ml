(* Simplification rule applied to the whole inductive definition.
 *
 * Currently, only a rule rewritting nonterminating predicates to false
 * is implemented.
 *
 * Author: Tomas Dacik (idacik@fit.vut.cz), 2026 *)

module Def = InductiveDefinition

module Logger = Logging.Make (struct
  let name = "Predicate simplifier"
  let level = 1
end)

let apply pred =
  let open Def in
  if GlobalSID.is_self_recursive pred.name
     && List.is_empty pred.base_cases
     && not @@ Def.has_ite pred
  then
    Def.mk pred.name (Def.header pred) SL.ff
  else pred
