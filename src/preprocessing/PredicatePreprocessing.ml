(** Preprocessing *)

open InductiveDefinition

(** Create Logger module *)
let make_logger pred =
  let name = name pred in
  let module Logger =
    Logging.WithOutput(struct
      let name = name
      let level = 2
      let path = `CurrentSubquery ("predicate_preprocessing/" ^ name)
    end)
  in
  (module Logger : Logging_sig.LOGGER_WITH_OUTPUT)


let preprocess_cases fn pred = InductiveDefinition.map_cases fn pred

let rewrite_semantics phi =
  if Config.ImprecisePureAtoms.get ()
  then PreciseToImprecise.to_precise phi
  else phi

let rec repeat_until_fixpoint ~eq f x =
  let x' = f x in
  if eq x x' then x
  else repeat_until_fixpoint ~eq f x'

let normalise (pred : t) =
  let module Logger = (val make_logger pred : Logging_sig.LOGGER_WITH_OUTPUT) in

  let pred = preprocess_cases rewrite_semantics pred in
  let _ = Logger.inductive_predicate ~name:(pred.name ^ "_3-semantics-rewrite") pred in

  let pred = PredicateSimplifier.apply pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_4_simplifier") pred;

  (*let pred = refresh pred in
  Logger.dump pred "_2-refresh";
*)

  Some pred

let preprocess (pred : t) =
  let module Logger = (val make_logger pred : Logging_sig.LOGGER_WITH_OUTPUT) in

  let pred = InductiveDefinition.map Inlining.inline pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_5_inlining") pred;

  let qelim case = QuantifierElimination.apply (SL_graph.compute case) case in
  let pred = preprocess_cases qelim pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_6-quntifier-elim") pred;

  let pred = InductiveDefinition.map Simplifier.simplify pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_7_per_rule_simplifier") pred;

  (* Needs to be last as it introduces disjunctive rules *)
  let pred = RuleAntiunification.apply pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_8_generalisation") pred;

  let forbidden_vars = GlobalSID.existentials pred in
  let pred = InductiveDefinition.map (repeat_until_fixpoint ~eq:SL.equal @@ IntroduceIfThenElse.apply ~forbidden_vars) pred in
  Logger.inductive_predicate ~name:(pred.name ^ "_9_ite_intro") pred;
  Some pred
