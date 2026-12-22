(* Solver's public API
 *
 * Author: Tomas Dacik (xdacik00@fit.vutbr.cz), 2022 *)

module Input = ParserContext

module Logger = Logging.WithOutput (struct
  let name = "Solver"
  let level = 1
  let path = `Query "" (* Call of the solver is always toplevel query *)
end)

type solver = {
  backend : Config.Backend.t;
  encoding : Config.Encoding.t;
  quantifier_encoding : Config.QuantifierEncoding.t;

  heap_sort : HeapSort.t;

  timeout : int option;
  source : string option;

  (* Options *)
  produce_models : bool;
  use_builtin_defs: bool;
  dump_queries : [`None | `Full of string];

  mutable stats : Unix.process_times list;
}

let reset () =
  PathBound.cache_reset ();
  Profiler.reset ()

let query_id () = LoggerState.current_query ()

let activate solver =
  Config.Interactive.set true;

  let _ = match solver.dump_queries with
    | `None ->
      Config.Debug.set false
    | `Full dir ->
      Config.Debug.set true; Config.DebugDir.set dir
  in

  Config.BackendTimeout.set @@ Option.value ~default:0 solver.timeout;
  Config.ProduceModels.set solver.produce_models;
  Config.Backend.set solver.backend;
  Config.Encoding.set solver.encoding;
  Config.QuantifierEncoding.set solver.quantifier_encoding

let yaml_stats solver =
  let open Unix in
  let sum t = t.tms_utime +. t.tms_stime +. t.tms_cutime +. t.tms_cstime in
  let total = List.fold_left (fun acc times -> acc +. sum times) 0.0 solver.stats in
  let stats =
    List.mapi (fun i f -> Format.asprintf "Query #%d" i, sum f) solver.stats
    |> List.rev
  in
  `O [
     "Total time", `Float total;
     "Queries",    `O (List.map (fun (name, f) -> name, `Float f) stats)
   ]

let dump_stats solver = match solver.dump_queries with
  | `None -> ()
  | `Full dir ->
    let path = Filename.concat dir "summary.yaml" in
    Out_channel.with_open_text path (fun c ->
      yaml_stats solver
      |> Yaml.to_string_exn
      |> output_string c
    )

let init
  ?timeout
  ?(backend=`Bitwuzla)
  ?(encoding=`Bitvectors)
  ?(quantifier_encoding=`Direct)
  ?(produce_models=false)
  ?(use_builtin_defs=true)
  ?(dump_queries=`None)
  ?source
  ()
=
  let solver = {
    backend = backend;
    encoding = encoding;
    quantifier_encoding = quantifier_encoding;

    heap_sort = HeapSort.empty;

    timeout = timeout;
    source = source;

    produce_models = produce_models;
    use_builtin_defs = use_builtin_defs;
    dump_queries = dump_queries;

    stats = [];
  } in
  activate solver;
  Config.check ();
  LoggerState.init ();
  (if solver.use_builtin_defs then begin
    Freed.register ();
    LS.register ();
    DLS.register ();
    NLS.register ()
  end);
  solver

let set_heap_sort heap_sort solver =
  {solver with heap_sort = heap_sort}

let get_heap_sort solver = solver.heap_sort

let add_heap_sort heap_sort solver =
  {solver with heap_sort = HeapSort.union [heap_sort; solver.heap_sort]}

let add_inductive_definition solver def =
  SID.register_user_defined def

let _solve ?comment solver phi =
  reset ();
  activate solver;
  LoggerState.new_query `Sat;
  Profiler.reset ();
  Profiler.add "Start";
  let vars = SL.free_vars ~with_nil:false phi in
  let input =
    let input = if solver.use_builtin_defs then GlobalSID.builtin_context () else Input.empty () in
    let heap_sort = HeapSort.to_list input.heap_sort @ HeapSort.to_list solver.heap_sort in
    let input = Input.add_assertion input phi in
    let input = Input.declare_heap_sort input heap_sort in
    Input.add_vars input vars
  in
  (*Debug.input "input" ?source:solver.source input;*)
  Logger.sl_benchmark "input" ?source:solver.source ?comment input;
  let result = Engine.solve input in
  Profiler.finish ();
  Logger.result result;
  solver.stats <- Profiler.total_time () :: solver.stats;
  match Option.get result.status with
  | `Sat -> `Sat (result.model)
  | `Unsat -> `Unsat
  | `Unknown reason -> `Unknown reason

exception UnknownResult of string
exception Timeout

let solve ?timeout ?comment solver phi =
  let timeout = match solver.timeout, timeout with
    | None, None -> None
    | Some solver_to, None -> Some solver_to
    | _, Some call_to -> Some call_to
  in
  match timeout with
  | None -> _solve solver phi
  | Some timeout ->
    Sys.set_signal Sys.sigalrm (Sys.Signal_handle (function _ -> raise Timeout));
    ignore @@ Unix.alarm timeout;
    let solver = {solver with timeout = Some timeout} in
    try _solve ?comment solver phi
    with Timeout -> `Unknown "astral timeout"

let lift res = function
  | `Sat _ -> res
  | `Unsat -> not res
  | `Unknown reason -> raise @@ UnknownResult reason

let check_sat ?comment solver phi = lift true @@ solve ?comment solver phi

let check_entl ?comment solver lhs rhs =
  let phi = SL.mk_gneg lhs rhs in
  lift false @@ solve ?comment solver phi

let check_equiv ?comment solver lhs rhs =
  let phi1 = SL.mk_gneg lhs rhs in
  let phi2 = SL.mk_gneg rhs lhs in
  let phi = SL.mk_or [phi1; phi2] in
  lift false @@ solve ?comment solver phi
