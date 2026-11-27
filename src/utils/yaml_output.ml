(* JSON output of solver's result
 *
 * Author: Tomas Dacik (xdacik00@fit.vutbr.cz), 2021 *)

open Context

let size context = match context.size with Some x -> string_of_int x | None -> "-"

let input_path () =
  if Config.Interactive.get () then "- (interactive mode)"
  else Config.InputFile.get ()

let input_to_yaml context =
  `O [
    "Name",                 `String (input_path ());
    "Number of variables",  `Float (float_of_int @@ List.length context.vars);
    "Expected status",      `String (Context.show_expected_status context);
    "Size",                 `Float (float_of_int @@ SL.size context.phi);
    (*"Location sort",        `String (Sort.show context.type_env.loc_sort);*)
    "Heap sort",            `String (HeapSort.show context.raw_input.heap_sort);
  ]

let yaml_report context =
  `O [
    "Input",                input_to_yaml context;
    "Solved by",            `String (Option.value ~default:"?" context.solved_by);
    "Quantifiers",          `String (Option.value ~default:"no" context.quantifiers);
    "Bounds",               LocationBounds0.to_yaml context.location_bounds;
    "Formula size",         `String (size context);
    "Status",               `String (Context.show_status context);
    "Model verified",       `String "-";
    "Profiling",            Profiler.yaml_repr ();
    "Config",               Config.to_yaml ();
  ]

let print results =
  let str = Yaml.to_string_exn @@ yaml_report results in
  Format.printf "%s" str

let output file results =
  let str = Yaml.to_string_exn @@ yaml_report results in
  Out_channel.with_open_text file (fun c -> Out_channel.output_string c str)
