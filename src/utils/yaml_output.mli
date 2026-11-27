(* YAML output of solver's result
 *
 * Author: Tomas Dacik (xdacik00@fit.vutbr.cz), 2021 *)

val print : Context.t -> unit
(** Print YAML representation of results to standard output. *)

val output : string -> Context.t -> unit
(** Write results to the YAML file given by path *)
