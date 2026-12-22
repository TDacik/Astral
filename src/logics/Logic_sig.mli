(* Logic signatures.
 *
 * Author: Tomas Dacik (idacik@fit.vut.cz), 2024 *)

open Datatype_sig

module type SORT = sig

  type t

  val show : t -> string

  val compare : t -> t -> int

  val equal : t -> t -> bool

  include PRINTABLE with type t := t   (** @closed *)
  include COMPARABLE with type t := t  (** @closed *)
  include COLLECTIONS with type t := t (** @closed *)

end

(** Minimal signature of object equipped with sort information. *)
module type SORTED_BASE = sig

  module Sort : SORT

  type t

  val show : t -> string

  val get_sort : t -> Sort.t

end


module type SORTED = sig

  type t

  type sort

  val get_sort : t -> sort

  val has_sort : sort -> t -> bool

  val show_with_sort : t -> string

  val pp_with_sort : Format.formatter -> t -> unit

end

module type VARIABLE = sig

  type t

  type sort

  include PRINTABLE with type t := t   (** @closed *)
  include COMPARABLE with type t := t  (** @closed *)
  include COLLECTIONS with type t := t (** @closed *)

  include SORTED with type t := t and type sort := sort

  val mk : string -> sort -> t

  val mk_fresh : string -> sort -> t

  val mk_list : sort -> string list -> t list

  val rename : (string -> string) -> t -> t

  val refresh : t -> t

  val get_id : t -> int

  val get_name : t -> string

  val escaped_name : t -> string

  val describe : t -> string * sort

  val of_description : string * sort -> t

  val show : t -> string

  val show_debug : t -> string

  val smt2_decl : t -> string

  val equal : t -> t -> bool

  val compare : t -> t -> int

  val hash : t -> int

end

module type LOGIC = sig

  type t

  type term

  module Sort : SORT
  module Variable : VARIABLE with type sort := Sort.t

  (*type view

  val view : t -> view
  *)

  include PRINTABLE with type t := t   (** @closed *)
  include COMPARABLE with type t := t  (** @closed *)
  include COLLECTIONS with type t := t (** @closed *)

  include SORTED with type t := t and type sort := Sort.t

  val hash : t -> int

  val mk_var : string -> Sort.t -> t

  val mk_fresh_var : string -> Sort.t -> t

  val get_all_sorts : t -> Sort.t list

  val of_var : Variable.t -> t

  val of_constant : Constant.t -> t

  val get_sort_in_term : string -> t -> Sort.t

  val get_operands : t -> t list

  val is_quantifier_free : t -> bool

  val is_ground : ground:Variable.t list -> t -> bool

  val is_ground' : forbidden:Variable.t list -> t -> bool
  (** True if the term does not contatin any of provided variables. *)

  val show : t -> string

  val equal : t -> t -> bool

  val compare : t -> t -> int

  val map : (t -> t) -> t -> t

  val map_vars : (Variable.t -> Variable.t) -> t -> t

  val map_terms : (term -> term) -> t -> t

  (*val map_view : (view -> t) -> t -> t*)

  val get_vars : t -> Variable.t list
  (** Return all variables, without duplicates. *)

  val free_vars : t -> Variable.t list

  val bound_vars : t -> Variable.t list

  val rename_var : string -> string -> t -> t

  val exists : (t -> bool) -> t -> bool

  val for_all : (t -> bool) -> t -> bool

  val for_all' : (t -> [`Answer of bool | `Descend]) -> t -> bool

  val select_subformulae : (t -> bool) -> t -> t list

  val substitute : t -> var:Variable.t -> by:term -> t

  val substitute_list : t -> vars:Variable.t list -> by:term list -> t

  val replace_subformula : t -> subformula:t -> by:t -> t

  val size : t -> int

  type ast

  val to_ast : ?dagify:bool -> t -> ast

  val output_ast : string -> ast -> unit

  val to_smt2 : t -> string
  (** Human readable SMT-LIB string. *)

  val to_sexp : t -> Sexplib.Sexp.t
  (** S-expression representation used to generate SMT-LIB string.
      Usefull when printing a formula embeded in a larger s-expr. *)

  type pred_sigs := (string * Sort.t list) list

  val to_bench :
    ?pred_sigs:pred_sigs ->
    ?source:string ->
    ?comment:string ->
    ?status:[< `Sat | `Unsat | `Unknown] ->
    ?options:string ->
    t -> string

  val output_benchmark :
    ?pred_sigs:pred_sigs ->
    ?source:string ->
    ?comment:string ->
    ?status:[< `Sat | `Unsat | `Unknown] ->
    ?options:string ->
    string -> t -> unit

  val (===) : t -> t -> bool
end

module type WITH_VIEW = sig

  type t

  type view

  val view : t -> view

  val map_view : (view -> [< `Modify of t | `Skip]) -> t -> t
  (** Apply an action at each node of AST:
      TODO: add description of actions *)

end
