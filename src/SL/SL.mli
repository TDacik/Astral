(* Representation of SL formulae.
 *
 * Author: Tomas Dacik (idacik@fit.vut.cz), 2021 *)

open Logic_sig
open Datatype_sig
open MemoryModel

module Variable : sig
  include VARIABLE with type sort = Sort.t

  val nil : t

  val of_smt : SMT.Variable.t -> t
  (** Convert SMT variable to SL variable. This function is total since every
      SMT variable can be represented as SL variable. *)

  val to_smt : t -> SMT.t
  (** Convert pure SL variable to SMT variable. If input variable has location
      sort, [Invalid_argument] is raised. *)

  val to_smt_var : t -> SMT.Variable.t

  val is_nil : t -> bool

  val is_loc : t -> bool

  val is_pure : t -> bool

  val translate_to_smt : ?sort_of_nil:Sort.t -> t -> SMT.Variable.t
  (** Translate a variable to SMT variable. If it has a location sort, this
      sort is converted to an uninterpreted sort of the same name. If the
      variable is nil, its sort must be provide. *)

end

module Term : sig

  type t

  val nil : t

  val is_nil : t -> bool

  val is_sl_var : t -> bool

  val is_heap_term : t -> bool

  val as_heap_term : t -> Field.t * t

  val is_smt_term : t -> bool

  val mk_var : string -> Sort.t -> t

  val mk_fresh_var : string -> Sort.t -> t

  val mk_heap_term : Field.t -> t -> t

  val mk_smt : SMT.t -> t

  val mk_if_equal : t list -> t -> t -> t

  val mk_block_begin : t -> t

  val mk_block_end : t -> t

  val of_var : Variable.t -> t

  val is_constant : t -> bool

  val map_vars : (Variable.t -> Variable.t) -> t -> t

  val get_subterm : t -> t
  (** Assumes that the term is not a variable. *)

  val mem_var : Variable.t -> t -> bool

  val free_vars : t -> Variable.t list

  val is_ground : ground:Variable.t list -> t -> bool

  val is_ground' : forbidden:Variable.t list -> t -> bool
  (** True if the term does not contatin any of provided variables. *)

  (** TODO: logic_sig? *)

  include Logic_sig.SORTED with type t := t and type sort = Sort.t

  include Datatype_sig.COMPARABLE with type t := t   (** @closed *)
  include Datatype_sig.PRINTABLE with type t := t    (** @closed *)
  include Datatype_sig.COLLECTIONS with type t := t  (** @closed *)

  val hash : t -> int

  type view =
    | Var of Variable.t
    | HeapTerm of Field.t * t
    | SmtTerm of SMT.t
    | IfEqual of t list * t * t (* Simplified version of IfThenElse*)
    | BlockBegin of t
    | BlockEnd of t

  val view : t -> view

  val as_var : t -> Variable.t

end

type t

(**/**)

(** Some unsafe casting functions *)

val of_base_logic : BaseLogic.t -> t
val to_base_logic : t -> BaseLogic.t
val to_smt : t -> SMT.t
val of_term : Term.t -> t
val to_term : t -> Term.t

(**/**)

include LOGIC
  with type t := t
   and module Sort = Sort
   and module Variable := Variable
   and type term := Term.t

type view =
  | Emp
  | True
  | False
  | Pure of SMT.t
  | Eq of Term.t list
  | Distinct of Term.t list
  | PointsTo of Term.t * StructDef.t * Term.t list
  | Predicate of string * Term.t list * int * StructDef.t list
  | And of t list
  | Or of t list
  | Not of t
  | GuardedNeg of t * t
  | Ite of t * t * t
  | Exists of Variable.t list * t
  | Forall of Variable.t list * t
  | Star of t list
  | Septraction of t * t

include Logic_sig.WITH_VIEW
  with type t := t
   and type view := view


include COLLECTIONS with type t := t (** @closed *)

val of_smt : SMT.t -> t

(** {2 Constructors} *)

val nil : t

val mk_var : string -> Sort.t -> t
(** Create SL term consisting of a location variable with given name. *)

val mk_fresh_var : string -> Sort.t -> t
(** Create SL term consisting of a fresh location variable with given name. *)

val mk_eq : Term.t list -> t

val mk_eq2 : Term.t -> Term.t -> t

val mk_distinct : Term.t list -> t

val mk_distinct2 : Term.t -> Term.t -> t

val mk_pto_struct : Term.t -> StructDef.t -> Term.t list -> t
(** Low-level pointer constructor *)

val mk_pto_tuple : Term.t -> Term.t list -> t
(** Create a term representing points-to: x -> (y_0, ..., y_(n-1)).

    This will create a points-to assertion using a structure definition
    named *tuple_n* with fields *f_0*, ..., *f_(n-1)*. *)

val mk_pto : Term.t -> Term.t -> t
(** Create a term representing a pointer with a single target location. *)

val mk_predicate : string -> ?structs:StructDef.t list -> ?min_depth:int -> Term.t list -> t
(** Create an instance of an inductive predicate with given name. This instance can be
    parametrised by a list of structures. For example, Astral's built-in list-segment
    predicate can be parametrised by any structure with a single field with sort same
    as the sort of instantance's arguments.*)

val emp : t

val tt : t

val ff : t

val mk_pure : SMT.t -> t
(** Create a pure assertion as a separation logic formula. The input has to be of boolean
    sort.

    Note that pure formula are satisfiable only on empty footprints. Thus, (pure true) is
    equivalent to emp. *)

val negate_pure : t -> t

val mk_not : t -> t

val mk_star : t list -> t

val mk_and : t list -> t

val mk_or : t list -> t

val mk_implies : t -> t -> t

val mk_iff : t list -> t

val mk_ite : t -> t -> t -> t

val mk_multiple_ite : (t * t) list -> t -> t

val mk_gneg : t -> t -> t

val mk_septraction : t -> t -> t

val mk_wand : t -> t -> t

val mk_exists : Variable.t list -> t -> t

val mk_forall : Variable.t list -> t -> t

val mk_exists' : Sort.t list -> (Term.t list -> t) -> t

val mk_forall' : Sort.t list -> (Term.t list -> t) -> t

(** {2 Properties} *)

val is_false : t -> bool

val is_emp : t -> bool

val is_pointer : t -> bool

val is_spatial_atom : t -> bool

(** {2 Fragment classification} *)

val is_pure : t -> bool
(** Boolean combination of (dis-)equalities over location variables. *)

val is_pure_smt : t -> bool
(** No location variables. *)

val is_atom : t -> bool

val is_nil : t -> bool

val is_distinct : t -> bool

val is_predicate : t -> bool

val is_atomic : t -> bool

val is_symbolic_heap : t -> bool

val is_symbolic_heap_entl : t -> bool

val is_negation_free : t -> bool
(** True if the formula does not contain negation in spatial part
    (negations in SMT terms are not considered). *)

val is_positive : t -> bool

val is_quantifier_free : t -> bool

val is_low_level : t -> bool

type fragment =
  | SymbolicHeap_SAT
  | SymbolicHeap_ENTL
  | Positive
  | Arbitrary
  | Atomic

val show_fragment : fragment -> string

val classify_fragment : t -> fragment

type query =
  | SymbolicHeap_SAT of t
  | SymbolicHeap_ENTL of t * t
  | Arbitrary of t

val as_equality : t -> Term.t list option

val as_pointer : t -> Term.t * StructDef.t * Term.t list

val as_predicate : t -> string * Term.t list * int * StructDef.t list

val as_query : t -> query

val as_entailment : t -> t * t

val get_root : t -> Variable.t

val get_fields : t -> Field.t list

val get_all_sorts : ?with_nil:bool -> t -> Sort.t list

(** {2 Syntactic manipulation} *)

val skolemisation : t -> t * Variable.t list

val free_vars : ?with_nil:bool -> ?with_pure:bool -> t -> Variable.t list

val free_vars_of_sort : Sort.t -> t -> Variable.t list

val get_terms : t -> Term.t list

val get_terms_of_sort : Sort.t -> t -> Term.t list

val get_root : t -> Term.t

val find_atoms_by_root : t -> Term.t -> t list
(** For a symbolic heap phi, this functions returns all spatial atoms
    with the given root. *)

(** {2 Operations requiring the sort of heap *)

val get_loc_terms : ?with_free_vars:bool -> t -> HeapSort.t -> Term.t list

val find_pto_target : t -> Term.t -> Field.t -> Term.t option

module Infix : sig

  val (==) : Term.t -> Term.t -> t
  (** Infix equality *)

  val (!=) : Term.t -> Term.t -> t
  (** Infix disequality *)

  val (|->) : Term.t -> Term.t -> t
  (** Infix pointer *)

  val (|=>) : Term.t -> Term.t list -> t
  (** Infix pointer *)

  val (=>) : t -> t -> t
  (** Infix implication *)

  val (<=>) : t -> t -> t
  (** Infix iff *)

  val (&!) : t -> t -> t
  (** Infix guarded negation *)

  val (&&) : t -> t -> t
  (** Infix conjucntion *)

  val (||) : t -> t -> t
  (** Infix disjunction *)

  val ( * ) : t -> t -> t
  (** Infix separating conjunction *)

end

(** {2 Misc} *)

val as_symbolic_heap : t -> t list * t list

val as_quantified_symbolic_heap : t -> Variable.t list * t list

val translate_to_smt : t -> SMT.t
(** Translate a pure formula to an equivalent formula in SMT. Variables
    are translated using {!val:Variable.translate_to_smt}.

    @raise Invalid_argument if the input is not pure. *)

val translate_pure_with_heap_term : (Term.t -> SMT.t) -> t -> SMT.t

val pointer_size : t -> int option
