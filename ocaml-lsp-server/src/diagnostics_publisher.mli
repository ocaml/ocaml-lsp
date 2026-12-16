(** Decides whether merlin diagnostics computed for a document may be published.

    Diagnostics are computed asynchronously, so a computation can finish after the
    document was edited, closed or reopened, or after a computation started later. Its
    result is only published if the document is still open, at the version it was computed
    from, and no computation started later for that version was published. *)

open Import

(** A document version, within a given didOpen. *)
module Stamp : sig
  type t

  val create : Document.Open_id.t -> version:int -> t
  val of_document : Document.t -> t
end

module Computation_tracker : sig
  (** Represents an in-flight diagnostics computation. *)
  type t

  val uri : t -> Uri.t
end

(** What to do with the result of a diagnostics computation *)
module Decision : sig
  type t =
    | Publish of { version : int option }
    (** [version] is [None] if the client doesn't advertise
        [publishDiagnostics.versionSupport]. *)
    | Drop
end

(** Tracks the documents the client has open *)
type t

val create : version_support:bool -> t

(** Call on didOpen and didChange. *)
val set_current : t -> Uri.t -> Stamp.t -> unit

(** Call on didClose. *)
val remove : t -> Uri.t -> unit

(** Starts tracking a computation for the document at [Uri.t] with [Stamp.t]. Returns
    [None] if the document isn't tracked at that stamp, e.g. if the client never opened
    it, as its result would be dropped anyway. *)
val create_computation_tracker : t -> Uri.t -> Stamp.t -> Computation_tracker.t option

(** Decides whether a finished computation's results are published or dropped *)
val get_computation_decision : t -> Computation_tracker.t -> Decision.t
