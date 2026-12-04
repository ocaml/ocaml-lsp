open Import

val ocamllsp_source : string
val dune_source : string

type t

val create
  :  ClientCapabilities.t
  -> (PublishDiagnosticsParams.t list -> unit Fiber.t)
  -> report_dune_diagnostics:bool
  -> shorten_merlin_diagnostics:bool
  -> t

val send : t -> [ `All | `One of Uri.t ] -> unit Fiber.t

module Dune : sig
  type t

  val gen : Pid.t -> t
end

val set : t -> [ `Dune of Dune.t * Drpc.Diagnostic.Id.t * Uri.t * Diagnostic.t ] -> unit
val remove : t -> [ `Dune of Dune.t * Drpc.Diagnostic.Id.t ] -> unit
val disconnect : t -> Dune.t -> unit

(** Call when the client opens or changes a document. *)
val document_updated : t -> Document.t -> unit

(** Call when the client closes a document. Forgets its merlin diagnostics, so the next
    [send] clears them in the client. *)
val document_closed : t -> Uri.t -> unit

val tags_of_message
  :  t
  -> src:[< `Dune | `Merlin ]
  -> string
  -> DiagnosticTag.t list option

(** Computes merlin diagnostics for [doc]'s current text and publishes them, unless [doc]
    is edited, closed or reopened meanwhile. Does nothing for documents the client didn't
    open, as their diagnostics would be dropped. If the computation raises, the exception
    is logged and published as an error diagnostic on the first line instead. *)
val update_merlin_diagnostics : t -> Document.t -> unit Fiber.t

val set_report_dune_diagnostics : t -> report_dune_diagnostics:bool -> unit Fiber.t
val set_shorten_merlin_diagnostics : t -> shorten_merlin_diagnostics:bool -> unit Fiber.t

(** Exposed for testing *)

val equal_message : string -> string -> bool
