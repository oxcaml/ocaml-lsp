open Import
module Diagnostic_parser = Ocaml_lsp_dune_integration.Diagnostic_parser

val ocamllsp_source : string
val dune_source : string

(** A [t] manages the diagnostics that ocaml-lsp knows about for each file. *)
type t

val create
  :  PublishDiagnosticsClientCapabilities.t option
  -> (PublishDiagnosticsParams.t -> unit Fiber.t)
  -> which_diagnostics:Config_data.WhichDiagnostics.t
  -> shorten_merlin_diagnostics:bool
  -> client_name:string
  -> t

(** A callback for when the document is opened or changed in the store *)
val document_updated : t -> Document.t -> unit

(** A callback for when the document is closed in the store. Publishes empty merlin
    diagnostics to force the client to clean up any existing diagnostics for the file *)
val document_closed : t -> Uri.t -> unit Fiber.t

(** Computes merlin diagnostics for [doc]'s current text and publishes them, unless [doc]
    is edited, closed or reopened meanwhile. Does nothing for documents the client didn't
    open, as their diagnostics would be dropped. If the computation raises, the exception
    is logged and published as an error diagnostic on the first line instead. *)
val update_merlin_diagnostics : t -> Document.t -> log_info:Log_info.t -> unit Fiber.t

(** Adds a batch of diagnostics to those that the [t] knows about. *)
val add_dune_diagnostics : t -> Drpc.Diagnostic.Id.t * (Uri.t * Diagnostic.t) list -> unit

(** Remove a batch of diagnostics from the [t]. *)
val remove_dune_diagnostics : t -> Drpc.Diagnostic.Id.t -> unit

val tags_of_message
  :  t
  -> src:[< `Dune | `Merlin ]
  -> string
  -> DiagnosticTag.t list option

(** Turn on/off each category of errors: syntax or typing. *)
val set_which_diagnostics : t -> which_diagnostics:Config_data.WhichDiagnostics.t -> unit

(** Uri's whose dune diagnostics were changed since the last build. *)
val updated_dune_uris : t -> Uri.t list

(** Reset the list of uri's marked as having received dune diagnostics since the last
    build. *)
val clear_updated_dune_uris : t -> unit

val set_shorten_merlin_diagnostics : t -> shorten_merlin_diagnostics:bool -> unit

(** Convert a the Diagnostic.t type from the Diagnostic_parser library to the
    corresponding LSP type. *)
val of_diagnostic_parser : t -> Diagnostic_parser.Diagnostic.t -> Diagnostic.t

module For_testing : sig
  (** Removes an error number indicator from the front of an error message. Useful for
      deduplicating diagnostics because dune and merlin have slightly different formats *)
  val remove_errno : string -> string

  val equal_message : string -> string -> bool
end
