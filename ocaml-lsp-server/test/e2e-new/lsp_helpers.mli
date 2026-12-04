module Fiber = Ocaml_lsp_fiber
open Test.Import

(** Opens a document with the language server. This must be done before trying to access
    it. [language_id] defaults to ["ocaml"]. *)
val open_document
  :  ?language_id:string
  -> client:'a Client.t
  -> uri:DocumentUri.t
  -> source:string
  -> unit
  -> unit Fiber.t

(** Performs the request you return from the makeRequest function and then gives it the
    the handler function you provide.

    The document is opened under [uri] if given, and otherwise under the default URI for
    [path], with [language_id] as for [open_document]. *)
val iter_lsp_response
  :  ?prep:(unit Client.t -> unit Fiber.t)
  -> ?path:string
  -> ?uri:DocumentUri.t
  -> ?language_id:string
  -> makeRequest:(TextDocumentIdentifier.t -> 'a Client.out_request)
  -> source:string
  -> ('a -> unit)
  -> unit Async.Deferred.t

(** Opens the file in the specified path with source code as specified in src. This then
    waits for merlin to send diagnostic info and callls the diagnostics_callback function
    with the diagnostics it receives from merlin for the source.

    [cwd] and [extra_env], when provided, are forwarded to the LSP server subprocess. *)
val open_document_with_diagnostics_callback
  :  ?prep:(unit Client.t -> unit Fiber.t)
  -> ?path:string
  -> ?cwd:string
  -> ?extra_env:string list
  -> source:string
  -> diagnostics_callback:(PublishDiagnosticsParams.t -> unit)
  -> unit
  -> unit Async.Deferred.t
