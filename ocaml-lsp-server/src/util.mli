open Import

type 't req_params_spec =
  { params_schema : Jsonrpc.Structured.t
  (** used to document the structure of the params; example:
      [`Assoc [ "uri" , `String "<Uri>" ]]; *)
  ; of_jsonrpc_params : Jsonrpc.Structured.t -> 't option
  (** parses given structured JSON if it's of the expected schema; otherwise, return
      [None] *)
  }

val of_jsonrpc_params_exn
  :  'req_params req_params_spec
  -> Jsonrpc.Structured.t option
  -> 'req_params

val open_document_from_file : State.t -> DocumentUri.t -> Document.t option Fiber.t
val is_at_cursor : Position.t -> Loc.t -> bool
val get_doc_id : params:Jsonrpc.Structured.t option -> TextDocumentIdentifier.t option
val get_pos : params:Jsonrpc.Structured.t option -> Position.t option

(** [parameter_ranges_of_type typ] parses [typ], the text of an OCaml function type such
    as ["x:int -> ?y:string -> unit"], and returns its parameter positions, indexed into
    [typ]. Each parameter gets a half-open range [(start, stop)], excluding any
    surrounding whitespace. The [typ]'s return type is not included into the list of
    positions *)
val parameter_ranges_of_type : string -> (int * int) list
