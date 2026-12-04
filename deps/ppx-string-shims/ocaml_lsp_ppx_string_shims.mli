(** Kept apart from [Ocaml_lsp_misc_shims] so that users of [lsp] (which depends on that)
    don't link [ppx_string], and so ppxlib. *)

(** A [ppx_string] [Config.t] from [config_for_string], with implementation-appropriate
    arguments. *)
val config_for_string : Ppx_string.Config.t
