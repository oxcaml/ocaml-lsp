open Ocaml_lsp_server.Util

(* Prints each parameter on its own line, in brackets so that any surrounding whitespace
   is visible. *)
let param_test str =
  parameter_ranges_of_type str
  |> List.iter (fun (s, e) -> Printf.printf "[%s]\n" (String.sub str s (e - s)))
;;

let%expect_test "single parameter" =
  param_test "int -> unit";
  [%expect {| [int] |}]
;;

let%expect_test "multiple simple parameters" =
  param_test "int -> string -> bool -> unit";
  [%expect
    {|
    [int]
    [string]
    [bool]
    |}]
;;

let%expect_test "named parameters" =
  param_test "x:int -> y:string -> z:bool -> unit";
  [%expect
    {|
    [x:int]
    [y:string]
    [z:bool]
    |}]
;;

let%expect_test "parenthesized parameter" =
  param_test "(int * string) -> bool -> unit";
  [%expect
    {|
    [(int * string)]
    [bool]
    |}]
;;

let%expect_test "multiline simple formatting" =
  param_test "int ->\nstring ->\nbool ->\nunit";
  [%expect
    {|
    [int]
    [string]
    [bool]
    |}]
;;

let%expect_test "labeled and optional mix" =
  param_test "~x:int -> ?y:string -> bool -> unit";
  [%expect
    {|
    [~x:int]
    [?y:string]
    [bool]
    |}]
;;

let%expect_test "optional without explicit type annotation spacing" =
  param_test "?x:int->?y:string->unit";
  [%expect
    {|
    [?x:int]
    [?y:string]
    |}]
;;

let%expect_test "multiline optional arguments" =
  param_test "?x:int ->\n?y:string ->\nbool ->\nunit";
  [%expect
    {|
    [?x:int]
    [?y:string]
    [bool]
    |}]
;;

let%expect_test "formatted signature parsing positions" =
  param_test
    "int ->\n\
     int ->\n\
     int -> f:string\n\
     -> d:\n\
    \  (unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit ->\n\
    \  unit) -> unit";
  [%expect
    {|
    [int]
    [int]
    [int]
    [f:string]
    [d:
      (unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit ->
      unit)]
    |}]
;;

let%expect_test "object types" =
  param_test "< m : int -> int > -> x:< n : unit -> int; .. > -> unit";
  [%expect
    {|
    [< m : int -> int >]
    [x:< n : unit -> int; .. >]
    |}]
;;

let%expect_test "polymorphic variants" =
  param_test "[< `A | `B ] -> [> `C of < m : int -> int > ] -> [ `D ] -> unit";
  [%expect
    {|
    [[< `A | `B ]]
    [[> `C of < m : int -> int > ]]
    [[ `D ]]
    |}]
;;

let%expect_test "polymorphic variant with both bounds" =
  param_test "[< `A | `B > `A ] -> (int -> int) -> < m : int -> int > -> unit";
  [%expect
    {|
    [[< `A | `B > `A ]]
    [(int -> int)]
    [< m : int -> int >]
    |}]
;;

let%expect_test "nested parenthesis" =
  param_test "?x:int -> (?y:string -> (int -> ?v:string -> int) -> unit) -> unit";
  [%expect
    {|
    [?x:int]
    [(?y:string -> (int -> ?v:string -> int) -> unit)]
    |}]
;;
