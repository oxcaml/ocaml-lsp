module Fiber = Ocaml_lsp_fiber
open Async
open Test.Import
open Lsp_helpers

let iter_code_actions ?prep ?path ?language_id ?(diagnostics = []) ~source range =
  let makeRequest textDocument =
    let context = CodeActionContext.create ~diagnostics () in
    Lsp.Client_request.CodeAction
      (CodeActionParams.create ~textDocument ~range ~context ())
  in
  iter_lsp_response ?prep ?path ?uri:None ?language_id ~makeRequest ~source
;;

let print_code_actions
  ?(prep = fun _ -> Fiber.return ())
  ?(path = "foo.ml")
  ?language_id
  ?(filter = fun _ -> true)
  source
  range
  =
  iter_code_actions ~prep ~path ?language_id ~source range (function
    | None -> print_endline "No code actions"
    | Some code_actions ->
      code_actions
      |> List.filter ~f:filter
      |> (function
       | [] -> print_endline "No code actions"
       | actions ->
         print_endline "Code actions:";
         List.iter actions ~f:(fun ca ->
           let json =
             match ca with
             | `Command command -> Command.yojson_of_t command
             | `CodeAction ca -> CodeAction.yojson_of_t ca
           in
           Yojson.Safe.pretty_to_string ~std:false json |> print_endline)))
;;

let find_action action_name action =
  match action with
  | `CodeAction { CodeAction.kind = Some (Other name); _ } ->
    Core.String.is_prefix ~prefix:action_name name
  | _ -> false
;;

let find_annotate_action = find_action "type-annotate"
let find_remove_annotation_action = find_action "remove type annotation"

let%expect_test "code actions" =
  let source =
    {ocaml|
let foo = 123
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:5 in
    let end_ = Position.create ~line:1 ~character:7 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(foo : int)",
                "range": {
                  "start": { "line": 1, "character": 4 },
                  "end": { "line": 1, "character": 7 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "type-annotate",
      "title": "Type-annotate"
    }
    |}]
;;

let%expect_test "can type-annotate a function argument" =
  let source =
    {ocaml|
type t = Foo of int | Bar of bool
let f x = Foo x
|ocaml}
  in
  let range =
    let start = Position.create ~line:2 ~character:6 in
    let end_ = Position.create ~line:2 ~character:7 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(x : int)",
                "range": {
                  "start": { "line": 2, "character": 6 },
                  "end": { "line": 2, "character": 7 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "type-annotate",
      "title": "Type-annotate"
    }
    |}]
;;

let%expect_test "can type-annotate a toplevel value" =
  let source =
    {ocaml|
let iiii = 3 + 4
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:4 in
    let end_ = Position.create ~line:1 ~character:5 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(iiii : int)",
                "range": {
                  "start": { "line": 1, "character": 4 },
                  "end": { "line": 1, "character": 8 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "type-annotate",
      "title": "Type-annotate"
    }
    |}]
;;

let%expect_test "does not type-annotate function" =
  let source =
    {ocaml|
let my_fun x y = 1
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:5 in
    let end_ = Position.create ~line:1 ~character:6 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect {| No code actions |}]
;;

let%expect_test "can type-annotate an argument in a function call" =
  let source =
    {ocaml|
let f x = x + 1
let () =
  let i = 8 in
  print_int (f i)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:7 in
    let end_ = Position.create ~line:1 ~character:8 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(x : int)",
                "range": {
                  "start": { "line": 1, "character": 6 },
                  "end": { "line": 1, "character": 7 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "type-annotate",
      "title": "Type-annotate"
    }
    |}]
;;

let%expect_test "can type-annotate a variant with its name only" =
  let source =
    {ocaml|
type t = Foo of int | Bar of bool

let f (x : t) = x
|ocaml}
  in
  let range =
    let start = Position.create ~line:3 ~character:16 in
    let end_ = Position.create ~line:3 ~character:17 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(x : t)",
                "range": {
                  "start": { "line": 3, "character": 16 },
                  "end": { "line": 3, "character": 17 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "type-annotate",
      "title": "Type-annotate"
    }
    |}]
;;

let%expect_test "does not type-annotate in a non expression context" =
  let source =
    {ocaml|
type x =
   | Foo of int
   | Baz of string
|ocaml}
  in
  let range =
    let start = Position.create ~line:3 ~character:5 in
    let end_ = Position.create ~line:3 ~character:6 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect {| No code actions |}]
;;

let%expect_test "does not type-annotate already annotated argument" =
  let source =
    {ocaml|
let f (x : int) = 1
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:7 in
    let end_ = Position.create ~line:1 ~character:8 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect {| No code actions |}]
;;

let%expect_test "does not type-annotate already annotated expression" =
  let source =
    {ocaml|
let f x = (1 : int)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:11 in
    let end_ = Position.create ~line:1 ~character:12 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect {| No code actions |}]
;;

let%expect_test "does not type-annotate already annotated and coerced expression" =
  let source =
    {ocaml|
let f x = (1 : int :> int)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:11 in
    let end_ = Position.create ~line:1 ~character:12 in
    Range.create ~start ~end_
  in
  let%map.Deferred () = print_code_actions source range ~filter:find_annotate_action in
  [%expect {| No code actions |}]
;;

let%expect_test "can remove type annotation from a function argument" =
  let source =
    {ocaml|
type t = Foo of int | Bar of bool
let f (x : t) = Foo x
|ocaml}
  in
  let range =
    let start = Position.create ~line:2 ~character:7 in
    let end_ = Position.create ~line:2 ~character:8 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:find_remove_annotation_action
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "x",
                "range": {
                  "start": { "line": 2, "character": 6 },
                  "end": { "line": 2, "character": 13 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "remove type annotation",
      "title": "Remove type annotation"
    }
    |}]
;;

let%expect_test "can remove type annotation from a toplevel value" =
  let source =
    {ocaml|
let (iiii : int) = 3 + 4
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:5 in
    let end_ = Position.create ~line:1 ~character:6 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:find_remove_annotation_action
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "iiii",
                "range": {
                  "start": { "line": 1, "character": 4 },
                  "end": { "line": 1, "character": 16 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "remove type annotation",
      "title": "Remove type annotation"
    }
    |}]
;;

let%expect_test "can remove type annotation from an argument in a function call" =
  let source =
    {ocaml|
let f (x : int) = x + 1
 let () =
   let i = 8 in
   print_int (f i)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:7 in
    let end_ = Position.create ~line:1 ~character:8 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:find_remove_annotation_action
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "x",
                "range": {
                  "start": { "line": 1, "character": 6 },
                  "end": { "line": 1, "character": 15 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "remove type annotation",
      "title": "Remove type annotation"
    }
    |}]
;;

let%expect_test "can remove type annotation from a coerced expression" =
  let source =
    {ocaml|
let x = (7 : int :> int)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:9 in
    let end_ = Position.create ~line:1 ~character:10 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:find_remove_annotation_action
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "7",
                "range": {
                  "start": { "line": 1, "character": 9 },
                  "end": { "line": 1, "character": 16 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "remove type annotation",
      "title": "Remove type annotation"
    }
    |}]
;;

let%expect_test "does not remove type annotation from function" =
  let source =
    {ocaml|
let my_fun x y : int = 1
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:5 in
    let end_ = Position.create ~line:1 ~character:6 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:find_remove_annotation_action
  in
  [%expect {| No code actions |}]
;;

let%expect_test "can destruct sum types" =
  let source =
    {ocaml|
type t = Foo of int | Bar of bool
let f (x : t) = x
|ocaml}
  in
  let range =
    let start = Position.create ~line:2 ~character:16 in
    let end_ = Position.create ~line:2 ~character:17 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct (enumerate cases)")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match x with | Foo _ -> _ | Bar _ -> _",
                "range": {
                  "start": { "line": 2, "character": 16 },
                  "end": { "line": 2, "character": 17 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct (enumerate cases)",
      "title": "Destruct (enumerate cases)"
    }
    |}]
;;

let%expect_test "can destruct in toplevel expect tests" =
  let source =
    {ocaml|
let describe (x : int option) = x
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:32 in
    let end_ = Position.create ~line:1 ~character:33 in
    Range.create ~start ~end_
  in
  (* A language ID the server doesn't know, as sent by some editors, makes it fall back to
     the file extension. *)
  let%map.Deferred () =
    print_code_actions
      source
      range
      ~path:"foo.mlt"
      ~language_id:"tuareg"
      ~filter:(find_action "destruct (enumerate cases)")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match x with | None -> _ | Some _ -> _",
                "range": {
                  "start": { "line": 1, "character": 32 },
                  "end": { "line": 1, "character": 33 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.mlt", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct (enumerate cases)",
      "title": "Destruct (enumerate cases)"
    }
    |}]
;;

let%expect_test "can destruct match line" =
  let source =
    {ocaml|
let f (x:bool) =
  match x
|ocaml}
  in
  let range =
    let start = Position.create ~line:2 ~character:5 in
    let end_ = Position.create ~line:2 ~character:5 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match x with\n  | false -> _\n  | true -> _",
                "range": {
                  "start": { "line": 2, "character": 2 },
                  "end": { "line": 2, "character": 9 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "can destruct match-with line" =
  let source =
    {ocaml|
    match (Ok 0) with
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:0 in
    let end_ = Position.create ~line:1 ~character:0 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match Ok 0 with\n    | Ok _ -> _\n    | Error _ -> _",
                "range": {
                  "start": { "line": 1, "character": 4 },
                  "end": { "line": 1, "character": 21 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "can destruct match-with line with parentheses" =
  let source =
    {ocaml|
    (match 0 with)
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:0 in
    let end_ = Position.create ~line:1 ~character:0 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match 0 with\n    | 0 -> _\n    | _ -> _",
                "range": {
                  "start": { "line": 1, "character": 5 },
                  "end": { "line": 1, "character": 17 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "can destruct match line with let =" =
  let source =
    {ocaml|
    let x = (match (Ok 0)
    )
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:0 in
    let end_ = Position.create ~line:1 ~character:0 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match Ok 0 with\n    | Ok _ -> _\n    | Error _ -> _",
                "range": {
                  "start": { "line": 1, "character": 13 },
                  "end": { "line": 1, "character": 25 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "can destruct case line" =
  let source =
    {ocaml|
type q =
| A
| B
| C
| D
let f (x: q) =
  match x with
  | C -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:8 ~character:0 in
    let end_ = Position.create ~line:8 ~character:0 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "\n  | A -> _\n  | B -> _\n  | D -> _",
                "range": {
                  "start": { "line": 8, "character": 10 },
                  "end": { "line": 8, "character": 10 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "can destruct hole" =
  let source =
    {ocaml|
let zip (type a b) (xs : a list) (ys : b list) : (a * b) list =
  match (xs, ys) with
  | (_, _) -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:3 ~character:5 in
    let end_ = Position.create ~line:3 ~character:5 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "([], _) -> _\n  | (_::_, _)",
                "range": {
                  "start": { "line": 3, "character": 4 },
                  "end": { "line": 3, "character": 10 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "destruct hole spacing" =
  let source =
    {ocaml|
type q =
| A
| B
| C
| D
let f (x: q) =
  match x with
  | _ -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:8 ~character:5 in
    let end_ = Position.create ~line:8 ~character:5 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "A -> _\n  | B -> _\n  | C -> _\n  | D",
                "range": {
                  "start": { "line": 8, "character": 4 },
                  "end": { "line": 8, "character": 5 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "destruct a case with a hole but not on the hole" =
  let source =
    {ocaml|
type q =
| A
| B
| C
| D
let f (x: q) =
  match x with
  | _ -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:8 ~character:2 in
    let end_ = Position.create ~line:8 ~character:2 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "A -> _\n  | B -> _\n  | C -> _\n  | D",
                "range": {
                  "start": { "line": 8, "character": 4 },
                  "end": { "line": 8, "character": 5 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "destruct uses the right number of newlines" =
  let source =
    {ocaml|
type t =
  | Very_long_name_for_for_the_first_case_so_that_merlin_will_use_multiple_lines
  | Almost_as_long_name_for_for_the_second_case
  | Another_long_name_for_for_the_third_case
;;
let f (x: t) =
  match x with
  |ocaml}
  in
  let range =
    let start = Position.create ~line:7 ~character:7 in
    let end_ = Position.create ~line:7 ~character:7 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match x with\n  | Very_long_name_for_for_the_first_case_so_that_merlin_will_use_multiple_lines -> _\n  | Almost_as_long_name_for_for_the_second_case -> _\n  | Another_long_name_for_for_the_third_case -> _",
                "range": {
                  "start": { "line": 7, "character": 2 },
                  "end": { "line": 7, "character": 14 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "destruct strips parentheses even on long lines" =
  let source =
    {ocaml|
type q =
  | Very_long_name_for_for_the_first_case_so_that_merlin_will_be_forced_to_use_multiple_lines
  | Almost_as_long_name_for_for_the_second_case
  | Another_long_name_for_for_the_third_case
  | Very_long_name_for_for_the_last_case_so_that_we_can_make_sure_we_handle_both_parens_and_line_breaks of int
;;
let f (x: q) =
  match x with
  | Almost_as_long_name_for_for_the_second_case -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:9 ~character:22 in
    let end_ = Position.create ~line:9 ~character:22 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "\n  | Very_long_name_for_for_the_first_case_so_that_merlin_will_be_forced_to_use_multiple_lines -> _\n  | Another_long_name_for_for_the_third_case -> _\n  | Very_long_name_for_for_the_last_case_so_that_we_can_make_sure_we_handle_both_parens_and_line_breaks      _ -> _",
                "range": {
                  "start": { "line": 9, "character": 52 },
                  "end": { "line": 9, "character": 52 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "destruct-line preserves necessary parentheses" =
  let source =
    {ocaml|
type _t =
  | A of int * int
  | B of string
;;

let f (x:_t) =
  match x with
|ocaml}
  in
  let range =
    let start = Position.create ~line:7 ~character:2 in
    let end_ = Position.create ~line:7 ~character:2 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "destruct-line")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "match x with\n  | A (_, _) -> _\n  | B _ -> _",
                "range": {
                  "start": { "line": 7, "character": 2 },
                  "end": { "line": 7, "character": 14 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "destruct-line (enumerate cases, use existing match)",
      "title": "Destruct-line (enumerate cases, use existing match)"
    }
    |}]
;;

let%expect_test "update-signatures adds new function args" =
  let impl_source =
    {ocaml|
type t = Foo of int | Bar of bool
let f (x : t) (d : bool) =
  match x with
  |Bar x -> x
  |Foo _ -> d
|ocaml}
  in
  let uri = DocumentUri.of_path "foo.ml" in
  let prep client = Test.openDocument ~client ~uri ~source:impl_source in
  let intf_source =
    {ocaml|
type t = Foo of int | Bar of bool
val f : t -> bool
|ocaml}
  in
  let range =
    let start = Position.create ~line:2 ~character:0 in
    let end_ = Position.create ~line:2 ~character:0 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions
      intf_source
      range
      ~prep
      ~path:"foo.mli"
      ~filter:(find_action "update_intf")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "val f : t -> bool -> bool\n",
                "range": {
                  "start": { "line": 2, "character": 0 },
                  "end": { "line": 2, "character": 17 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.mli", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "update_intf",
      "title": "Update signature(s) to match implementation"
    }
    |}]
;;

let%expect_test "update-signatures removes old function args" =
  let impl_source =
    {ocaml|
let f i s b =
  if b then String.length s > i else String.length s < i
|ocaml}
  in
  let uri = DocumentUri.of_path "foo.ml" in
  let prep client = Test.openDocument ~client ~uri ~source:impl_source in
  let intf_source =
    {ocaml|
val f : int -> string -> 'a list -> bool -> bool
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:10 in
    let end_ = Position.create ~line:1 ~character:10 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions
      intf_source
      range
      ~prep
      ~path:"foo.mli"
      ~filter:(find_action "update_intf")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "val f : int -> string -> bool -> bool\n",
                "range": {
                  "start": { "line": 1, "character": 0 },
                  "end": { "line": 1, "character": 48 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.mli", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "update_intf",
      "title": "Update signature(s) to match implementation"
    }
    |}]
;;

let%expect_test "update-signatures updates parameter types" =
  let impl_source =
    {ocaml|
let f i s l b =
  if b then List.length s > i else List.length l < i
  |ocaml}
  in
  let uri = DocumentUri.of_path "foo.ml" in
  let prep client = Test.openDocument ~client ~uri ~source:impl_source in
  let intf_source =
    {ocaml|
val f : int -> string -> 'a list -> bool -> bool
|ocaml}
  in
  let range =
    let start = Position.create ~line:1 ~character:1 in
    let end_ = Position.create ~line:1 ~character:12 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions
      intf_source
      range
      ~prep
      ~path:"foo.mli"
      ~filter:(find_action "update_intf")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "val f : int -> 'a list -> 'b list -> bool -> bool\n",
                "range": {
                  "start": { "line": 1, "character": 0 },
                  "end": { "line": 1, "character": 48 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.mli", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "update_intf",
      "title": "Update signature(s) to match implementation"
    }
    |}]
;;

let%expect_test "can combine cases with multiple RHSes" =
  let source =
    {ocaml|
    match card with
    | Ace -> _
    | King -> _
    | Queen -> "Face card!"
    | Jack -> "Face card?"
    | Number _ -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:3 ~character:3 in
    let end_ = Position.create ~line:6 ~character:6 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "combine-cases")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "    | King | Queen | Jack | Number _ -> _\n",
                "range": {
                  "start": { "line": 3, "character": 0 },
                  "end": { "line": 7, "character": 0 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "combine-cases",
      "title": "Combine-cases"
    }
    |}]
;;

let%expect_test "can combine cases with one unique RHS" =
  let source =
    {ocaml|
    match card with
    | Ace -> _
    | King -> _
    | Queen -> "Face card!"
    | Jack -> "Face card?"
    | Number _ -> _
|ocaml}
  in
  let range =
    let start = Position.create ~line:3 ~character:3 in
    let end_ = Position.create ~line:4 ~character:4 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "combine-cases")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "    | King | Queen -> \"Face card!\"\n",
                "range": {
                  "start": { "line": 3, "character": 0 },
                  "end": { "line": 5, "character": 0 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "combine-cases",
      "title": "Combine-cases"
    }
    |}]
;;

let%expect_test "can construct" =
  let source =
    {ocaml|
let rec zip_shortest (xs : 'a list) (ys : 'b list) : ('a * 'b) list =
  match (xs, ys) with
  | ([], _) | (_, []) -> []
  | (x::xs, y::ys) -> _
;;
|ocaml}
  in
  let range =
    let start = Position.create ~line:4 ~character:23 in
    let end_ = Position.create ~line:4 ~character:23 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "construct")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "[]",
                "range": {
                  "start": { "line": 4, "character": 22 },
                  "end": { "line": 4, "character": 23 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: []"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(_ :: _)",
                "range": {
                  "start": { "line": 4, "character": 22 },
                  "end": { "line": 4, "character": 23 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: (_ :: _)"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(zip_shortest _ _)",
                "range": {
                  "start": { "line": 4, "character": 22 },
                  "end": { "line": 4, "character": 23 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: (zip_shortest _ _)"
    }
    |}]
;;

let%expect_test "can construct with local variables" =
  let source =
    {ocaml|
let rec zip_shortest (xs : 'a list) (ys : 'b list) : ('a * 'b) list =
  match (xs, ys) with
  | ([], _) | (_, []) -> []
  | (x::xs, y::ys) -> ((x, y) :: (zip_shortest _ _))
;;
|ocaml}
  in
  let range =
    let start = Position.create ~line:4 ~character:50 in
    let end_ = Position.create ~line:4 ~character:50 in
    Range.create ~start ~end_
  in
  let%map.Deferred () =
    print_code_actions source range ~filter:(find_action "construct")
  in
  [%expect
    {|
    Code actions:
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "[]",
                "range": {
                  "start": { "line": 4, "character": 49 },
                  "end": { "line": 4, "character": 50 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: []"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "(_ :: _)",
                "range": {
                  "start": { "line": 4, "character": 49 },
                  "end": { "line": 4, "character": 50 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: (_ :: _)"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "x",
                "range": {
                  "start": { "line": 4, "character": 49 },
                  "end": { "line": 4, "character": 50 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: x"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "xs",
                "range": {
                  "start": { "line": 4, "character": 49 },
                  "end": { "line": 4, "character": 50 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: xs"
    }
    {
      "edit": {
        "documentChanges": [
          {
            "edits": [
              {
                "newText": "ys",
                "range": {
                  "start": { "line": 4, "character": 49 },
                  "end": { "line": 4, "character": 50 }
                }
              }
            ],
            "textDocument": { "uri": "file:///foo.ml", "version": 0 }
          }
        ]
      },
      "isPreferred": false,
      "kind": "construct",
      "title": "Construct: ys"
    }
    |}]
;;

let position_of_offset src x =
  assert (0 <= x && x < String.length src);
  let cnum = ref 0
  and lnum = ref 0 in
  for i = 0 to x - 1 do
    if src.[i] = '\n'
    then (
      incr lnum;
      cnum := 0)
    else incr cnum
  done;
  Position.create ~character:!cnum ~line:!lnum
;;

let parse_selection src =
  let start_pos =
    match String.index src '$' with
    | Some x -> x
    | None -> failwith "expected a selection opening mark"
  in
  let end_pos =
    match String.index_from src (start_pos + 1) '$' with
    | Some x ->
      if Option.is_some (String.index_from src (x + 1) '$')
      then failwith "unexpected third selection mark";
      x - 1 (* account for opening mark *)
    | None -> start_pos
  in
  let start = position_of_offset src start_pos in
  let end_ = position_of_offset src end_pos in
  let src' =
    String.filter_map src ~f:(function
      | '$' -> None
      | c -> Some c)
  in
  src', Range.create ~start ~end_
;;

let apply_code_action ?path ?diagnostics title source range =
  (* collect code action results *)
  let code_actions = ref None in
  let%map () =
    iter_code_actions ?path ?diagnostics ~source range (fun ca -> code_actions := Some ca)
  in
  let open Core.Option.Let_syntax in
  let%bind m_code_actions = !code_actions in
  let%bind code_actions = m_code_actions in
  let%bind edit =
    List.find_map code_actions ~f:(function
      | `CodeAction { title = t; edit = Some edit; _ } when t = title -> Some edit
      | _ -> None)
  in
  let%map changes = edit.documentChanges in
  List.concat_map changes ~f:(function
    | `TextDocumentEdit x ->
      List.map x.edits ~f:(function
        | `AnnotatedTextEdit (a : AnnotatedTextEdit.t) ->
          TextEdit.create ~newText:a.newText ~range:a.range
        | `TextEdit e -> e)
    | `CreateFile _ | `DeleteFile _ | `RenameFile _ -> [])
  |> TextEdit.For_testing.apply_edits source
;;

let code_action_test ?path ~title source =
  let src, range = parse_selection source in
  let%map result = apply_code_action ?path title src range in
  Option.iter result ~f:print_string
;;
