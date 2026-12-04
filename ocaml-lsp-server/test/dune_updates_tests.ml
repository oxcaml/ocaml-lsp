open Core
module Fiber = Ocaml_lsp_fiber
module Dune_subscriptions = Ocaml_lsp_server.Dune_subscriptions

let%expect_test "updates after one whose callback raised are still processed" =
  let updates = ref [ 1; 2; 3 ] in
  let await_update () =
    match !updates with
    | [] -> Fiber.return `Eof
    | update :: rest ->
      updates := rest;
      Fiber.return (`Ok update)
  in
  Fiber.run
    ~iter:(fun () -> failwith "unexpected suspension")
    (Dune_subscriptions.iter_updates
       ~await_update
       ~f:(fun update ->
         printf "update %d\n" update;
         if update = 2 then failwith "callback raised";
         Fiber.return ())
       ~on_error:(fun exns -> printf "on_error: %d exception(s)\n" (List.length exns)));
  [%expect
    {|
    update 1
    update 2
    on_error: 1 exception(s)
    update 3
    |}]
;;
