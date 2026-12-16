module Dune = Ocaml_lsp_server.For_tests.Dune

let run fiber = Lev_fiber.run (fun () -> fiber) |> Lev_fiber.Error.ok_exn

let%expect_test "cleanup runs once before reporting an RPC error" =
  let cleanups = ref 0 in
  run
    (Dune.run_with_cleanup
       ~run:(fun () -> Fiber.of_thunk (fun () -> raise Exit))
       ~cleanup:(fun () ->
         incr cleanups;
         Fiber.return ())
       ~on_error:(fun _ ->
         Printf.printf "cleanups while reporting: %d\n" !cleanups;
         Fiber.return ()));
  Printf.printf "total cleanups: %d\n" !cleanups;
  [%expect
    {|
    cleanups while reporting: 1
    total cleanups: 1
    |}]
;;

let%expect_test "updates after one whose callback raised are still processed" =
  let updates = ref [ 1; 2; 3 ] in
  let next () =
    match !updates with
    | [] -> Fiber.return None
    | update :: rest ->
      updates := rest;
      Fiber.return (Some update)
  in
  run
    (Dune.iter_updates
       ~next
       ~f:(fun update ->
         Printf.printf "update %d\n" update;
         if update = 2 then failwith "callback raised";
         Fiber.return ())
       ~on_error:(fun exns ->
         Printf.printf "on_error: %d exception(s)\n" (List.length exns)));
  [%expect
    {|
    update 1
    update 2
    on_error: 1 exception(s)
    update 3
    |}]
;;
