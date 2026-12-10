module Publisher = Ocaml_lsp_server.Testing.Diagnostics_publisher
module Open_id = Ocaml_lsp_server.Testing.Document.Open_id

let uri = Lsp.Types.DocumentUri.of_path "/foo.ml"
let other_uri = Lsp.Types.DocumentUri.of_path "/bar.ml"

(* What a didOpen creates *)
type document =
  { uri : Lsp.Types.DocumentUri.t
  ; open_id : Open_id.t
  }

(* The test helpers, applied to the test's publisher *)
type functions =
  { open_document : Lsp.Types.DocumentUri.t -> version:int -> document
  ; change_document : document -> version:int -> unit
  ; close_document : document -> unit
  ; create_tracker : document -> version:int -> Publisher.Computation_tracker.t option
  ; print_decision : Publisher.Computation_tracker.t option -> name:string -> unit
  }

let test_impl ?(version_support = true) f =
  let publisher = Publisher.create ~version_support in
  let stamp document ~version = Publisher.Stamp.create document.open_id ~version in
  let open_document uri ~version =
    let document = { uri; open_id = Open_id.create () } in
    Publisher.set_current publisher uri (stamp document ~version);
    document
  in
  let change_document document ~version =
    Publisher.set_current publisher document.uri (stamp document ~version)
  in
  let close_document document = Publisher.remove publisher document.uri in
  let create_tracker document ~version =
    Publisher.create_computation_tracker publisher document.uri (stamp document ~version)
  in
  let print_decision computation_tracker ~name =
    let decision =
      match computation_tracker with
      | None -> "not computed"
      | Some computation_tracker ->
        (match
           (Publisher.get_computation_decision publisher computation_tracker
            : Publisher.Decision.t)
         with
         | Drop -> "drop"
         | Publish { version = None } -> "publish without version"
         | Publish { version = Some version } ->
           Printf.sprintf "publish with version %d" version)
    in
    Printf.printf "%s: %s\n" name decision
  in
  f { open_document; change_document; close_document; create_tracker; print_decision }
;;

let%expect_test "results are published with the version they were computed from" =
  test_impl (fun { open_document; change_document; create_tracker; print_decision; _ } ->
    let doc = open_document uri ~version:0 in
    print_decision (create_tracker doc ~version:0) ~name:"v0";
    [%expect {| v0: publish with version 0 |}];
    change_document doc ~version:1;
    print_decision (create_tracker doc ~version:1) ~name:"v1";
    [%expect {| v1: publish with version 1 |}])
;;

let%expect_test "no version without versionSupport" =
  test_impl
    ~version_support:false
    (fun { open_document; create_tracker; print_decision; _ } ->
       let doc = open_document uri ~version:0 in
       print_decision (create_tracker doc ~version:0) ~name:"v0";
       [%expect {| v0: publish without version |}])
;;

let%expect_test "a result for an older version finishing last is dropped" =
  test_impl (fun { open_document; change_document; create_tracker; print_decision; _ } ->
    let doc = open_document uri ~version:1 in
    let v1 = create_tracker doc ~version:1 in
    change_document doc ~version:2;
    let v2 = create_tracker doc ~version:2 in
    print_decision v2 ~name:"v2";
    [%expect {| v2: publish with version 2 |}];
    print_decision v1 ~name:"v1";
    [%expect {| v1: drop |}])
;;

let%expect_test "a result finishing after an edit is dropped, even if it finishes first" =
  test_impl (fun { open_document; change_document; create_tracker; print_decision; _ } ->
    let doc = open_document uri ~version:1 in
    let refresh = create_tracker doc ~version:1 in
    change_document doc ~version:2;
    print_decision refresh ~name:"refresh of v1";
    [%expect {| refresh of v1: drop |}];
    print_decision (create_tracker doc ~version:2) ~name:"v2";
    [%expect {| v2: publish with version 2 |}])
;;

let%expect_test "of two results for the same version, the one started last wins" =
  (* E.g. a configuration change or didSave while a computation is in flight. *)
  test_impl (fun { open_document; create_tracker; print_decision; _ } ->
    let doc = open_document uri ~version:1 in
    let first = create_tracker doc ~version:1 in
    let second = create_tracker doc ~version:1 in
    print_decision second ~name:"second";
    [%expect {| second: publish with version 1 |}];
    print_decision first ~name:"first";
    [%expect {| first: drop |}];
    let third = create_tracker doc ~version:1 in
    print_decision third ~name:"third";
    [%expect {| third: publish with version 1 |}])
;;

let%expect_test "results finishing after didClose are dropped" =
  test_impl (fun { open_document; close_document; create_tracker; print_decision; _ } ->
    let doc = open_document uri ~version:1 in
    let computation = create_tracker doc ~version:1 in
    close_document doc;
    print_decision computation ~name:"after close";
    [%expect {| after close: drop |}])
;;

let%expect_test
    "results for a closed and reopened document are dropped, even at the same version"
  =
  test_impl (fun { open_document; close_document; create_tracker; print_decision; _ } ->
    let first_open = open_document uri ~version:1 in
    let before_close = create_tracker first_open ~version:1 in
    close_document first_open;
    let second_open = open_document uri ~version:1 in
    print_decision before_close ~name:"open before close";
    [%expect {| open before close: drop |}];
    print_decision (create_tracker second_open ~version:1) ~name:"reopen";
    [%expect {| reopen: publish with version 1 |}])
;;

let%expect_test "results for a document reopened without didClose are dropped" =
  (* Two didOpens without a didClose in between is illegal client behavior in LSP, but
     it's nice to do the sane thing here anyway. *)
  test_impl (fun { open_document; create_tracker; print_decision; _ } ->
    let first_open = open_document uri ~version:1 in
    let before_reopen = create_tracker first_open ~version:1 in
    let (_ : document) = open_document uri ~version:1 in
    print_decision before_reopen ~name:"before reopen";
    [%expect {| before reopen: drop |}])
;;

let%expect_test "diagnostics aren't computed for documents that aren't tracked" =
  test_impl (fun { open_document; close_document; create_tracker; print_decision; _ } ->
    let never_opened = { uri; open_id = Open_id.create () } in
    print_decision (create_tracker never_opened ~version:0) ~name:"never opened";
    [%expect {| never opened: not computed |}];
    let doc = open_document uri ~version:1 in
    print_decision (create_tracker doc ~version:0) ~name:"outdated version";
    [%expect {| outdated version: not computed |}];
    close_document doc;
    print_decision (create_tracker doc ~version:1) ~name:"closed";
    [%expect {| closed: not computed |}])
;;

let%expect_test "documents are independent" =
  test_impl
    (fun
        { open_document; change_document; close_document; create_tracker; print_decision }
       ->
       let doc = open_document uri ~version:1 in
       let other_doc = open_document other_uri ~version:5 in
       let other = create_tracker other_doc ~version:5 in
       change_document doc ~version:2;
       close_document doc;
       print_decision other ~name:"other document";
       [%expect {| other document: publish with version 5 |}])
;;
