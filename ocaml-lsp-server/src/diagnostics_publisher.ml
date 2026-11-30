open Import

module Stamp = struct
  type t =
    { open_id : Document.Open_id.t
    ; version : int
    }

  let create open_id ~version = { open_id; version }
  let of_document doc = create (Document.open_id doc) ~version:(Document.version doc)

  let equal t1 t2 =
    Document.Open_id.equal t1.open_id t2.open_id && Int.equal t1.version t2.version
  ;;
end

module Computation_tracker = struct
  type t =
    { uri : Uri.t
    ; stamp : Stamp.t
    ; id : int (** Computation id: increases with start order. *)
    }

  let uri t = t.uri
end

module Decision = struct
  type t =
    | Publish of { version : int option }
    | Drop
end

(** A document tracked by a [Diagnostics_publisher.t] *)
type document =
  { stamp : Stamp.t
  ; mutable last_published_computation : int option
  }

type t =
  { documents : (Uri.t, document) Hashtbl.t
  ; version_support : bool
    (** From the LSP spec: whether the client interprets the [version] property of the
        [textDocument/publishDiagnostics] notification's parameter. *)
  ; mutable next_computation_id : int
  }

let create ~version_support =
  { documents = Hashtbl.create (module Uri); version_support; next_computation_id = 0 }
;;

let set_current t uri stamp =
  Hashtbl.update t.documents uri ~f:(function
    | Some document when Stamp.equal document.stamp stamp -> document
    | Some _ | None -> { stamp; last_published_computation = None })
;;

let remove t uri = Hashtbl.remove t.documents uri

let create_computation_tracker t uri stamp =
  match Hashtbl.find t.documents uri with
  | Some document when Stamp.equal document.stamp stamp ->
    let id = t.next_computation_id in
    t.next_computation_id <- id + 1;
    Some { Computation_tracker.uri; stamp; id }
  | Some _ | None -> None
;;

let get_computation_decision t (computation : Computation_tracker.t) : Decision.t =
  match Hashtbl.find t.documents computation.uri with
  | None -> (* The document is no longer open *) Drop
  | Some document ->
    (* Only publish the computation if the document it relates to has the same stamp *)
    let is_current = Stamp.equal document.stamp computation.stamp in
    (* Only publish the computation if it is newer than the last published computation *)
    let is_newest =
      match document.last_published_computation with
      | None -> true
      | Some id -> computation.id > id
    in
    (match is_current && is_newest with
     | false -> Drop
     | true ->
       document.last_published_computation <- Some computation.id;
       Publish { version = Option.some_if t.version_support computation.stamp.version })
;;
