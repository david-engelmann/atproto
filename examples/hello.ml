(* Build a post the way an app would, with no network and no account.

     dune exec -- examples/hello.exe

   Everything here is computed locally: the links and hashtags in the
   text, the record, and the content hash (CID) a server would give it.
   To send it, sign in and call [Repo.create_record]; see cookbook.ml. *)

open Atproto.Facet
open Atproto.Records
open Atproto.Dag_cbor
open Atproto.Cid
open Atproto.Tid
open Atproto.At_uri

let () =
  let text = "Hello from OCaml! https://ocaml.org #atproto" in

  (* Facets mark the byte ranges that a client shows as links or tags. *)
  let facets = Facet.detect text in
  List.iter
    (fun facet ->
      let first, last = Facet.byte_range facet in
      Printf.printf "facet  %S\n" (String.sub text first (last - first)))
    facets;

  (* A fixed time, so that the output is the same on every run. *)
  let post =
    Records.post ~text ~created_at:"2026-12-22T12:00:00.000Z" ~langs:[ "en" ]
      ~facets ()
  in
  let cid = Cid.create (Dag_cbor.encode (Dag_cbor.of_yojson post)) in
  Printf.printf "cid    %s\n" (Cid.to_string cid);

  (* The address it would have in Alice's repo. *)
  let rkey = Tid.create 1_797_940_800_000_000L in
  let uri =
    Uri.record ~collection:"app.bsky.feed.post" ~rkey
      "did:plc:alice22222222222222222222"
  in
  Printf.printf "uri    %s\n" (Uri.to_string uri)
