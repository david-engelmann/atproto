(* Read a public repository with no session. Resolve the handle, find its
   PDS, then describe the repo, list a collection, and fetch one record
   from that PDS. Needs network. No ATP_AUTH.

   The calls go to the account's own PDS because the shared entryway
   host (bsky.social) does not answer describeRepo or listRecords for
   this client as of 2026-12-03. *)

open Atproto.Identity
open Atproto.Repo

let () =
  let repo = "jay.bsky.team" in
  let pds =
    match (Identity.resolve repo).pds with
    | Some url -> Identity.host_of_service_endpoint url
    | None ->
        prerr_endline "no PDS in the DID document";
        exit 1
  in
  Printf.printf "pds    %s\n" pds;
  let d = Repo.describe_repo_parsed ~host:pds ~repo () in
  Printf.printf "handle %s\ndid    %s\nhandleIsCorrect %b\n" d.handle d.did
    d.handle_is_correct;
  Printf.printf "has app.bsky.actor.profile %b\n"
    (List.mem "app.bsky.actor.profile" d.collections);
  let l =
    Repo.list_records_parsed ~host:pds ~repo
      ~collection:"app.bsky.actor.profile" ~limit:1 ()
  in
  Printf.printf "profile records listed %d\n" (List.length l.records);
  let r =
    Repo.get_record_parsed ~host:pds ~repo ~collection:"app.bsky.actor.profile"
      ~rkey:"self" ()
  in
  Printf.printf "record %s\n" r.uri;
  Printf.printf "type   %s\n"
    Yojson.Safe.Util.(r.value |> member "$type" |> to_string)
