(* Everyday tasks with a password session, end to end: post with links,
   hashtags, and mentions; reply; like; follow; post an image; read a
   feed; handle an error; delete. The recipes in doc/cookbook.mld come
   from this file.

   It writes to the account, so it only runs against a local PDS: the
   official TestNetwork from scripts/local-atproto.sh (see
   .github/CONTRIBUTING.md), with alice.test and bob.test.

     ATP_LOCAL_PDS=1 ATP_SCHEME=http ATP_HOST=localhost:2583 \
     ATP_APPVIEW_HOST=localhost:2584 ATP_AUTH=alice.test:hunter2 \
       dune exec -- examples/cookbook.exe

   Everything it creates is deleted at the end. With ATP_PUBLIC=1 it
   also tails three posts from the public Jetstream. *)

open Atproto.Auth
open Atproto.Session
open Atproto.Identity
open Atproto.Repo
open Atproto.Records
open Atproto.Facet
open Atproto.Embed
open Atproto.Notification
open Atproto.Feed
open Atproto.Syntax
open Atproto.Error
open Atproto.At_uri
open Atproto.Jetstream

(* A 1x1 PNG. *)
let png =
  "\x89PNG\r\n\
   \x1a\n\
   \x00\x00\x00\rIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x06\x00\x00\x00\x1f\x15\xc4\x89\x00\x00\x00\rIDATx\x9cc\xf8\xcf\xc0\xf0\x1f\x00\x05\x00\x01\xff\x89\x99=\x1d\x00\x00\x00\x00IEND\xaeB`\x82"

let rkey_of uri = Option.get (Uri.of_string uri).rkey

let describe text (f : Facet.facet) =
  let a, b = Facet.byte_range f in
  let span = String.sub text a (b - a) in
  match f with
  | `Mention m ->
      Printf.sprintf "mention %s -> %s" span (List.hd m.features).did
  | `Link l -> Printf.sprintf "link    %s -> %s" span (List.hd l.features).uri
  | `Tag t -> Printf.sprintf "tag     %s -> %s" span (List.hd t.features).tag

(* The post a feed item shows. *)
let post_of : Feed.feed -> Feed.post = function
  | `Post p -> p.post
  | `Reply r -> r.post
  | `Repost r -> r.post

let cookbook () =
  (* Sign in. [~host] defaults to ATP_HOST; a full origin works too. *)
  let user, password = Auth.username_and_password_from_env in
  let s = Session.create_session user password in
  let me = s.auth.did in
  Printf.printf "signed in  %s\n" user;
  (* Post with a link, a hashtag, and a mention. Facets make them
     clickable; Facet.detect finds them, with UTF-8 byte offsets. *)
  let resolve_handle h =
    try Some (Identity.resolve_handle h).did with _ -> None
  in
  let text =
    "Hello from OCaml \xF0\x9F\x90\xAB #atproto https://atproto.com @bob.test"
  in
  let facets = Facet.detect ~resolve_handle text in
  let post =
    Repo.create_record_json s me Records.nsid_post
      (Records.post ~text ~created_at:(Syntax.now_datetime ()) ~facets ())
  in
  Printf.printf "posted     %s\n" (rkey_of post.uri);
  List.iter (fun f -> Printf.printf "  facet    %s\n" (describe text f)) facets;
  (* Reply: the root and the parent are both the post above. *)
  let parent : Notification.strong_ref = { uri = post.uri; cid = post.cid } in
  let reply =
    Repo.create_record_json s me Records.nsid_post
      (Records.post ~text:"And a reply." ~created_at:(Syntax.now_datetime ())
         ~reply:{ root = parent; parent } ())
  in
  Printf.printf "replied    %s\n" (rkey_of reply.uri);
  (* Like the post; follow bob. *)
  let like =
    Repo.create_record_json s me Records.nsid_like
      (Records.like ~uri:post.uri ~cid:post.cid
         ~created_at:(Syntax.now_datetime ()) ())
  in
  let bob = (Identity.resolve_handle "bob.test").did in
  let follow =
    Repo.create_record_json s me Records.nsid_follow
      (Records.follow ~subject:bob ~created_at:(Syntax.now_datetime ()) ())
  in
  Printf.printf "liked      %s\nfollowed   bob.test\n" (rkey_of like.uri);
  (* Post an image: upload the bytes, then embed the blob. *)
  let blob = Repo.upload_blob s ~content_type:"image/png" png in
  let image =
    Repo.create_record_json s me Records.nsid_post
      (Records.post ~text:"A very small picture."
         ~created_at:(Syntax.now_datetime ())
         ~embed:
           (Embed.images
              [
                Embed.image_of_blob ~alt:"One transparent pixel" ~cid:blob.cid
                  ~mime_type:blob.mime_type ~size:blob.size ();
              ])
         ())
  in
  Printf.printf "image      %s (%s, %d bytes)\n" (rkey_of image.uri)
    blob.mime_type blob.size;
  (* Read a record back, and the author feed from the AppView (which
     indexes posts a moment after they are written). *)
  let got =
    Repo.get_record_parsed ~session:s ~repo:me ~collection:Records.nsid_post
      ~rkey:(rkey_of post.uri) ()
  in
  Printf.printf "read back  \"%s\"\n"
    Yojson.Safe.Util.(got.value |> member "text" |> to_string);
  let rec in_feed n =
    let page = Feed.get_author_feed_page ~session:s ~actor:me ~limit:10 () in
    let found =
      List.find_opt (fun f -> (post_of f).uri = image.uri) page.feed
    in
    match found with
    | Some f -> Some (post_of f)
    | None when n = 0 -> None
    | None ->
        Unix.sleepf 0.5;
        in_feed (n - 1)
  in
  (match in_feed 20 with
  | Some p ->
      Printf.printf "feed       newest post by %s: \"%s\"\n" p.author.handle
        p.record.text
  | None -> print_endline "feed       the AppView has not indexed the post yet");
  (* Errors from the host raise Error.Xrpc_error (status, { error; message }). *)
  (match
     Repo.get_record_parsed ~session:s ~repo:me ~collection:Records.nsid_post
       ~rkey:"3zzzzzzzzzzzz" ()
   with
  | _ -> failwith "a missing record was returned"
  | exception Error.Xrpc_error (status, e) ->
      Printf.printf "error      HTTP %d %s\n" status e.error);
  (* Delete everything this run created. *)
  List.iter
    (fun (collection, (w : Repo.write_result)) ->
      ignore (Repo.delete_record s me collection (rkey_of w.uri)))
    [
      (Records.nsid_post, image);
      (Records.nsid_follow, follow);
      (Records.nsid_like, like);
      (Records.nsid_post, reply);
      (Records.nsid_post, post);
    ];
  print_endline "deleted    5 records"

(* Tail the public Jetstream: no account, no local network. *)
let jetstream () =
  let filter =
    {
      Jetstream.empty_filter with
      collections = [ Records.nsid_post ];
      kinds = [ Jetstream.Commit ];
    }
  in
  Jetstream.subscribe ~filter ~max_messages:3 (function
    | `Commit (c : Jetstream.commit) ->
        Printf.printf "jetstream  %s %s\n" c.operation c.collection
    | _ -> ())

let () =
  let local = Auth.env_truthy "ATP_LOCAL_PDS" in
  let public = Auth.env_truthy "ATP_PUBLIC" in
  if local then cookbook ();
  if public then jetstream ();
  if not (local || public) then
    print_endline
      "cookbook: writes to an account, so it runs only against a local PDS.\n\
       Start the TestNetwork (.github/CONTRIBUTING.md), then run it with\n\
       ATP_LOCAL_PDS=1 ATP_SCHEME=http ATP_HOST=localhost:2583\n\
       ATP_APPVIEW_HOST=localhost:2584 ATP_AUTH=alice.test:hunter2.\n\
       ATP_PUBLIC=1 also tails three posts from the public Jetstream."
