(* Copy-paste public-network example. Needs network. No ATP_AUTH.
   resolveHandle goes to the entryway (ATP_HOST / bsky.social).
   resolve then reads the DID document to find the handle and the PDS.
   ATP_PUBLIC only gates live tests. *)

open Atproto.Identity

let () =
  let did = (Identity.resolve_handle "jay.bsky.team").did in
  Printf.printf "jay.bsky.team -> %s\n%!" did;
  let r = Identity.resolve did in
  let show = function Some s -> s | None -> "(none)" in
  Printf.printf "handle %s\npds    %s\n%!" (show r.handle) (show r.pds)
