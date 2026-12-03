(* Read a did:plc document from the public PLC directory and print the
   parts a client uses: the handle claim, the signing key, and the PDS.
   Needs network. No ATP_AUTH. Did_plc.resolve takes an optional
   ?directory for a mirror. *)

open Atproto.Identity
open Atproto.Did_plc

let () =
  let did = (Identity.resolve_handle "jay.bsky.team").did in
  let d = Did_plc.resolve did in
  Printf.printf "id        %s\n" d.id;
  List.iter (Printf.printf "alias     %s\n") d.also_known_as;
  List.iter
    (fun (v : Did_plc.verification_method) ->
      Printf.printf "key       %s (%s)\n" v.id v.type_)
    d.verification_method;
  List.iter
    (fun (s : Did_plc.service) ->
      Printf.printf "service   %s %s\n" s.id s.service_endpoint)
    d.service
