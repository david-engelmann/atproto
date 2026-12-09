open OUnit2
open Atproto.Auth

(** Shared skip for unauthenticated public-internet hops. Local
    TestNetwork stays on [ATP_LOCAL_PDS]; credential hops stay on
    [ATP_AUTH]. *)
let skip_unless_public () =
  skip_if
    (not Auth.public_live_enabled)
    "ATP_PUBLIC not set; public network hop skipped"

(** Handler for a public hop's exceptions. Skips when the network or the
    host is the likely cause (timeouts, connection errors, auth policy,
    rate limits, 5xx). Re-raises what points at this library: a failed
    assertion, a response it could not decode, or HTTP 400 for a request
    it built. *)
let skip_on_host_error what exn =
  match exn with
  | OUnitTest.OUnit_failure _ | Yojson.Json_error _
  | Yojson.Safe.Util.Type_error _ | Atproto.Dag_cbor.Dag_cbor.Decode_error _
  | Atproto.Error.Error.Xrpc_error (400, _) ->
      raise exn
  | _ -> skip_if true (what ^ Printexc.to_string exn)
