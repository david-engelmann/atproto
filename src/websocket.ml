open Hash
open Base64url
open Tls_client

(** Minimal RFC 6455 client (wss:// TLS and ws:// cleartext). *)
module Websocket = struct
  type transport = Tls of Ssl.socket | Tcp of Unix.file_descr
  type t = { transport : transport }
  type parsed_url = { secure : bool; host : string; port : int; path : string }

  type message =
    | Text of string
    | Binary of string
    | Close of string
    | Ping of string
    | Pong of string

  exception Handshake_error of int * string

  exception Subprotocol_error of string
  (** RFC 6455 §4.1: the client offered [Sec-WebSocket-Protocol] but the
      101 response omitted it or named a protocol that was not offered. *)

  (** RFC 6455 magic GUID for [Sec-WebSocket-Accept]. *)
  let guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

  (** [Sec-WebSocket-Accept] from the client key (SHA-1 + GUID). *)
  let accept_key (sec_websocket_key : string) : string =
    Base64url.encode_std ~pad:true (Hash.sha1 (sec_websocket_key ^ guid))

  let ensure_rng = lazy (Mirage_crypto_rng_unix.use_default ())

  (* RFC 6455 §5.3: masking keys (and the handshake nonce) must come from
     a strong source of entropy, so a CSPRNG rather than [Random]. *)
  let random_bytes n =
    Lazy.force ensure_rng;
    Mirage_crypto_rng.generate n

  let mask_payload (key : string) (payload : string) : string =
    let out = Bytes.of_string payload in
    for i = 0 to Bytes.length out - 1 do
      Bytes.set out i
        (Char.chr (Char.code payload.[i] lxor Char.code key.[i mod 4]))
    done;
    Bytes.to_string out

  (** Encode one RFC 6455 frame. Clients mask by default. *)
  let encode_frame ?(fin = true) ?(mask = true) ~(opcode : int)
      (payload : string) : string =
    let buf = Buffer.create (String.length payload + 14) in
    let b0 = (if fin then 0x80 else 0) lor (opcode land 0x0f) in
    Buffer.add_char buf (Char.chr b0);
    let len = String.length payload in
    let mask_bit = if mask then 0x80 else 0 in
    if len < 126 then Buffer.add_char buf (Char.chr (mask_bit lor len))
    else if len < 65536 then (
      Buffer.add_char buf (Char.chr (mask_bit lor 126));
      Buffer.add_char buf (Char.chr ((len lsr 8) land 0xff));
      Buffer.add_char buf (Char.chr (len land 0xff)))
    else (
      Buffer.add_char buf (Char.chr (mask_bit lor 127));
      for shift = 7 downto 0 do
        Buffer.add_char buf (Char.chr ((len lsr (shift * 8)) land 0xff))
      done);
    let payload =
      if mask then (
        let key = random_bytes 4 in
        Buffer.add_string buf key;
        mask_payload key payload)
      else payload
    in
    Buffer.add_string buf payload;
    Buffer.contents buf

  type decoded_frame = { fin : bool; opcode : int; payload : string }

  (** Decode one frame by reading from [read_exact]. *)
  let decode_frame_header (read_exact : int -> string) : decoded_frame =
    let h = read_exact 2 in
    let b0 = Char.code h.[0] in
    let b1 = Char.code h.[1] in
    let fin = b0 land 0x80 <> 0 in
    let opcode = b0 land 0x0f in
    let masked = b1 land 0x80 <> 0 in
    let len7 = b1 land 0x7f in
    let payload_len =
      if len7 < 126 then len7
      else if len7 = 126 then
        let ext = read_exact 2 in
        (Char.code ext.[0] lsl 8) lor Char.code ext.[1]
      else
        let ext = read_exact 8 in
        let rec acc i n =
          if i = 8 then n else acc (i + 1) ((n lsl 8) lor Char.code ext.[i])
        in
        acc 0 0
    in
    let mask_key = if masked then read_exact 4 else "" in
    let payload = read_exact payload_len in
    let payload = if masked then mask_payload mask_key payload else payload in
    { fin; opcode; payload }

  (** Decode one frame from [bytes]; returns the frame and bytes consumed. *)
  let decode_frame_bytes (bytes : string) : decoded_frame * int =
    if String.length bytes < 2 then failwith "Websocket.decode_frame: truncated";
    let off = ref 2 in
    let read n =
      if !off + n > String.length bytes then
        failwith "Websocket.decode_frame: truncated";
      let s = String.sub bytes !off n in
      off := !off + n;
      s
    in
    let b0 = Char.code bytes.[0] in
    let b1 = Char.code bytes.[1] in
    let fin = b0 land 0x80 <> 0 in
    let opcode = b0 land 0x0f in
    let masked = b1 land 0x80 <> 0 in
    let len7 = b1 land 0x7f in
    let payload_len =
      if len7 < 126 then len7
      else if len7 = 126 then
        let ext = read 2 in
        (Char.code ext.[0] lsl 8) lor Char.code ext.[1]
      else
        let ext = read 8 in
        let rec acc i n =
          if i = 8 then n else acc (i + 1) ((n lsl 8) lor Char.code ext.[i])
        in
        acc 0 0
    in
    let mask_key = if masked then read 4 else "" in
    let payload = read payload_len in
    let payload = if masked then mask_payload mask_key payload else payload in
    ({ fin; opcode; payload }, !off)

  (* A signal that has a handler (Lwt has one for SIGCHLD) interrupts the
     system call. Nothing is lost, so try again. *)
  let rec uninterrupted f =
    match f () with
    | n -> n
    | exception
        ( Unix.Unix_error (Unix.EINTR, _, _)
        | Ssl.Read_error (Ssl.Error_want_read | Ssl.Error_want_write)
        | Ssl.Write_error (Ssl.Error_want_read | Ssl.Error_want_write) ) ->
        uninterrupted f

  let read_exact transport n =
    let buf = Bytes.create n in
    let rec loop off =
      if off = n then Bytes.to_string buf
      else
        let got =
          uninterrupted (fun () ->
              match transport with
              | Tls ssl -> Ssl.read ssl buf off (n - off)
              | Tcp fd -> Unix.read fd buf off (n - off))
        in
        if got = 0 then failwith "Websocket: connection closed";
        loop (off + got)
    in
    loop 0

  let write_all transport s =
    let buf = Bytes.of_string s in
    let rec loop off =
      if off >= Bytes.length buf then ()
      else
        let w =
          uninterrupted (fun () ->
              match transport with
              | Tls ssl -> Ssl.write ssl buf off (Bytes.length buf - off)
              | Tcp fd -> Unix.write fd buf off (Bytes.length buf - off))
        in
        if w = 0 then failwith "Websocket: write failed";
        loop (off + w)
    in
    loop 0

  (* [Ssl.shutdown] leaves the socket open. *)
  let close_transport transport =
    let fd =
      match transport with
      | Tls ssl ->
          (try Ssl.shutdown ssl with _ -> ());
          Ssl.file_descr_of_socket ssl
      | Tcp fd -> fd
    in
    (try Unix.shutdown fd Unix.SHUTDOWN_ALL with _ -> ());
    try Unix.close fd with _ -> ()

  (** Send [payload] as a frame (default opcode 2 / binary). *)
  let send (ws : t) ?(opcode = 2) (payload : string) : unit =
    write_all ws.transport (encode_frame ~opcode payload)

  (** Send a close frame (opcode 8). *)
  let send_close (ws : t) : unit = send ws ~opcode:8 ""

  (** Send a pong frame (opcode 10). *)
  let send_pong (ws : t) payload = send ws ~opcode:10 payload

  (** Read one raw frame. *)
  let recv_frame (ws : t) : decoded_frame =
    decode_frame_header (fun n -> read_exact ws.transport n)

  (** Read a complete message (continuation frames). Auto-replies to
      ping. Used by firehose / Jetstream / [subscribeLabels]. *)
  let recv_message (ws : t) : message =
    let rec collect opcode acc =
      let frame = recv_frame ws in
      let opcode = if frame.opcode = 0 then opcode else frame.opcode in
      let acc = acc ^ frame.payload in
      if not frame.fin then collect opcode acc
      else
        match opcode with
        | 1 -> Text acc
        | 2 -> Binary acc
        | 8 -> Close acc
        | 9 ->
            send_pong ws acc;
            Ping acc
        | 10 -> Pong acc
        | n -> failwith (Printf.sprintf "Websocket: unknown opcode %d" n)
    in
    collect 0 ""

  (** Parse [ws://] or [wss://] into host, port, and path. *)
  let parse_url (url : string) : parsed_url =
    let secure, rest =
      if String.length url >= 6 && String.sub url 0 6 = "wss://" then
        (true, String.sub url 6 (String.length url - 6))
      else if String.length url >= 5 && String.sub url 0 5 = "ws://" then
        (false, String.sub url 5 (String.length url - 5))
      else (true, url)
    in
    let hostport, path =
      match String.index_opt rest '/' with
      | None -> (rest, "/")
      | Some i ->
          (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    in
    let default_port = if secure then 443 else 80 in
    let host, port =
      match String.split_on_char ':' hostport with
      | [ h ] -> (h, default_port)
      | [ h; p ] -> (h, int_of_string p)
      | _ -> failwith "Websocket: invalid host"
    in
    { secure; host; port; path }

  (** [(host, port, path)] from a [ws://] or [wss://] URL. *)
  let parse_wss_url (url : string) : string * int * string =
    let p = parse_url url in
    (p.host, p.port, p.path)

  (** Host header authority ([host] or [host:port]). *)
  let authority (p : parsed_url) : string =
    if (p.secure && p.port = 443) || ((not p.secure) && p.port = 80) then p.host
    else Printf.sprintf "%s:%d" p.host p.port

  let read_handshake_response transport =
    let buf = Buffer.create 256 in
    let rec loop () =
      if Buffer.length buf > 8192 then
        failwith "Websocket: handshake response too large";
      let chunk = read_exact transport 1 in
      Buffer.add_string buf chunk;
      let s = Buffer.contents buf in
      let n = String.length s in
      if n >= 4 && String.sub s (n - 4) 4 = "\r\n\r\n" then s else loop ()
    in
    loop ()

  let header_value headers name =
    let name = String.lowercase_ascii name in
    let rec find = function
      | [] -> None
      | line :: rest -> (
          match String.index_opt line ':' with
          | None -> find rest
          | Some i ->
              let k = String.lowercase_ascii (String.sub line 0 i) in
              if k = name then
                let v = String.sub line (i + 1) (String.length line - i - 1) in
                Some (String.trim v)
              else find rest)
    in
    find headers

  let extra_header_lines (extra : (string * string) list) : string =
    String.concat ""
      (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) extra)

  (** [Sec-WebSocket-Protocol] values offered in [extra] handshake
      headers (Jetstream v2 [xrpc.v1.json]). *)
  let offered_subprotocols (extra : (string * string) list) : string list =
    List.flatten
      (List.map
         (fun (k, v) ->
           if String.lowercase_ascii k <> "sec-websocket-protocol" then []
           else
             List.filter
               (fun p -> p <> "")
               (List.map String.trim (String.split_on_char ',' v)))
         extra)

  (** RFC 6455 §4.1: if the client offered a subprotocol, the 101 must
      echo one of them. *)
  let check_subprotocol_echo ~(offered : string list) (echoed : string option) :
      unit =
    match offered with
    | [] -> ()
    | protocols -> (
        match echoed with
        | None ->
            raise
              (Subprotocol_error
                 "server omitted Sec-WebSocket-Protocol after client offer")
        | Some got ->
            let got = String.trim got in
            if not (List.mem got protocols) then
              raise
                (Subprotocol_error
                   (Printf.sprintf
                      "Sec-WebSocket-Protocol %S was not in the client offer"
                      got)))

  (** Open a WebSocket to [url] ([wss://] TLS or [ws://] cleartext).
      Optional [extra_headers] are sent on the handshake. The server's
      certificate is checked, and {!Tls_client.Certificate_error} raised if
      it isn't good for the host; [~tls_verify:false] turns that off. *)
  let connect ?(tls_verify = true) ?(extra_headers = []) (url : string) : t =
    let p = parse_url url in
    if p.secure then Ssl.init ();
    let he = Unix.gethostbyname p.host in
    if Array.length he.Unix.h_addr_list = 0 then
      failwith ("Websocket: could not resolve " ^ p.host);
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.set_nonblock fd;
    Unix.clear_nonblock fd;
    let open_transport () =
      Unix.connect fd (Unix.ADDR_INET (he.Unix.h_addr_list.(0), p.port));
      if p.secure then (
        let verify = tls_verify in
        let ssl = Ssl.embed_socket fd (Tls_client.context ~verify ()) in
        Tls_client.expect_host ~verify ssl p.host;
        (try Ssl.connect ssl
         with exn -> raise (Tls_client.handshake_error ssl p.host exn));
        Tls ssl)
      else Tcp fd
    in
    let transport =
      try open_transport ()
      with exn ->
        (try Unix.close fd with _ -> ());
        raise exn
    in
    let key = Base64url.encode_std ~pad:true (random_bytes 16) in
    let req =
      Printf.sprintf
        "GET %s HTTP/1.1\r\n\
         Host: %s\r\n\
         Upgrade: websocket\r\n\
         Connection: Upgrade\r\n\
         Sec-WebSocket-Key: %s\r\n\
         Sec-WebSocket-Version: 13\r\n\
         %s\r\n"
        p.path (authority p) key
        (extra_header_lines extra_headers)
    in
    write_all transport req;
    let resp = read_handshake_response transport in
    let lines = String.split_on_char '\n' resp in
    let status = String.trim (List.hd lines) in
    let headers = List.map String.trim (List.tl lines) in
    let status_code =
      if String.length status >= 12 then
        try int_of_string (String.sub status 9 3) with _ -> 0
      else 0
    in
    let read_error_body () =
      let len =
        match header_value headers "content-length" with
        | Some s -> ( try int_of_string s with _ -> 0)
        | None -> 0
      in
      if len > 0 && len <= 16384 then read_exact transport len else ""
    in
    let abort code body =
      close_transport transport;
      raise (Handshake_error (code, body))
    in
    if status_code <> 101 then abort status_code (read_error_body ());
    (match header_value headers "sec-websocket-accept" with
    | Some got ->
        let expected = accept_key key in
        if got <> expected then
          failwith "Websocket: Sec-WebSocket-Accept mismatch"
    | None -> failwith "Websocket: missing Sec-WebSocket-Accept");
    (* RFC 6455 §4.1: only when the client offered a subprotocol. *)
    (try
       check_subprotocol_echo
         ~offered:(offered_subprotocols extra_headers)
         (header_value headers "sec-websocket-protocol")
     with Subprotocol_error _ as exn ->
       close_transport transport;
       raise exn);
    { transport }

  (** Send close and shut down the transport. *)
  let close (ws : t) =
    (try send_close ws with _ -> ());
    close_transport ws.transport

  (** {!connect}, run [f], then {!close}. *)
  let with_connection ?tls_verify ?(extra_headers = []) url f =
    let ws = connect ?tls_verify ~extra_headers url in
    Fun.protect ~finally:(fun () -> close ws) (fun () -> f ws)
end
