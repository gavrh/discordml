type state = Disconnected | Connecting | Connected | Reconnecting | Closed

module Player = struct
  type state = Idle | Playing | Paused
  type resource_state = Pending | Playing | Paused | Finished

  type source =
    | Pcm of (unit -> int array option)
    | Pcm_frames of int array array
    | Opus of (unit -> string option)
    | Opus_frames of string array

  type resource = {
    id : int;
    source : source;
    mutable state : resource_state;
    mutable position : int;
    metadata : (string * string) list;
  }

  type frame = Pcm_frame of int array | Opus_frame of string

  type t = {
    queue : resource Queue.t;
    mutable current : resource option;
    mutable state : state;
    mutable volume : float;
    mutable next_id : int;
    mutable running : bool;
    mutable start : unit -> unit;
    mutex : Eio.Mutex.t;
    cond : Eio.Condition.t;
  }

  let create () =
    {
      queue = Queue.create ();
      current = None;
      state = Idle;
      volume = 1.;
      next_id = 1;
      running = false;
      start = (fun () -> ());
      mutex = Eio.Mutex.create ();
      cond = Eio.Condition.create ();
    }

  let attach (p : t) (start : unit -> unit) : unit = p.start <- start
  let state (p : t) : state = Eio.Mutex.use_ro p.mutex (fun () -> p.state)
  let volume (p : t) : float = Eio.Mutex.use_ro p.mutex (fun () -> p.volume)

  let current (p : t) : resource option =
    Eio.Mutex.use_ro p.mutex (fun () -> p.current)

  let resource_id (r : resource) : int = r.id
  let resource_state (r : resource) : resource_state = r.state
  let resource_position (r : resource) : int = r.position
  let resource_metadata (r : resource) : (string * string) list = r.metadata

  let clamp_volume (v : float) : float =
    if v < 0. then 0. else if v > 1. then 1. else v

  let set_volume (p : t) (v : float) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        p.volume <- clamp_volume v)

  let promote (p : t) : unit =
    if Queue.is_empty p.queue then begin
      p.current <- None;
      p.state <- Idle
    end
    else begin
      let resource = Queue.pop p.queue in
      resource.state <- Playing;
      p.current <- Some resource;
      p.state <- Playing
    end

  let enqueue (p : t) ?(metadata = []) (source : source) : resource =
    let resource, start =
      Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
          let resource =
            { id = p.next_id; source; state = Pending; position = 0; metadata }
          in
          p.next_id <- p.next_id + 1;
          match p.current with
          | None ->
              resource.state <- Playing;
              p.current <- Some resource;
              p.state <- Playing;
              (resource, true)
          | Some _ ->
              Queue.add resource p.queue;
              (resource, false))
    in
    if start then p.start ();
    resource

  let pause (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        match p.current with
        | Some resource when resource.state = Playing ->
            resource.state <- Paused;
            p.state <- Paused;
            Eio.Condition.broadcast p.cond
        | _ -> ())

  let resume (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        match p.current with
        | Some resource when resource.state = Paused ->
            resource.state <- Playing;
            p.state <- Playing;
            Eio.Condition.broadcast p.cond
        | _ -> ())

  let skip (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        (match p.current with Some r -> r.state <- Finished | None -> ());
        promote p;
        Eio.Condition.broadcast p.cond)

  let stop (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        (match p.current with Some r -> r.state <- Finished | None -> ());
        Queue.iter (fun (r : resource) -> r.state <- Finished) p.queue;
        Queue.clear p.queue;
        p.current <- None;
        p.state <- Idle;
        Eio.Condition.broadcast p.cond)

  let clear (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        Queue.iter (fun (r : resource) -> r.state <- Finished) p.queue;
        Queue.clear p.queue)

  let seek (p : t) (position : int) : bool =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        match p.current with
        | Some ({ source = Pcm_frames frames; _ } as resource) ->
            resource.position <- max 0 (min position (Array.length frames));
            true
        | Some ({ source = Opus_frames frames; _ } as resource) ->
            resource.position <- max 0 (min position (Array.length frames));
            true
        | Some _ | None -> false)

  let continue (p : t) (resource : resource) : bool =
    Eio.Mutex.use_ro p.mutex (fun () ->
        resource.state <> Finished
        && match p.current with Some r -> r == resource | None -> false)

  let wait_unpaused (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        while p.state = Paused do
          Eio.Condition.await p.cond p.mutex
        done)

  let advance (p : t) (resource : resource) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        resource.position <- resource.position + 1)

  let next_frame (p : t) (resource : resource) : frame option =
    match resource.source with
    | Pcm source -> (
        match source () with
        | Some pcm ->
            advance p resource;
            Some (Pcm_frame pcm)
        | None -> None)
    | Opus source -> (
        match source () with
        | Some opus ->
            advance p resource;
            Some (Opus_frame opus)
        | None -> None)
    | Pcm_frames frames ->
        Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
            if resource.position >= Array.length frames then None
            else begin
              let pcm = frames.(resource.position) in
              resource.position <- resource.position + 1;
              Some (Pcm_frame pcm)
            end)
    | Opus_frames frames ->
        Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
            if resource.position >= Array.length frames then None
            else begin
              let opus = frames.(resource.position) in
              resource.position <- resource.position + 1;
              Some (Opus_frame opus)
            end)

  let finish (p : t) (resource : resource) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        if resource.state <> Finished then resource.state <- Finished;
        (match p.current with
        | Some r when r == resource -> promote p
        | _ -> ());
        Eio.Condition.broadcast p.cond)

  let take_current (p : t) : resource option =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        match p.current with
        | Some resource when resource.state <> Finished -> Some resource
        | Some _ ->
            promote p;
            p.current
        | None ->
            promote p;
            p.current)

  let claim (p : t) : bool =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () ->
        if p.running then false
        else begin
          p.running <- true;
          true
        end)

  let release (p : t) : unit =
    Eio.Mutex.use_rw ~protect:true p.mutex (fun () -> p.running <- false)
end

module Received = struct
  type t = {
    user_id : string option;
    ssrc : int;
    sequence : int;
    timestamp : int;
    pcm : int array;
  }

  let user_id (r : t) : string option = r.user_id
  let ssrc (r : t) : int = r.ssrc
  let sequence (r : t) : int = r.sequence
  let timestamp (r : t) : int = r.timestamp
  let pcm (r : t) : int array = r.pcm
end

module Ssrc_map = struct
  type t = {
    by_ssrc : (int, string) Hashtbl.t;
    by_user : (string, int) Hashtbl.t;
  }

  let create () = { by_ssrc = Hashtbl.create 0; by_user = Hashtbl.create 0 }

  let clear (t : t) : unit =
    Hashtbl.clear t.by_ssrc;
    Hashtbl.clear t.by_user

  let add (t : t) ~(ssrc : int) ~(user_id : string) : unit =
    (match Hashtbl.find_opt t.by_ssrc ssrc with
    | Some old_user when old_user <> user_id ->
        Hashtbl.remove t.by_user old_user
    | _ -> ());
    (match Hashtbl.find_opt t.by_user user_id with
    | Some old_ssrc when old_ssrc <> ssrc -> Hashtbl.remove t.by_ssrc old_ssrc
    | _ -> ());
    Hashtbl.replace t.by_ssrc ssrc user_id;
    Hashtbl.replace t.by_user user_id ssrc

  let user (t : t) (ssrc : int) : string option =
    Hashtbl.find_opt t.by_ssrc ssrc

  let ssrc (t : t) (user_id : string) : int option =
    Hashtbl.find_opt t.by_user user_id

  let remove_user (t : t) (user_id : string) : unit =
    match Hashtbl.find_opt t.by_user user_id with
    | Some ssrc ->
        Hashtbl.remove t.by_user user_id;
        Hashtbl.remove t.by_ssrc ssrc
    | None -> ()
end

module Speaking = struct
  type t = (int, bool) Hashtbl.t

  let create () : t = Hashtbl.create 0
  let clear (t : t) : unit = Hashtbl.clear t

  let set (t : t) ~(ssrc : int) ~(speaking : bool) : unit =
    Hashtbl.replace t ssrc speaking

  let is_speaking (t : t) (ssrc : int) : bool =
    Option.value ~default:false (Hashtbl.find_opt t ssrc)

  let remove (t : t) (ssrc : int) : unit = Hashtbl.remove t ssrc
end

module Rtp = struct
  type header = {
    version : int;
    payload_type : int;
    sequence : int;
    timestamp : int;
    ssrc : int;
    header_length : int;
  }

  let parse_header (data : string) : header option =
    let length = String.length data in
    if length < 12 then None
    else
      let first = Char.code data.[0] in
      let version = first lsr 6 in
      if version <> 2 then None
      else
        let csrc_count = first land 0x0f in
        let has_extension = first land 0x10 <> 0 in
        let base = 12 + (4 * csrc_count) in
        if length < base then None
        else if has_extension then
          begin if length < base + 4 then None
          else
            let extension_words =
              (Char.code data.[base + 2] lsl 8) lor Char.code data.[base + 3]
            in
            let header_length = base + 4 + (4 * extension_words) in
            if length < header_length then None
            else
              Some
                {
                  version;
                  payload_type = Char.code data.[1] land 0x7f;
                  sequence = (Char.code data.[2] lsl 8) lor Char.code data.[3];
                  timestamp =
                    (Char.code data.[4] lsl 24)
                    lor (Char.code data.[5] lsl 16)
                    lor (Char.code data.[6] lsl 8)
                    lor Char.code data.[7];
                  ssrc =
                    (Char.code data.[8] lsl 24)
                    lor (Char.code data.[9] lsl 16)
                    lor (Char.code data.[10] lsl 8)
                    lor Char.code data.[11];
                  header_length;
                }
          end
        else
          Some
            {
              version;
              payload_type = Char.code data.[1] land 0x7f;
              sequence = (Char.code data.[2] lsl 8) lor Char.code data.[3];
              timestamp =
                (Char.code data.[4] lsl 24)
                lor (Char.code data.[5] lsl 16)
                lor (Char.code data.[6] lsl 8)
                lor Char.code data.[7];
              ssrc =
                (Char.code data.[8] lsl 24)
                lor (Char.code data.[9] lsl 16)
                lor (Char.code data.[10] lsl 8)
                lor Char.code data.[11];
              header_length = base;
            }

  let payload (data : string) : string option =
    match parse_header data with
    | None -> None
    | Some header ->
        let length = String.length data in
        let padding =
          if Char.code data.[0] land 0x20 = 0 then 0
          else Char.code data.[length - 1]
        in
        if padding > length - header.header_length then None
        else
          Some
            (String.sub data header.header_length
               (length - header.header_length - padding))
end

module Status = struct
  type t = {
    opus : bool;
    opus_error : string option;
    dave : bool;
    dave_error : string option;
    dave_protocol_version : int;
    encryption_modes : string list;
    platform : string;
  }

  let create () : t =
    let opus = P_opus.available () in
    let dave = P_dave.available () in
    {
      opus;
      opus_error = (if opus then None else Some (P_opus.load_error ()));
      dave;
      dave_error = (if dave then None else Some (P_dave.load_error ()));
      dave_protocol_version =
        (if dave then P_dave.max_protocol_version () else 0);
      encryption_modes =
        [
          P_crypto.string_of_mode P_crypto.Aes256_gcm_rtpsize;
          P_crypto.string_of_mode P_crypto.Xchacha20_poly1305_rtpsize;
        ];
      platform = Sys.os_type;
    }

  let opus (s : t) : bool = s.opus
  let opus_error (s : t) : string option = s.opus_error
  let dave (s : t) : bool = s.dave
  let dave_error (s : t) : string option = s.dave_error
  let dave_protocol_version (s : t) : int = s.dave_protocol_version
  let encryption_modes (s : t) : string list = s.encryption_modes
  let platform (s : t) : string = s.platform

  let to_string (s : t) : string =
    let library name available error =
      if available then name ^ ": available"
      else
        name ^ ": unavailable"
        ^
        match error with
        | Some message when message <> "" -> " (" ^ message ^ ")"
        | _ -> ""
    in
    String.concat "\n"
      [
        library "libopus" s.opus s.opus_error;
        library "libdave" s.dave s.dave_error;
        Printf.sprintf "dave protocol: %d" s.dave_protocol_version;
        "encryption modes: " ^ String.concat ", " s.encryption_modes;
        "platform: " ^ s.platform;
      ]
end

type udp = {
  udp_send : Cstruct.t list -> unit;
  udp_recv : Cstruct.t -> Eio.Net.Sockaddr.datagram * int;
  udp_close : unit -> unit;
}

type t = {
  sw : Eio.Switch.t;
  connect_ws : sw:Eio.Switch.t -> string -> Discord_private.P_ws.t;
  make_udp : sw:Eio.Switch.t -> ip:string -> port:int -> udp;
  clock : [ `Clock of float ] Eio.Time.clock;
  user_id : string;
  guild_id : string;
  channel_id : string;
  mutable self_mute : bool;
  mutable self_deaf : bool;
  send_gateway : Yojson.Safe.t -> unit;
  mutable state : state;
  mutable session_id : string option;
  mutable server : (string * string) option;
  mutable ssrc : int option;
  mutable stopping : bool;
  mutable voice_sw : Eio.Switch.t option;
  mutable conn : Discord_private.P_ws.t option;
  mutable udp : udp option;
  mutable key : string option;
  mutable mode : P_crypto.mode option;
  mutable dave : P_dave.session option;
  mutable dave_version : int;
  mutable dave_initialized : int option;
  mutable dave_external_sender : string option;
  mutable dave_ready : bool;
  mutable encryptor : P_dave.encryptor option;
  mutable sequence : int;
  mutable timestamp : int;
  mutable nonce : int;
  mutable last_seq : int;
  mutable acked : bool;
  mutable heartbeat_interval : float option;
  mutable speaking : bool;
  recognized_users : (string, unit) Hashtbl.t;
  pending_transitions : (int, int) Hashtbl.t;
  cond : Eio.Condition.t;
  cond_mutex : Eio.Mutex.t;
  ws_send_mutex : Eio.Mutex.t;
  state_handlers : (t -> state -> unit) list Atomic.t;
  state_mutex : Eio.Mutex.t;
  state_cond : Eio.Condition.t;
  player : Player.t;
  maps_mutex : Eio.Mutex.t;
  ssrc_users : Ssrc_map.t;
  speaking_map : Speaking.t;
  dave_generation : int Atomic.t;
  receive_mutex : Eio.Mutex.t;
  receive_cond : Eio.Condition.t;
  received : Received.t Queue.t;
  mutable receive_enabled : bool;
  mutable udp_loop_started : bool;
}

let guild_id (t : t) : string = t.guild_id
let channel_id (t : t) : string = t.channel_id
let state (t : t) : state = t.state
let ssrc (t : t) : int option = t.ssrc
let self_mute (t : t) : bool = t.self_mute
let self_deaf (t : t) : bool = t.self_deaf
let player (t : t) : Player.t = t.player

let on_state_change (t : t) (f : t -> state -> unit) : unit =
  let rec add () =
    let current = Atomic.get t.state_handlers in
    if not (Atomic.compare_and_set t.state_handlers current (f :: current)) then
      add ()
  in
  add ()

let set_state (t : t) (state : state) : unit =
  Eio.Mutex.use_rw ~protect:true t.state_mutex (fun () ->
      t.state <- state;
      Eio.Condition.broadcast t.state_cond);
  Eio.Mutex.use_rw ~protect:true t.receive_mutex (fun () ->
      Eio.Condition.broadcast t.receive_cond);
  List.iter
    (fun f ->
      Eio.Fiber.fork ~sw:t.sw (fun () ->
          try f t state with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              prerr_endline
                ("discordml: voice state handler raised: "
               ^ Printexc.to_string exn)))
    (Atomic.get t.state_handlers)

let wait_for_state ?(timeout : float option) (t : t) (target : state) : bool =
  let wait () =
    Eio.Mutex.use_ro t.state_mutex (fun () ->
        while t.state <> target && t.state <> Closed do
          Eio.Condition.await t.state_cond t.state_mutex
        done;
        t.state = target)
  in
  match timeout with
  | None -> wait ()
  | Some seconds -> (
      if seconds <= 0. then t.state = target
      else
        match
          Eio.Time.with_timeout t.clock seconds (fun () -> Ok (wait ()))
        with
        | Ok connected -> connected
        | Error `Timeout -> false)

let wait_connected ?(timeout : float option) (t : t) : bool =
  wait_for_state ?timeout t Connected

let send_json (t : t) (json : Yojson.Safe.t) : unit =
  match t.conn with
  | None -> ()
  | Some conn ->
      Eio.Mutex.use_rw ~protect:true t.ws_send_mutex (fun () ->
          if not (Discord_private.P_ws.is_closed conn) then
            Discord_private.P_ws.send_text conn (Yojson.Safe.to_string json))

let send_binary (t : t) (payload : string) : unit =
  match t.conn with
  | None -> ()
  | Some conn ->
      Eio.Mutex.use_rw ~protect:true t.ws_send_mutex (fun () ->
          if not (Discord_private.P_ws.is_closed conn) then
            Discord_private.P_ws.send_binary conn payload)

let now_ms (t : t) : int = int_of_float (Eio.Time.now t.clock *. 1000.)

let send_heartbeat (t : t) : unit =
  let d = `Assoc [ ("t", `Int (now_ms t)); ("seq_ack", `Int t.last_seq) ] in
  send_json t (`Assoc [ ("op", `Int 3); ("d", d) ]);
  t.acked <- false

let heartbeat_loop (t : t) (sw : Eio.Switch.t) : unit =
  match t.heartbeat_interval with
  | None -> ()
  | Some interval ->
      let rec loop () =
        Eio.Time.sleep t.clock interval;
        if not t.acked then
          Eio.Switch.fail sw (Failure "voice: heartbeat ack timeout")
        else begin
          send_heartbeat t;
          loop ()
        end
      in
      loop ()

let send_voice_state (t : t) (channel_id : string option) : unit =
  let d =
    `Assoc
      [
        ("guild_id", `String t.guild_id);
        ( "channel_id",
          match channel_id with Some id -> `String id | None -> `Null );
        ("self_mute", `Bool t.self_mute);
        ("self_deaf", `Bool t.self_deaf);
      ]
  in
  t.send_gateway (`Assoc [ ("op", `Int 4); ("d", d) ])

let close_conn (t : t) : unit =
  match t.conn with
  | Some conn ->
      Eio.Mutex.use_rw ~protect:true t.ws_send_mutex (fun () ->
          Discord_private.P_ws.close conn)
  | None -> ()

let request_reconnect (t : t) : unit = close_conn t

let on_session (t : t) (session_id : string) : unit =
  let changed =
    Eio.Mutex.use_rw ~protect:false t.cond_mutex (fun () ->
        let changed = t.session_id <> Some session_id in
        t.session_id <- Some session_id;
        changed)
  in
  if changed && t.state = Connected then request_reconnect t;
  Eio.Condition.broadcast t.cond

let on_server (t : t) ~(token : string) ~(endpoint : string) : unit =
  let changed =
    Eio.Mutex.use_rw ~protect:false t.cond_mutex (fun () ->
        let changed =
          match t.server with
          | Some (old_token, old_endpoint) ->
              old_token <> token || old_endpoint <> endpoint
          | None -> true
        in
        t.server <- Some (token, endpoint);
        changed)
  in
  if changed && t.state = Connected then request_reconnect t;
  Eio.Condition.broadcast t.cond

let dave_add_recognized_user (t : t) (user_id : string) : unit =
  Hashtbl.replace t.recognized_users user_id ();
  match t.dave with
  | Some session -> P_dave.session_add_recognized_user session user_id
  | None -> ()

let dave_remove_recognized_user (t : t) (user_id : string) : unit =
  Hashtbl.remove t.recognized_users user_id;
  match t.dave with
  | Some session -> P_dave.session_remove_recognized_user session user_id
  | None -> ()

let register_ssrc (t : t) ~(ssrc : int) ~(user_id : string) : unit =
  Eio.Mutex.use_rw ~protect:true t.maps_mutex (fun () ->
      Ssrc_map.add t.ssrc_users ~ssrc ~user_id)

let remove_ssrc_user (t : t) (user_id : string) : unit =
  Eio.Mutex.use_rw ~protect:true t.maps_mutex (fun () ->
      match Ssrc_map.ssrc t.ssrc_users user_id with
      | Some ssrc ->
          Speaking.remove t.speaking_map ssrc;
          Ssrc_map.remove_user t.ssrc_users user_id
      | None -> ())

let set_speaking (t : t) ~(ssrc : int) ~(speaking : bool) : unit =
  Eio.Mutex.use_rw ~protect:true t.maps_mutex (fun () ->
      Speaking.set t.speaking_map ~ssrc ~speaking)

let clear_receive_maps (t : t) : unit =
  Eio.Mutex.use_rw ~protect:true t.maps_mutex (fun () ->
      Ssrc_map.clear t.ssrc_users;
      Speaking.clear t.speaking_map);
  Eio.Mutex.use_rw ~protect:true t.receive_mutex (fun () ->
      Queue.clear t.received;
      Eio.Condition.broadcast t.receive_cond)

let on_user_update (t : t) ~(user_id : string) ~(channel_id : string option) :
    unit =
  if user_id <> t.user_id then
    match channel_id with
    | Some channel_id when channel_id = t.channel_id ->
        dave_add_recognized_user t user_id
    | _ ->
        remove_ssrc_user t user_id;
        dave_remove_recognized_user t user_id

let wait_ready (t : t) : unit =
  Eio.Mutex.use_ro t.cond_mutex (fun () ->
      while (not t.stopping) && (t.session_id = None || t.server = None) do
        Eio.Condition.await t.cond t.cond_mutex
      done)

let set_mode (t : t) (mode : P_crypto.mode) : unit = t.mode <- Some mode

let choose_mode (t : t) (modes : string list) : P_crypto.mode =
  let has mode = List.mem (P_crypto.string_of_mode mode) modes in
  if has P_crypto.Aes256_gcm_rtpsize then P_crypto.Aes256_gcm_rtpsize
  else if has P_crypto.Xchacha20_poly1305_rtpsize then
    P_crypto.Xchacha20_poly1305_rtpsize
  else
    failwith
      ("voice: no supported encryption mode (offered: "
     ^ String.concat ", " modes ^ ")")

let int_of_bytes (json : Yojson.Safe.t) : string =
  let open Yojson.Safe.Util in
  match json with
  | `List bytes ->
      let b = Bytes.create (List.length bytes) in
      List.iteri
        (fun i value -> Bytes.set b i (Char.chr (to_int value land 0xff)))
        bytes;
      Bytes.unsafe_to_string b
  | `String s -> s
  | _ -> failwith "voice: invalid secret_key"

let setup_udp ~(net : 'a Eio.Net.t) ~(sw : Eio.Switch.t) ~(ip : string)
    ~(port : int) : udp =
  let domain = if String.contains ip ':' then `UdpV6 else `UdpV4 in
  let socket = Eio.Net.datagram_socket ~sw net domain in
  let dst =
    match Eio.Net.getaddrinfo_datagram net ip ~service:(string_of_int port) with
    | addr :: _ -> addr
    | [] -> failwith ("voice: could not resolve udp endpoint " ^ ip)
  in
  {
    udp_send = (fun bufs -> Eio.Net.send socket ~dst bufs);
    udp_recv = (fun buf -> Eio.Net.recv socket buf);
    udp_close = (fun () -> Eio.Net.close socket);
  }

let ip_discovery (t : t) (udp : udp) (ssrc : int) : string * int =
  let request = Cstruct.create 74 in
  Cstruct.BE.set_uint16 request 0 0x0001;
  Cstruct.BE.set_uint16 request 2 70;
  Cstruct.BE.set_uint32 request 4 (Int32.of_int ssrc);
  udp.udp_send [ request ];
  let response = Cstruct.create 74 in
  match
    Eio.Time.with_timeout t.clock 5.0 (fun () -> Ok (udp.udp_recv response))
  with
  | Ok (_, received) when received >= 74 ->
      let kind = Cstruct.BE.get_uint16 response 0 in
      if kind <> 0x0002 then failwith "voice: invalid ip discovery response";
      let address = Cstruct.to_string response ~off:8 ~len:64 in
      let address =
        match String.index_opt address '\000' with
        | Some i -> String.sub address 0 i
        | None -> address
      in
      let port = Cstruct.BE.get_uint16 response 72 in
      (address, port)
  | Ok _ -> failwith "voice: short ip discovery response"
  | Error `Timeout -> failwith "voice: ip discovery timed out"

let send_select_protocol (t : t) ~(address : string) ~(port : int)
    ~(mode : P_crypto.mode) : unit =
  let d =
    `Assoc
      [
        ("protocol", `String "udp");
        ( "data",
          `Assoc
            [
              ("address", `String address);
              ("port", `Int port);
              ("mode", `String (P_crypto.string_of_mode mode));
            ] );
      ]
  in
  send_json t (`Assoc [ ("op", `Int 1); ("d", d) ])

let send_speaking (t : t) ~(speaking : bool) : bool =
  match t.ssrc with
  | None -> false
  | Some ssrc ->
      let value = if speaking then 1 else 0 in
      let d =
        `Assoc
          [ ("speaking", `Int value); ("delay", `Int 0); ("ssrc", `Int ssrc) ]
      in
      send_json t (`Assoc [ ("op", `Int 5); ("d", d) ]);
      t.speaking <- speaking;
      true

let receive_capacity = 1024

let receive_push (t : t) (frame : Received.t) : unit =
  Eio.Mutex.use_rw ~protect:true t.receive_mutex (fun () ->
      if Queue.length t.received >= receive_capacity then
        ignore (Queue.pop t.received);
      Queue.add frame t.received;
      Eio.Condition.broadcast t.receive_cond)

let try_receive (t : t) : Received.t option =
  Eio.Mutex.use_rw ~protect:true t.receive_mutex (fun () ->
      if Queue.is_empty t.received then None else Some (Queue.pop t.received))

let receive (t : t) : Received.t =
  Eio.Mutex.use_rw ~protect:true t.receive_mutex (fun () ->
      let rec next () =
        if not (Queue.is_empty t.received) then Queue.pop t.received
        else if t.state = Closed then failwith "voice: receive stream is closed"
        else begin
          Eio.Condition.await t.receive_cond t.receive_mutex;
          next ()
        end
      in
      next ())

let ssrc_user (t : t) (ssrc : int) : string option =
  Eio.Mutex.use_ro t.maps_mutex (fun () -> Ssrc_map.user t.ssrc_users ssrc)

let user_ssrc (t : t) (user_id : string) : int option =
  Eio.Mutex.use_ro t.maps_mutex (fun () -> Ssrc_map.ssrc t.ssrc_users user_id)

let is_speaking (t : t) (ssrc : int) : bool =
  Eio.Mutex.use_ro t.maps_mutex (fun () ->
      Speaking.is_speaking t.speaking_map ssrc)

let set_receive_enabled (t : t) (enabled : bool) : unit =
  if enabled && not (P_opus.available ()) then
    failwith ("voice: " ^ P_opus.load_error ());
  t.receive_enabled <- enabled

let receive_enabled (t : t) : bool = t.receive_enabled

let handle_voice_packet (t : t) ~(decoder_for : int -> P_opus.decoder)
    ~(decryptor_for : string -> P_dave.decryptor option) (packet : string) :
    unit =
  if (not t.receive_enabled) || not (P_opus.available ()) then ()
  else
    match Rtp.parse_header packet with
    | None -> ()
    | Some header -> (
        match (t.key, t.mode) with
        | Some key, Some mode -> (
            let header_bytes = String.sub packet 0 header.Rtp.header_length in
            let decrypted =
              try P_crypto.decrypt mode ~key ~header:header_bytes packet with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | _ -> None
            in
            match decrypted with
            | None -> ()
            | Some payload -> (
                let user_id = ssrc_user t header.Rtp.ssrc in
                let opus =
                  if t.dave_version <= 0 then Some payload
                  else
                    match user_id with
                    | None -> None
                    | Some user_id -> (
                        match decryptor_for user_id with
                        | None -> None
                        | Some decryptor -> (
                            try
                              let code, frame =
                                P_dave.decryptor_decrypt decryptor payload
                              in
                              if code = 0 then Some frame else None
                            with
                            | Eio.Cancel.Cancelled _ as exn -> raise exn
                            | _ -> None))
                in
                match opus with
                | None -> ()
                | Some opus -> (
                    try
                      let decoder = decoder_for header.Rtp.ssrc in
                      let pcm = P_opus.decode decoder opus in
                      receive_push t
                        {
                          Received.user_id;
                          ssrc = header.Rtp.ssrc;
                          sequence = header.Rtp.sequence;
                          timestamp = header.Rtp.timestamp;
                          pcm;
                        }
                    with
                    | Eio.Cancel.Cancelled _ as exn -> raise exn
                    | _ -> ())))
        | _ -> ())

let receive_loop (t : t) (udp : udp) : unit =
  let buffer = Cstruct.create 4096 in
  let decoders : (int, P_opus.decoder) Hashtbl.t = Hashtbl.create 0 in
  let decryptors : (string, P_dave.decryptor) Hashtbl.t = Hashtbl.create 0 in
  let generation = ref (Atomic.get t.dave_generation) in
  let reset_keys () =
    Hashtbl.iter (fun _ decoder -> P_opus.decoder_destroy decoder) decoders;
    Hashtbl.clear decoders;
    Hashtbl.iter
      (fun _ decryptor -> P_dave.decryptor_destroy decryptor)
      decryptors;
    Hashtbl.clear decryptors
  in
  let decoder_for ssrc =
    match Hashtbl.find_opt decoders ssrc with
    | Some decoder -> decoder
    | None ->
        let decoder = P_opus.decoder_create () in
        Hashtbl.replace decoders ssrc decoder;
        decoder
  in
  let decryptor_for user_id =
    match Hashtbl.find_opt decryptors user_id with
    | Some decryptor -> Some decryptor
    | None -> (
        try
          match t.dave with
          | None -> None
          | Some session ->
              let ratchet = P_dave.session_get_key_ratchet session user_id in
              let decryptor = P_dave.decryptor_create () in
              if ratchet = 0n then
                P_dave.decryptor_transition_to_passthrough decryptor true
              else begin
                P_dave.decryptor_transition_to_key_ratchet decryptor ratchet;
                P_dave.key_ratchet_destroy ratchet
              end;
              Hashtbl.replace decryptors user_id decryptor;
              Some decryptor
        with _ -> None)
  in
  let process packet =
    let current_generation = Atomic.get t.dave_generation in
    if current_generation <> !generation then begin
      generation := current_generation;
      reset_keys ()
    end;
    handle_voice_packet t ~decoder_for ~decryptor_for packet
  in
  Fun.protect ~finally:reset_keys (fun () ->
      let rec loop () =
        let _, length = udp.udp_recv buffer in
        if length > 0 then process (Cstruct.to_string buffer ~off:0 ~len:length);
        loop ()
      in
      try loop () with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn ->
          if not t.stopping then
            prerr_endline
              ("discordml: voice: receive stopped: " ^ Printexc.to_string exn))

let start_receive_loop (t : t) (sw : Eio.Switch.t) (udp : udp) : unit =
  if not t.udp_loop_started then begin
    t.udp_loop_started <- true;
    Eio.Fiber.fork_daemon ~sw (fun () ->
        receive_loop t udp;
        `Stop_daemon)
  end

let invalidate_receive_keys (t : t) : unit =
  ignore (Atomic.fetch_and_add t.dave_generation 1)

let dave_destroy (t : t) : unit =
  invalidate_receive_keys t;
  (match t.encryptor with
  | Some encryptor -> P_dave.encryptor_destroy encryptor
  | None -> ());
  t.encryptor <- None;
  (match t.dave with
  | Some session -> P_dave.session_destroy session
  | None -> ());
  t.dave <- None;
  t.dave_initialized <- None;
  t.dave_ready <- false;
  t.dave_version <- 0;
  Hashtbl.clear t.pending_transitions

let send_key_package (t : t) : unit =
  match t.dave with
  | None -> ()
  | Some session ->
      let package = P_dave.session_get_key_package session in
      if String.length package > 0 then
        send_binary t (String.make 1 (Char.chr 26) ^ package)

let dave_set_external_sender (t : t) (data : string) : unit =
  t.dave_external_sender <- Some data;
  match t.dave with
  | None -> ()
  | Some session -> P_dave.session_set_external_sender session data

let dave_init (t : t) (version : int) : unit =
  t.dave_version <- version;
  if version <= 0 then begin
    dave_destroy t
  end
  else if t.dave_initialized = Some version then ()
  else begin
    invalidate_receive_keys t;
    (match t.dave with
    | Some session -> P_dave.session_destroy session
    | None -> ());
    let session = P_dave.session_create "" in
    t.dave <- Some session;
    (match t.dave_external_sender with
    | Some data -> P_dave.session_set_external_sender session data
    | None -> ());
    P_dave.session_init session ~version ~group_id:t.guild_id ~user_id:t.user_id;
    Hashtbl.iter
      (fun user_id () -> P_dave.session_add_recognized_user session user_id)
      t.recognized_users;
    t.dave_initialized <- Some version;
    send_key_package t
  end

let dave_reinit (t : t) : unit =
  t.dave_initialized <- None;
  dave_init t t.dave_version

let dave_reinit_version (t : t) (version : int) : unit =
  t.dave_initialized <- None;
  dave_init t version

let dave_apply_transition (t : t) (version : int) : unit =
  t.dave_version <- version;
  invalidate_receive_keys t;
  if version <= 0 then begin
    (match t.encryptor with
    | Some encryptor -> P_dave.encryptor_destroy encryptor
    | None -> ());
    t.encryptor <- None;
    t.dave_ready <- false;
    match t.dave with
    | Some session -> P_dave.session_reset session
    | None -> ()
  end
  else
    match (t.dave, t.ssrc) with
    | Some session, Some ssrc ->
        P_dave.session_set_protocol_version session version;
        let ratchet = P_dave.session_get_key_ratchet session t.user_id in
        if ratchet = 0n then failwith "voice: no DAVE key ratchet for self";
        let encryptor =
          match t.encryptor with
          | Some encryptor -> encryptor
          | None -> P_dave.encryptor_create ()
        in
        P_dave.encryptor_assign_ssrc encryptor ~ssrc ~codec:1;
        P_dave.encryptor_set_key_ratchet encryptor ratchet;
        P_dave.encryptor_set_passthrough encryptor false;
        P_dave.key_ratchet_destroy ratchet;
        t.encryptor <- Some encryptor;
        t.dave_ready <- true
    | _ -> failwith "voice: DAVE session is not initialized"

let dave_prepare_transition (t : t) ~(transition_id : int) ~(version : int) :
    unit =
  if transition_id = 0 then dave_apply_transition t version
  else Hashtbl.replace t.pending_transitions transition_id version

let send_transition_ready (t : t) (transition_id : int) : unit =
  send_json t
    (`Assoc
       [
         ("op", `Int 23); ("d", `Assoc [ ("transition_id", `Int transition_id) ]);
       ])

let send_invalid_commit (t : t) (transition_id : int) : unit =
  let b = Bytes.create 3 in
  Bytes.set b 0 (Char.chr 31);
  Bytes.set b 1 (Char.chr ((transition_id lsr 8) land 0xff));
  Bytes.set b 2 (Char.chr (transition_id land 0xff));
  send_binary t (Bytes.unsafe_to_string b)

let dave_process_commit (t : t) ~(transition_id : int) (commit : string) : unit
    =
  match t.dave with
  | None ->
      send_invalid_commit t transition_id;
      send_key_package t
  | Some session ->
      let result = P_dave.session_process_commit session commit in
      if result = 0n then begin
        send_invalid_commit t transition_id;
        dave_reinit t
      end
      else begin
        let ignored = P_dave.commit_result_is_ignored result in
        let failed = P_dave.commit_result_is_failed result in
        let joined = P_dave.commit_result_has_roster result in
        P_dave.commit_result_destroy result;
        if ignored then ()
        else if failed || not joined then begin
          send_invalid_commit t transition_id;
          dave_reinit t
        end
        else begin
          let version = P_dave.session_get_protocol_version session in
          dave_prepare_transition t ~transition_id ~version;
          if transition_id <> 0 then send_transition_ready t transition_id
        end
      end

let dave_process_welcome (t : t) ~(transition_id : int) (welcome : string) :
    unit =
  match t.dave with
  | None ->
      send_invalid_commit t transition_id;
      send_key_package t
  | Some session ->
      let result = P_dave.session_process_welcome session welcome in
      let joined = result <> 0n && P_dave.welcome_result_has_roster result in
      if result <> 0n then P_dave.welcome_result_destroy result;
      if joined then begin
        let version = P_dave.session_get_protocol_version session in
        dave_prepare_transition t ~transition_id ~version;
        if transition_id <> 0 then send_transition_ready t transition_id
      end
      else begin
        send_invalid_commit t transition_id;
        send_key_package t
      end

let dave_execute_transition (t : t) (transition_id : int) : unit =
  match Hashtbl.find_opt t.pending_transitions transition_id with
  | None -> ()
  | Some version ->
      Hashtbl.remove t.pending_transitions transition_id;
      dave_apply_transition t version

let int_option (json : Yojson.Safe.t) (name : string) : int option =
  let open Yojson.Safe.Util in
  match json |> member name with
  | `Int value -> Some value
  | `String value -> int_of_string_opt value
  | `Float value -> Some (int_of_float value)
  | _ -> None

let handle_dave_json (t : t) (op : int) (json : Yojson.Safe.t) : unit =
  match op with
  | 21 -> (
      match
        (int_option json "transition_id", int_option json "protocol_version")
      with
      | Some transition_id, Some version ->
          dave_prepare_transition t ~transition_id ~version;
          if transition_id <> 0 then send_transition_ready t transition_id
      | _ -> ())
  | 22 -> (
      match int_option json "transition_id" with
      | Some transition_id -> dave_execute_transition t transition_id
      | None -> ())
  | 24 -> (
      match (int_option json "epoch", int_option json "protocol_version") with
      | Some 1, Some version -> dave_reinit_version t version
      | Some _, Some version -> (
          match t.dave with
          | Some session -> P_dave.session_set_protocol_version session version
          | None -> dave_init t version)
      | _ -> ())
  | _ -> ()

let handle_dave_binary (t : t) (op : int) (payload : string) : unit =
  match op with
  | 25 -> dave_set_external_sender t payload
  | 27 -> (
      match t.dave with
      | Some session when String.length payload >= 1 ->
          let commit = P_dave.session_process_proposals session payload in
          if String.length commit > 0 then
            send_binary t (String.make 1 (Char.chr 28) ^ commit)
      | _ -> ())
  | 29 ->
      if String.length payload >= 2 then begin
        let transition_id =
          (Char.code payload.[0] lsl 8) lor Char.code payload.[1]
        in
        let commit = String.sub payload 2 (String.length payload - 2) in
        dave_process_commit t ~transition_id commit
      end
  | 30 ->
      if String.length payload >= 2 then begin
        let transition_id =
          (Char.code payload.[0] lsl 8) lor Char.code payload.[1]
        in
        let welcome = String.sub payload 2 (String.length payload - 2) in
        dave_process_welcome t ~transition_id welcome
      end
  | _ -> ()

let handle_session_description (t : t) (json : Yojson.Safe.t) : unit =
  let open Yojson.Safe.Util in
  (match json |> member "mode" |> to_string_option with
  | Some mode_text -> (
      match P_crypto.mode_of_string mode_text with
      | Some mode -> set_mode t mode
      | None -> failwith ("voice: unsupported session mode " ^ mode_text))
  | None -> ());
  (match json |> member "secret_key" with
  | `Null -> ()
  | key -> t.key <- Some (int_of_bytes key));
  let dave_version =
    int_option json "dave_protocol_version" |> Option.value ~default:0
  in
  if dave_version > 0 then dave_init t dave_version;
  set_state t Connected

let handle_ready (t : t) (sw : Eio.Switch.t) (json : Yojson.Safe.t) : unit =
  let open Yojson.Safe.Util in
  let ssrc = json |> member "ssrc" |> to_int in
  let ip = json |> member "ip" |> to_string in
  let port = json |> member "port" |> to_int in
  let modes =
    match json |> member "modes" with
    | `List modes ->
        List.filter_map (function `String mode -> Some mode | _ -> None) modes
    | _ -> []
  in
  let mode = choose_mode t modes in
  set_mode t mode;
  t.ssrc <- Some ssrc;
  (match t.udp with Some udp -> udp.udp_close () | None -> ());
  t.udp_loop_started <- false;
  clear_receive_maps t;
  let udp = t.make_udp ~sw ~ip ~port in
  t.udp <- Some udp;
  let address, port = ip_discovery t udp ssrc in
  send_select_protocol t ~address ~port ~mode;
  start_receive_loop t sw udp

let handle_json (t : t) (sw : Eio.Switch.t) (json : Yojson.Safe.t) : unit =
  let open Yojson.Safe.Util in
  (match json |> member "seq" |> to_int_option with
  | Some seq -> t.last_seq <- seq
  | None -> ());
  match json |> member "op" |> to_int_option with
  | Some 2 -> handle_ready t sw (json |> member "d")
  | Some 4 -> handle_session_description t (json |> member "d")
  | Some 5 -> (
      let d = json |> member "d" in
      match int_option d "ssrc" with
      | Some ssrc ->
          (match d |> member "user_id" |> to_string_option with
          | Some user_id -> register_ssrc t ~ssrc ~user_id
          | None -> ());
          let speaking =
            match int_option d "speaking" with
            | Some value -> value <> 0
            | None -> false
          in
          set_speaking t ~ssrc ~speaking
      | None -> ())
  | Some 6 -> t.acked <- true
  | Some 8 -> (
      match
        json |> member "d" |> member "heartbeat_interval" |> to_int_option
      with
      | Some interval ->
          t.heartbeat_interval <- Some (float_of_int interval /. 1000.)
      | None -> ())
  | Some 9 ->
      if t.speaking then ignore (send_speaking t ~speaking:true);
      set_state t Connected
  | Some 13 -> (
      match json |> member "d" |> member "user_id" |> to_string_option with
      | Some user_id when user_id = t.user_id ->
          failwith "voice: disconnected by the voice server"
      | _ -> ())
  | Some (21 | 22 | 24) ->
      handle_dave_json t (json |> member "op" |> to_int) (json |> member "d")
  | _ -> ()

let handle_binary (t : t) (data : string) : unit =
  if String.length data >= 3 then begin
    let seq = (Char.code data.[0] lsl 8) lor Char.code data.[1] in
    t.last_seq <- seq;
    let op = Char.code data.[2] in
    let payload = String.sub data 3 (String.length data - 3) in
    handle_dave_binary t op payload
  end

let read_hello (t : t) (conn : Discord_private.P_ws.t) : unit =
  match Discord_private.P_ws.recv conn with
  | Discord_private.P_ws.Closed _ ->
      failwith "voice: socket closed before hello"
  | Discord_private.P_ws.Data data -> (
      let json = Yojson.Safe.from_string data in
      let open Yojson.Safe.Util in
      match json |> member "op" |> to_int_option with
      | Some 8 -> (
          match
            json |> member "d" |> member "heartbeat_interval" |> to_int_option
          with
          | Some interval ->
              t.heartbeat_interval <- Some (float_of_int interval /. 1000.)
          | None -> ())
      | _ -> failwith "voice: expected hello")

let send_identify (t : t) ~(session_id : string) ~(token : string) : unit =
  let max_dave =
    if P_dave.available () then P_dave.max_protocol_version () else 0
  in
  let d =
    `Assoc
      [
        ("server_id", `String t.guild_id);
        ("user_id", `String t.user_id);
        ("session_id", `String session_id);
        ("token", `String token);
        ("max_dave_protocol_version", `Int max_dave);
      ]
  in
  send_json t (`Assoc [ ("op", `Int 0); ("d", d) ])

let connection_url (endpoint : string) : string =
  let scheme, host =
    if String.length endpoint >= 6 && String.sub endpoint 0 6 = "wss://" then
      ("wss://", String.sub endpoint 6 (String.length endpoint - 6))
    else if String.length endpoint >= 5 && String.sub endpoint 0 5 = "ws://"
    then ("ws://", String.sub endpoint 5 (String.length endpoint - 5))
    else ("wss://", endpoint)
  in
  let host =
    match String.index_opt host '/' with
    | Some i -> String.sub host 0 i
    | None -> (
        match String.index_opt host '?' with
        | Some i -> String.sub host 0 i
        | None -> host)
  in
  scheme ^ host ^ "/?v=8"

let rec listen (t : t) (sw : Eio.Switch.t) (conn : Discord_private.P_ws.t) :
    unit =
  match Discord_private.P_ws.recv conn with
  | Discord_private.P_ws.Closed (code, reason) ->
      if code = Discord_private.P_ws.Authentication_failed then
        failwith "voice: authentication failed"
      else if code = Discord_private.P_ws.Invalid_shard then
        failwith "voice: invalid shard"
      else if code = Discord_private.P_ws.Disallowed_intents then
        failwith "voice: voice connection rejected"
      else if code = Discord_private.P_ws.Unknown_code 4017 then
        failwith
          "voice: E2EE/DAVE protocol required (install libdave and set \
           DISCORDML_LIBDAVE)"
      else if code = Discord_private.P_ws.Unknown_code 4011 then
        failwith "voice: server not found"
      else if code = Discord_private.P_ws.Unknown_code 4012 then
        failwith "voice: unknown protocol"
      else if code = Discord_private.P_ws.Unknown_code 4014 then
        failwith "voice: disconnected"
      else if code = Discord_private.P_ws.Unknown_code 4016 then
        failwith "voice: unknown encryption mode"
      else if code = Discord_private.P_ws.Unknown_code 4020 then
        failwith "voice: bad request"
      else if code = Discord_private.P_ws.Unknown_code 4021 then
        failwith "voice: rate limited"
      else if code = Discord_private.P_ws.Unknown_code 4022 then
        failwith "voice: call terminated"
      else
        failwith
          (Printf.sprintf "voice: connection closed (%s%s)"
             (Discord_private.P_ws.show_close_code code)
             (if reason = "" then "" else ": " ^ reason))
  | Discord_private.P_ws.Data data -> (
      match
        if String.length data > 0 && data.[0] = '{' then
          handle_json t sw (Yojson.Safe.from_string data)
        else handle_binary t data
      with
      | () -> listen t sw conn
      | exception exn -> raise exn)

and connect_once (t : t) (sw : Eio.Switch.t) : unit =
  match (t.session_id, t.server) with
  | Some session_id, Some (token, endpoint) ->
      let url = connection_url endpoint in
      let conn = t.connect_ws ~sw url in
      t.conn <- Some conn;
      t.acked <- true;
      t.last_seq <- -1;
      read_hello t conn;
      Eio.Fiber.fork ~sw (fun () -> heartbeat_loop t sw);
      send_identify t ~session_id ~token;
      listen t sw conn
  | _ -> failwith "voice: missing session or server information"

let is_fatal_message (message : string) : bool =
  let prefixes =
    [
      "voice: authentication failed";
      "voice: invalid shard";
      "voice: voice connection rejected";
      "voice: server not found";
      "voice: unknown protocol";
      "voice: disconnected";
      "voice: disconnected by the voice server";
      "voice: unknown encryption mode";
      "voice: bad request";
      "voice: rate limited";
      "voice: call terminated";
      "voice: E2EE/DAVE protocol required";
    ]
  in
  List.exists
    (fun prefix ->
      String.length message >= String.length prefix
      && String.sub message 0 (String.length prefix) = prefix)
    prefixes

let rec manager (t : t) (first : bool) : unit =
  if t.stopping then set_state t Closed
  else begin
    wait_ready t;
    if t.stopping then set_state t Closed
    else begin
      if first && t.state = Disconnected then set_state t Connecting
      else if t.state <> Connecting then set_state t Reconnecting;
      let outcome =
        try
          Eio.Switch.run @@ fun sw ->
          t.voice_sw <- Some sw;
          Fun.protect
            ~finally:(fun () ->
              t.conn <- None;
              match t.udp with
              | Some udp ->
                  udp.udp_close ();
                  t.udp <- None
              | None -> ())
            (fun () -> connect_once t sw);
          `Retry
        with
        | Eio.Cancel.Cancelled _ when t.stopping -> `Stopped
        | Failure message when is_fatal_message message ->
            prerr_endline message;
            `Fatal
        | exn ->
            if not t.stopping then
              prerr_endline ("voice: " ^ Printexc.to_string exn);
            `Retry
      in
      t.voice_sw <- None;
      t.conn <- None;
      (match t.udp with
      | Some udp ->
          udp.udp_close ();
          t.udp <- None
      | None -> ());
      t.udp_loop_started <- false;
      Player.stop t.player;
      match outcome with
      | `Stopped -> set_state t Closed
      | `Fatal -> set_state t Closed
      | `Retry ->
          if t.stopping then set_state t Closed
          else begin
            set_state t Reconnecting;
            Eio.Time.sleep t.clock 1.0;
            if t.stopping then set_state t Closed
            else begin
              (* Force a fresh voice session; the gateway will send a new
                 VOICE_STATE_UPDATE and VOICE_SERVER_UPDATE. *)
              Eio.Mutex.use_rw ~protect:false t.cond_mutex (fun () ->
                  t.session_id <- None;
                  t.server <- None);
              t.key <- None;
              t.mode <- None;
              t.ssrc <- None;
              t.speaking <- false;
              dave_destroy t;
              send_voice_state t (Some t.channel_id);
              manager t false
            end
          end
    end
  end

let send_audio (t : t) (opus : string) : bool =
  match (t.conn, t.udp, t.key, t.mode, t.ssrc) with
  | Some _, Some udp, Some key, Some mode, Some ssrc ->
      let payload =
        if t.dave_version > 0 then
          match t.encryptor with
          | Some encryptor when t.dave_ready ->
              let code, frame = P_dave.encryptor_encrypt encryptor ~ssrc opus in
              if code <> 0 then "" else frame
          | _ -> ""
        else opus
      in
      if payload = "" then false
      else begin
        let header = Bytes.create 12 in
        Bytes.set header 0 (Char.chr 0x80);
        Bytes.set header 1 (Char.chr 0x78);
        Bytes.set header 2 (Char.chr ((t.sequence lsr 8) land 0xff));
        Bytes.set header 3 (Char.chr (t.sequence land 0xff));
        Bytes.set header 4 (Char.chr ((t.timestamp lsr 24) land 0xff));
        Bytes.set header 5 (Char.chr ((t.timestamp lsr 16) land 0xff));
        Bytes.set header 6 (Char.chr ((t.timestamp lsr 8) land 0xff));
        Bytes.set header 7 (Char.chr (t.timestamp land 0xff));
        Bytes.set header 8 (Char.chr ((ssrc lsr 24) land 0xff));
        Bytes.set header 9 (Char.chr ((ssrc lsr 16) land 0xff));
        Bytes.set header 10 (Char.chr ((ssrc lsr 8) land 0xff));
        Bytes.set header 11 (Char.chr (ssrc land 0xff));
        let header = Bytes.unsafe_to_string header in
        let packet =
          P_crypto.encrypt mode ~key ~counter:t.nonce ~header payload
        in
        udp.udp_send [ Cstruct.of_string packet ];
        t.sequence <- (t.sequence + 1) land 0xffff;
        t.timestamp <- (t.timestamp + 960) land 0xffffffff;
        t.nonce <- (t.nonce + 1) land 0xffffffff;
        true
      end
  | _ -> false

let playback_frame_seconds = 0.02
let playback_frame_length = 960 * 2

let next_deadline (t : t) (deadline : float) : float =
  let now = Eio.Time.now t.clock in
  let deadline = if deadline < now then now else deadline in
  let next = deadline +. playback_frame_seconds in
  if next > now then Eio.Time.sleep t.clock (next -. now);
  next

type playback = {
  encoder : P_opus.encoder option ref;
  decoder : P_opus.decoder option ref;
  speaking : bool ref;
  warned : bool ref;
}

let apply_volume (volume : float) (pcm : int array) : int array =
  if volume = 1. then pcm
  else
    Array.map
      (fun sample ->
        let value = int_of_float (float_of_int sample *. volume) in
        if value < -32768 then -32768
        else if value > 32767 then 32767
        else value)
      pcm

let playback_warn (ctx : playback) (message : string) : unit =
  if not !(ctx.warned) then begin
    ctx.warned := true;
    prerr_endline ("discordml: voice: " ^ message)
  end

let playback_encoder (ctx : playback) : P_opus.encoder =
  match !(ctx.encoder) with
  | Some encoder -> encoder
  | None ->
      let encoder = P_opus.encoder_create () in
      ctx.encoder := Some encoder;
      encoder

let playback_decoder (ctx : playback) : P_opus.decoder =
  match !(ctx.decoder) with
  | Some decoder -> decoder
  | None ->
      let decoder = P_opus.decoder_create () in
      ctx.decoder := Some decoder;
      decoder

let playback_start_speaking (t : t) (ctx : playback) : unit =
  if not !(ctx.speaking) then ctx.speaking := send_speaking t ~speaking:true

let playback_stop_speaking (t : t) (ctx : playback) : unit =
  if !(ctx.speaking) then begin
    ctx.speaking := false;
    (try ignore (send_speaking t ~speaking:false) with _ -> ());
    t.speaking <- false
  end

let playback_silence (t : t) (ctx : playback) (deadline : float) : unit =
  if !(ctx.speaking) then begin
    let deadline = ref deadline in
    for _ = 1 to 5 do
      if not (send_audio t "\xF8\xFF\xFE") then
        playback_warn ctx "could not send end-of-stream silence";
      deadline := next_deadline t !deadline
    done;
    playback_stop_speaking t ctx
  end

let send_playback_frame (t : t) (ctx : playback) (frame : Player.frame) : unit =
  let volume = Player.volume t.player in
  match frame with
  | Player.Pcm_frame pcm ->
      if Array.length pcm <> playback_frame_length then
        playback_warn ctx
          ("skipping PCM frame with "
          ^ string_of_int (Array.length pcm)
          ^ " samples; expected "
          ^ string_of_int playback_frame_length)
      else begin
        playback_start_speaking t ctx;
        let payload =
          P_opus.encode (playback_encoder ctx) (apply_volume volume pcm)
        in
        if not (send_audio t payload) then
          playback_warn ctx "skipping frame that could not be sent"
      end
  | Player.Opus_frame opus ->
      playback_start_speaking t ctx;
      let payload =
        if volume = 1. then opus
        else begin
          let pcm = P_opus.decode (playback_decoder ctx) opus in
          P_opus.encode (playback_encoder ctx) (apply_volume volume pcm)
        end
      in
      if not (send_audio t payload) then
        playback_warn ctx "skipping frame that could not be sent"

let play_resource (t : t) (resource : Player.resource) : unit =
  let ctx =
    {
      encoder = ref None;
      decoder = ref None;
      speaking = ref false;
      warned = ref false;
    }
  in
  let requires_opus =
    match resource.Player.source with
    | Player.Pcm _ | Player.Pcm_frames _ -> true
    | Player.Opus _ | Player.Opus_frames _ -> false
  in
  if requires_opus && not (P_opus.available ()) then
    playback_warn ctx ("playback unavailable: " ^ P_opus.load_error ())
  else
    Fun.protect
      ~finally:(fun () ->
        (try playback_stop_speaking t ctx with _ -> ());
        (match !(ctx.encoder) with
        | Some encoder -> P_opus.encoder_destroy encoder
        | None -> ());
        match !(ctx.decoder) with
        | Some decoder -> P_opus.decoder_destroy decoder
        | None -> ())
      (fun () ->
        let rec loop deadline =
          if not (Player.continue t.player resource) then ()
          else begin
            Player.wait_unpaused t.player;
            if not (Player.continue t.player resource) then ()
            else
              match
                try Ok (Player.next_frame t.player resource) with
                | Eio.Cancel.Cancelled _ as exn -> raise exn
                | exn -> Error exn
              with
              | Error exn ->
                  playback_warn ctx
                    ("audio source stopped: " ^ Printexc.to_string exn)
              | Ok None -> playback_silence t ctx deadline
              | Ok (Some frame) ->
                  (try send_playback_frame t ctx frame with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | exn ->
                      playback_warn ctx
                        ("skipping frame that could not be played: "
                       ^ Printexc.to_string exn));
                  loop (next_deadline t deadline)
          end
        in
        try loop (Eio.Time.now t.clock) with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn ->
            prerr_endline
              ("discordml: voice: playback stopped: " ^ Printexc.to_string exn))

let playback_loop (t : t) : unit =
  Fun.protect
    ~finally:(fun () -> Player.release t.player)
    (fun () ->
      let rec loop () =
        match Player.take_current t.player with
        | None -> ()
        | Some resource ->
            play_resource t resource;
            Player.finish t.player resource;
            loop ()
      in
      loop ())

let start_player (t : t) : unit =
  if Player.claim t.player then
    match t.voice_sw with
    | Some sw when t.state = Connected && not t.stopping -> (
        try
          Eio.Fiber.fork_daemon ~sw (fun () ->
              playback_loop t;
              `Stop_daemon)
        with exn ->
          Player.release t.player;
          prerr_endline
            ("discordml: voice: playback stopped: " ^ Printexc.to_string exn))
    | _ -> Player.release t.player

let create ~(sw : Eio.Switch.t) ~(net : 'a Eio.Net.t)
    ~(clock : [ `Clock of float ] Eio.Time.clock) ~(user_id : string)
    ~(session_id : string option) ~(guild_id : string) ~(channel_id : string)
    ?(self_mute = false) ?(self_deaf = false)
    ~(send_gateway : Yojson.Safe.t -> unit) () : t =
  let connect_ws ~sw url = Discord_private.P_ws.connect ~sw ~net ~url in
  let make_udp ~sw ~ip ~port = setup_udp ~net ~sw ~ip ~port in
  let t =
    {
      sw;
      connect_ws;
      make_udp;
      clock;
      user_id;
      guild_id;
      channel_id;
      self_mute;
      self_deaf;
      send_gateway;
      state = Disconnected;
      session_id;
      server = None;
      ssrc = None;
      stopping = false;
      voice_sw = None;
      conn = None;
      udp = None;
      key = None;
      mode = None;
      dave = None;
      dave_version = 0;
      dave_initialized = None;
      dave_external_sender = None;
      dave_ready = false;
      encryptor = None;
      sequence = 0;
      timestamp = 0;
      nonce = 0;
      last_seq = -1;
      acked = true;
      heartbeat_interval = None;
      speaking = false;
      recognized_users = Hashtbl.create 0;
      pending_transitions = Hashtbl.create 0;
      cond = Eio.Condition.create ();
      cond_mutex = Eio.Mutex.create ();
      ws_send_mutex = Eio.Mutex.create ();
      state_handlers = Atomic.make [];
      state_mutex = Eio.Mutex.create ();
      state_cond = Eio.Condition.create ();
      player = Player.create ();
      maps_mutex = Eio.Mutex.create ();
      ssrc_users = Ssrc_map.create ();
      speaking_map = Speaking.create ();
      dave_generation = Atomic.make 0;
      receive_mutex = Eio.Mutex.create ();
      receive_cond = Eio.Condition.create ();
      received = Queue.create ();
      receive_enabled = true;
      udp_loop_started = false;
    }
  in
  Player.attach t.player (fun () -> start_player t);
  set_state t Connecting;
  Eio.Fiber.fork ~sw (fun () -> manager t false);
  t

let play (t : t) ~(source : unit -> int array option) : unit =
  let _sw =
    match t.voice_sw with
    | Some sw when t.state = Connected && not t.stopping -> sw
    | _ ->
        failwith
          "voice: not connected; wait for the Connected state before calling \
           play"
  in
  if not (P_opus.available ()) then failwith ("voice: " ^ P_opus.load_error ());
  ignore (Player.enqueue t.player (Player.Pcm source))

let set_self_mute (t : t) (mute : bool) : unit =
  t.self_mute <- mute;
  if not t.stopping then send_voice_state t (Some t.channel_id)

let set_self_deaf (t : t) (deaf : bool) : unit =
  t.self_deaf <- deaf;
  if not t.stopping then send_voice_state t (Some t.channel_id)

let leave (t : t) : unit =
  if not t.stopping then begin
    t.stopping <- true;
    Eio.Condition.broadcast t.cond;
    send_voice_state t None;
    if t.speaking then ignore (send_speaking t ~speaking:false);
    close_conn t;
    (match t.voice_sw with
    | Some sw -> Eio.Switch.fail sw (Failure "voice: left")
    | None -> ());
    dave_destroy t;
    set_state t Closed
  end
