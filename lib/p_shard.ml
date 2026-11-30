module type Shard = sig
  type t

  type status =
    | Disconnected
    | Connecting
    | Identifying
    | Resuming
    | Ready
    | Reconnecting

  type event =
    | Shard_ready
    | Shard_resumed of int option
    | Shard_disconnected of { code : int; reason : string }
    | Shard_error of { message : string }
    | Shard_reconnecting of { delay : float }
    | Shard_invalidated of string
    | Shard_debug of string
    | Shard_warn of string

  val connect :
    url:string -> id:int -> num_shards:int -> token:string -> intents:int -> t

  val run :
    ?on_event:(t -> event -> unit) ->
    dispatch:(string -> Yojson.Safe.t -> unit) ->
    net:'a Eio.Net.t ->
    'b Eio.Time.clock ->
    t ->
    unit

  val send : t -> Yojson.Safe.t -> unit

  val presence_payload :
    status:string ->
    activities:Yojson.Safe.t list ->
    afk:bool ->
    since:int option ->
    Yojson.Safe.t

  val presence_update :
    t ->
    status:string ->
    activities:Yojson.Safe.t list ->
    afk:bool ->
    since:int option ->
    unit

  val voice_state_update :
    t ->
    guild_id:string ->
    channel_id:string option ->
    self_mute:bool ->
    self_deaf:bool ->
    unit

  val session_id : t -> string option
  val status : t -> status
  val ping : t -> float option
  val id : t -> int
  val num_shards : t -> int
  val shard_id : guild_id:string -> num_shards:int -> int
  val show : t -> string
end

include (
  struct
    type op =
      | Dispatch
      | Heartbeat
      | Identify
      | Presence_update
      | Voice_state_update
      | Resume
      | Reconnect
      | Request_guild_members
      | Invalid_session
      | Hello
      | Heartbeat_ack
      | Unknown of int

    let op_of_int = function
      | 0 -> Dispatch
      | 1 -> Heartbeat
      | 2 -> Identify
      | 3 -> Presence_update
      | 4 -> Voice_state_update
      | 6 -> Resume
      | 7 -> Reconnect
      | 8 -> Request_guild_members
      | 9 -> Invalid_session
      | 10 -> Hello
      | 11 -> Heartbeat_ack
      | n -> Unknown n

    let int_of_op = function
      | Dispatch -> 0
      | Heartbeat -> 1
      | Identify -> 2
      | Presence_update -> 3
      | Voice_state_update -> 4
      | Resume -> 6
      | Reconnect -> 7
      | Request_guild_members -> 8
      | Invalid_session -> 9
      | Hello -> 10
      | Heartbeat_ack -> 11
      | Unknown n -> n

    type status =
      | Disconnected
      | Connecting
      | Identifying
      | Resuming
      | Ready
      | Reconnecting
    [@@deriving show]

    type event =
      | Shard_ready
      | Shard_resumed of int option
      | Shard_disconnected of { code : int; reason : string }
      | Shard_error of { message : string }
      | Shard_reconnecting of { delay : float }
      | Shard_invalidated of string
      | Shard_debug of string
      | Shard_warn of string

    type t = {
      id : int;
      num_shards : int;
      token : string; [@opaque]
      intents : int;
      url : string;
      mutable seq : int option;
      mutable heartbeat_interval : float option;
      mutable acked : bool;
      mutable session_id : string option;
      mutable resume_gateway_url : string option;
      mutable established : bool;
      mutable conn : P_ws.t option; [@opaque]
      mutable status : status;
      mutable ping : float option;
      mutable heartbeat_sent_at : float option;
      mutable now : (unit -> float) option; [@opaque]
      mutable replaying : bool;
      mutable replayed_events : int;
    }
    [@@deriving show]

    let random_state =
      lazy
        (Mirage_crypto_rng_unix.use_default ();
         let seed = Mirage_crypto_rng.generate 16 in
         Random.State.make (Array.init 16 (fun i -> Char.code seed.[i])))

    let random_float (bound : float) : float =
      Random.State.float (Lazy.force random_state) bound

    let connect ~(url : string) ~(id : int) ~(num_shards : int)
        ~(token : string) ~(intents : int) : t =
      {
        id;
        num_shards;
        token;
        intents;
        url;
        seq = None;
        heartbeat_interval = None;
        acked = true;
        session_id = None;
        resume_gateway_url = None;
        established = false;
        conn = None;
        status = Disconnected;
        ping = None;
        heartbeat_sent_at = None;
        now = None;
        replaying = false;
        replayed_events = 0;
      }

    let session_id (t : t) : string option = t.session_id
    let status (t : t) : status = t.status
    let ping (t : t) : float option = t.ping
    let id (t : t) : int = t.id
    let num_shards (t : t) : int = t.num_shards

    let shard_id ~(guild_id : string) ~(num_shards : int) : int =
      if num_shards <= 0 then 0
      else
        let guild_id = try Int64.of_string guild_id with Failure _ -> 0L in
        Int64.to_int
          (Int64.rem
             (Int64.shift_right_logical guild_id 22)
             (Int64.of_int num_shards))

    let send (t : t) (payload : Yojson.Safe.t) : unit =
      match t.conn with
      | Some conn when not (P_ws.is_closed conn) ->
          P_ws.send_text conn (Yojson.Safe.to_string payload)
      | _ -> ()

    let emit on_event (t : t) (event : event) : unit =
      match on_event with Some f -> f t event | None -> ()

    let presence_payload ~(status : string) ~(activities : Yojson.Safe.t list)
        ~(afk : bool) ~(since : int option) : Yojson.Safe.t =
      let d =
        `Assoc
          [
            ( "since",
              match since with Some since -> `Int since | None -> `Null );
            ("activities", `List activities);
            ("status", `String status);
            ("afk", `Bool afk);
          ]
      in
      `Assoc [ ("op", `Int (int_of_op Presence_update)); ("d", d) ]

    let presence_update (t : t) ~(status : string)
        ~(activities : Yojson.Safe.t list) ~(afk : bool) ~(since : int option) :
        unit =
      send t (presence_payload ~status ~activities ~afk ~since)

    let voice_state_update (t : t) ~(guild_id : string)
        ~(channel_id : string option) ~(self_mute : bool) ~(self_deaf : bool) :
        unit =
      let d =
        `Assoc
          [
            ("guild_id", `String guild_id);
            ( "channel_id",
              match channel_id with Some id -> `String id | None -> `Null );
            ("self_mute", `Bool self_mute);
            ("self_deaf", `Bool self_deaf);
          ]
      in
      send t (`Assoc [ ("op", `Int (int_of_op Voice_state_update)); ("d", d) ])

    let read_hello (conn : P_ws.t) (t : t) : unit =
      match P_ws.recv conn with
      | P_ws.Closed _ ->
          failwith (Printf.sprintf "shard %d: gateway closed before hello" t.id)
      | P_ws.Data s -> (
          let json = Yojson.Safe.from_string s in
          let open Yojson.Safe.Util in
          match op_of_int (json |> member "op" |> to_int) with
          | Hello ->
              let interval =
                json |> member "d" |> member "heartbeat_interval" |> to_int
              in
              t.heartbeat_interval <- Some (float_of_int interval /. 1000.)
          | op ->
              failwith
                (Printf.sprintf "shard %d: expected hello, got op %d" t.id
                   (int_of_op op)))

    let identify (conn : P_ws.t) (t : t) : unit =
      let properties =
        `Assoc
          [
            ("os", `String "linux");
            ("browser", `String "discordml");
            ("device", `String "discordml");
          ]
      in
      let d =
        `Assoc
          [
            ("token", `String t.token);
            ("intents", `Int t.intents);
            ("shard", `List [ `Int t.id; `Int t.num_shards ]);
            ("properties", properties);
          ]
      in
      let payload = `Assoc [ ("op", `Int (int_of_op Identify)); ("d", d) ] in
      P_ws.send_text conn (Yojson.Safe.to_string payload)

    let resume (conn : P_ws.t) (t : t) : unit =
      match (t.session_id, t.seq) with
      | Some session_id, Some seq ->
          t.replaying <- true;
          t.replayed_events <- 0;
          let d =
            `Assoc
              [
                ("token", `String t.token);
                ("session_id", `String session_id);
                ("seq", `Int seq);
              ]
          in
          let payload = `Assoc [ ("op", `Int (int_of_op Resume)); ("d", d) ] in
          P_ws.send_text conn (Yojson.Safe.to_string payload)
      | _ ->
          t.replaying <- false;
          identify conn t

    let send_heartbeat (conn : P_ws.t) (t : t) : unit =
      let d = match t.seq with Some s -> `Int s | None -> `Null in
      let payload = `Assoc [ ("op", `Int (int_of_op Heartbeat)); ("d", d) ] in
      P_ws.send_text conn (Yojson.Safe.to_string payload);
      t.heartbeat_sent_at <-
        (match t.now with Some now -> Some (now ()) | None -> None);
      t.acked <- false

    let heartbeat_loop clock (sw : Eio.Switch.t) (conn : P_ws.t) (t : t) : unit
        =
      match t.heartbeat_interval with
      | None -> ()
      | Some interval ->
          Eio.Time.sleep clock (interval *. random_float 1.);
          let rec loop first =
            if (not first) && not t.acked then begin
              P_ws.close conn;
              Eio.Switch.fail sw (Failure "heartbeat ack timeout")
            end
            else begin
              send_heartbeat conn t;
              Eio.Time.sleep clock interval;
              loop false
            end
          in
          loop true

    let handle_ready (t : t) (d : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      t.session_id <- Some (d |> member "session_id" |> to_string);
      t.resume_gateway_url <-
        Some (d |> member "resume_gateway_url" |> to_string)

    type close_reason =
      | Reconnect_requested
      | Session_invalid of bool
      | Socket_closed of P_ws.close_code * string

    let listen on_event dispatch (conn : P_ws.t) (t : t) : close_reason =
      let open Yojson.Safe.Util in
      let rec loop () =
        match P_ws.recv conn with
        | P_ws.Closed (code, reason) -> Socket_closed (code, reason)
        | P_ws.Data s -> (
            let json = Yojson.Safe.from_string s in
            match op_of_int (json |> member "op" |> to_int) with
            | Heartbeat_ack ->
                (match (t.heartbeat_sent_at, t.now) with
                | Some sent, Some now ->
                    t.ping <- Some ((now () -. sent) *. 1000.)
                | _ -> ());
                t.heartbeat_sent_at <- None;
                t.acked <- true;
                loop ()
            | Heartbeat ->
                send_heartbeat conn t;
                loop ()
            | Dispatch ->
                (match json |> member "s" |> to_int_option with
                | Some seq -> t.seq <- Some seq
                | None -> ());
                (match json |> member "t" |> to_string_option with
                | Some "READY" ->
                    handle_ready t (json |> member "d");
                    t.established <- true;
                    t.replaying <- false;
                    t.status <- Ready;
                    emit on_event t Shard_ready;
                    dispatch "READY" (json |> member "d")
                | Some "RESUMED" ->
                    t.established <- true;
                    let replayed =
                      if t.replaying then Some t.replayed_events else None
                    in
                    t.replaying <- false;
                    t.status <- Ready;
                    emit on_event t (Shard_resumed replayed);
                    dispatch "RESUMED" (json |> member "d")
                | Some name ->
                    if t.replaying then
                      t.replayed_events <- t.replayed_events + 1;
                    dispatch name (json |> member "d")
                | None -> ());
                loop ()
            | Reconnect -> Reconnect_requested
            | Invalid_session ->
                let resumable =
                  match json |> member "d" with `Bool b -> b | _ -> false
                in
                Session_invalid resumable
            | _ -> loop ())
      in
      loop ()

    let base_delay : float = 1.
    let max_delay : float = 60.

    let fatal_close = function
      | P_ws.Authentication_failed | P_ws.Invalid_shard | P_ws.Sharding_required
      | P_ws.Invalid_api_version | P_ws.Invalid_intents
      | P_ws.Disallowed_intents ->
          true
      | _ -> false

    let clear_session (t : t) : unit =
      t.session_id <- None;
      t.resume_gateway_url <- None;
      t.seq <- None;
      t.replaying <- false;
      t.replayed_events <- 0

    type action = Stop | Reconnect
    type delay = Backoff | Jitter of float * float
    type plan = { action : action; clear_session : bool; delay : delay }

    let plan_of_reason ~(resume_failed : bool) (reason : close_reason) : plan =
      match reason with
      | Reconnect_requested ->
          { action = Reconnect; clear_session = false; delay = Backoff }
      | Session_invalid true ->
          { action = Reconnect; clear_session = false; delay = Jitter (1., 5.) }
      | Session_invalid false ->
          { action = Reconnect; clear_session = true; delay = Jitter (1., 5.) }
      | Socket_closed (code, _) when fatal_close code ->
          { action = Stop; clear_session = false; delay = Backoff }
      | Socket_closed (P_ws.Invalid_seq, _)
      | Socket_closed (P_ws.Session_timed_out, _) ->
          { action = Reconnect; clear_session = true; delay = Backoff }
      | Socket_closed (P_ws.Rate_limited, _) ->
          { action = Reconnect; clear_session = false; delay = Jitter (1., 5.) }
      | Socket_closed _ when resume_failed ->
          { action = Reconnect; clear_session = true; delay = Backoff }
      | Socket_closed _ ->
          { action = Reconnect; clear_session = false; delay = Backoff }

    let run ?on_event ~dispatch ~(net : 'a Eio.Net.t) clock (t : t) : unit =
      let jitter d = d *. (0.5 +. random_float 1.) in
      t.now <- Some (fun () -> Eio.Time.now clock);
      let rec loop delay =
        let resume_attempted = t.session_id <> None && t.seq <> None in
        let url =
          match (t.session_id, t.resume_gateway_url) with
          | Some _, Some r -> r
          | _ -> t.url
        in
        let full = P_ws.gateway_url ~url ~shard:t.id ~num_shards:t.num_shards in
        t.established <- false;
        t.acked <- true;
        t.status <- Connecting;
        emit on_event t (Shard_debug (Printf.sprintf "connecting to %s" full));
        let reason =
          try
            Eio.Switch.run @@ fun sw ->
            let conn = P_ws.connect ~sw ~net ~url:full in
            t.conn <- Some conn;
            read_hello conn t;
            if resume_attempted then begin
              t.status <- Resuming;
              emit on_event t (Shard_debug "resuming session")
            end
            else begin
              t.status <- Identifying;
              emit on_event t (Shard_debug "identifying")
            end;
            Eio.Fiber.fork ~sw (fun () -> heartbeat_loop clock sw conn t);
            resume conn t;
            listen on_event dispatch conn t
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              emit on_event t (Shard_error { message = Printexc.to_string exn });
              Socket_closed (P_ws.Abnormal, Printexc.to_string exn)
        in
        t.conn <- None;
        (match reason with
        | Socket_closed (code, detail) ->
            emit on_event t
              (Shard_disconnected
                 { code = P_ws.int_of_close_code code; reason = detail })
        | Session_invalid false ->
            emit on_event t (Shard_invalidated "session invalidated")
        | _ -> ());
        let resume_failed = resume_attempted && not t.established in
        let plan = plan_of_reason ~resume_failed reason in
        match plan.action with
        | Stop -> (
            t.status <- Disconnected;
            match reason with
            | Socket_closed (P_ws.Disallowed_intents, _) ->
                let message =
                  "intents not enabled for this application (enable privileged \
                   intents in the Discord developer portal)"
                in
                prerr_endline ("shard " ^ string_of_int t.id ^ ": " ^ message);
                emit on_event t (Shard_error { message })
            | Socket_closed (P_ws.Authentication_failed, _) ->
                let message = "authentication failed (check the bot token)" in
                prerr_endline ("shard " ^ string_of_int t.id ^ ": " ^ message);
                emit on_event t (Shard_error { message })
            | Socket_closed (code, detail) ->
                let message =
                  Printf.sprintf "fatal gateway close: %s%s"
                    (P_ws.show_close_code code)
                    (if detail = "" then "" else " (" ^ detail ^ ")")
                in
                prerr_endline (Printf.sprintf "shard %d: %s" t.id message);
                emit on_event t (Shard_error { message })
            | _ -> ())
        | Reconnect ->
            t.status <- Reconnecting;
            let wait = if t.established then base_delay else delay in
            let next_delay = min max_delay (wait *. 2.) in
            if plan.clear_session then clear_session t;
            let seconds =
              match plan.delay with
              | Backoff -> jitter wait
              | Jitter (lo, hi) -> lo +. random_float (hi -. lo)
            in
            emit on_event t (Shard_reconnecting { delay = seconds });
            Eio.Time.sleep clock seconds;
            loop next_delay
      in
      loop base_delay
  end :
    Shard)
