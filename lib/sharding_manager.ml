module type Sharding_manager = sig
  type t

  type state =
    | Pending
    | Starting
    | Ready
    | Disconnected
    | Restarting
    | Stopped
    | Failed

  type exit_cause = Exited of int | Signaled of int | Spawn_failed of string
  type output_stream = Stdout | Stderr

  type shard = {
    id : int;
    state : state;
    restarts : int;
    pid : int option;
    last_exit : exit_cause option;
  }

  type event =
    | Shard_started of { shard_id : int; pid : int }
    | Shard_ready of { shard_id : int }
    | Shard_error of { shard_id : int; message : string }
    | Shard_disconnected of { shard_id : int; code : int; reason : string }
    | Shard_status of { shard_id : int; status : string }
    | Shard_output of { shard_id : int; stream : output_stream; line : string }
    | Shard_ipc of { shard_id : int; payload : Yojson.Safe.t }
    | Shard_response of {
        shard_id : int;
        request : string;
        payload : Yojson.Safe.t;
      }
    | Shard_restarting of { shard_id : int; restarts : int; delay : float }
    | Shard_exited of { shard_id : int; cause : exit_cause }
    | Shard_stopped of { shard_id : int }
    | Shard_failed of { shard_id : int; reason : string }
    | Manager_stopped
    | Manager_failed of string

  type config = {
    token : string;
    total_shards : int;
    worker_executable : string;
    worker_args : string list;
    worker_env : (string * string) list;
    max_restarts : int;
    backoff_initial : float;
    backoff_max : float;
    stop_timeout : float;
  }

  val default_config :
    token:string -> total_shards:int -> worker_executable:string -> config

  val validate_config : config -> (unit, string) result
  val create : config -> t
  val start : env:Eio_unix.Stdenv.base -> t -> unit
  val stop : t -> unit
  val shards : t -> shard list
  val shard : t -> int -> shard option
  val shard_ids : t -> int list
  val is_running : t -> bool
  val is_failed : t -> bool
  val failure : t -> string option
  val broadcast : t -> Yojson.Safe.t -> (string * int, string) result
  val send : t -> int -> Yojson.Safe.t -> (string, string) result
  val on_event : t -> (t -> event -> unit) -> unit
  val show : t -> string
  val worker_arguments : config -> shard_id:int -> string list
  val worker_environment : config -> shard_id:int -> (string * string) list
  val backoff_delay : config -> restart:int -> float
  val should_restart : config -> restarts:int -> bool
  val redact : config -> string -> string

  type ipc_message =
    | Ipc_ready
    | Ipc_error of string
    | Ipc_disconnected of { code : int; reason : string }
    | Ipc_status of string
    | Ipc_response of { request : string; payload : Yojson.Safe.t }
    | Ipc_unknown of Yojson.Safe.t

  val ipc_prefix : string
  val encode_ipc : ipc_message -> string
  val decode_ipc : string -> ipc_message option
  val encode_broadcast : request:string -> payload:Yojson.Safe.t -> string
  val decode_broadcast : string -> (string * Yojson.Safe.t) option
end

include (
  struct
    exception Stop_timeout

    type state =
      | Pending
      | Starting
      | Ready
      | Disconnected
      | Restarting
      | Stopped
      | Failed

    type exit_cause = Exited of int | Signaled of int | Spawn_failed of string
    type output_stream = Stdout | Stderr

    type shard = {
      id : int;
      state : state;
      restarts : int;
      pid : int option;
      last_exit : exit_cause option;
    }

    type event =
      | Shard_started of { shard_id : int; pid : int }
      | Shard_ready of { shard_id : int }
      | Shard_error of { shard_id : int; message : string }
      | Shard_disconnected of { shard_id : int; code : int; reason : string }
      | Shard_status of { shard_id : int; status : string }
      | Shard_output of {
          shard_id : int;
          stream : output_stream;
          line : string;
        }
      | Shard_ipc of { shard_id : int; payload : Yojson.Safe.t }
      | Shard_response of {
          shard_id : int;
          request : string;
          payload : Yojson.Safe.t;
        }
      | Shard_restarting of { shard_id : int; restarts : int; delay : float }
      | Shard_exited of { shard_id : int; cause : exit_cause }
      | Shard_stopped of { shard_id : int }
      | Shard_failed of { shard_id : int; reason : string }
      | Manager_stopped
      | Manager_failed of string

    type config = {
      token : string;
      total_shards : int;
      worker_executable : string;
      worker_args : string list;
      worker_env : (string * string) list;
      max_restarts : int;
      backoff_initial : float;
      backoff_max : float;
      stop_timeout : float;
    }

    type ipc_message =
      | Ipc_ready
      | Ipc_error of string
      | Ipc_disconnected of { code : int; reason : string }
      | Ipc_status of string
      | Ipc_response of { request : string; payload : Yojson.Safe.t }
      | Ipc_unknown of Yojson.Safe.t

    let ipc_prefix = "DISCORDML_IPC "

    let default_config ~token ~total_shards ~worker_executable =
      {
        token;
        total_shards;
        worker_executable;
        worker_args = [];
        worker_env = [];
        max_restarts = 10;
        backoff_initial = 1.;
        backoff_max = 60.;
        stop_timeout = 5.;
      }

    let is_finite value = Float.is_finite value

    let validate_config (config : config) : (unit, string) result =
      if config.token = "" then Error "token must not be empty"
      else if config.total_shards <= 0 then
        Error "total_shards must be greater than zero"
      else if config.worker_executable = "" then
        Error "worker_executable must not be empty"
      else if config.max_restarts < 0 then
        Error "max_restarts must not be negative"
      else if
        (not (is_finite config.backoff_initial)) || config.backoff_initial < 0.
      then Error "backoff_initial must be a finite non-negative number"
      else if (not (is_finite config.backoff_max)) || config.backoff_max < 0.
      then Error "backoff_max must be a finite non-negative number"
      else if config.backoff_max < config.backoff_initial then
        Error "backoff_max must be at least backoff_initial"
      else if (not (is_finite config.stop_timeout)) || config.stop_timeout < 0.
      then Error "stop_timeout must be a finite non-negative number"
      else Ok ()

    let find_substring haystack needle start =
      let haystack_length = String.length haystack in
      let needle_length = String.length needle in
      let rec loop index =
        if index + needle_length > haystack_length then None
        else if String.sub haystack index needle_length = needle then Some index
        else loop (index + 1)
      in
      loop start

    let replace_all haystack needle replacement =
      if needle = "" then haystack
      else
        let buffer = Buffer.create (String.length haystack) in
        let rec loop index =
          match find_substring haystack needle index with
          | None ->
              Buffer.add_substring buffer haystack index
                (String.length haystack - index)
          | Some found ->
              Buffer.add_substring buffer haystack index (found - index);
              Buffer.add_string buffer replacement;
              loop (found + String.length needle)
        in
        loop 0;
        Buffer.contents buffer

    let contains haystack needle =
      match find_substring haystack needle 0 with
      | Some _ -> true
      | None -> false

    let sensitive_key key =
      let key = String.uppercase_ascii key in
      List.exists
        (fun marker -> contains key marker)
        [ "TOKEN"; "SECRET"; "PASSWORD"; "KEY" ]

    let secrets (config : config) =
      let from_env =
        List.filter_map
          (fun (key, value) ->
            if value <> "" && sensitive_key key then Some value else None)
          config.worker_env
      in
      (if config.token = "" then [] else [ config.token ]) @ from_env
      |> List.sort (fun left right ->
          Int.compare (String.length right) (String.length left))

    let redact (config : config) (text : string) =
      List.fold_left
        (fun text secret -> replace_all text secret "<redacted>")
        text (secrets config)

    let worker_arguments (config : config) ~(shard_id : int) : string list =
      let rec strip = function
        | ("--shard-id" | "--shard-count") :: _ :: rest -> strip rest
        | ("--shard-id" | "--shard-count") :: [] -> []
        | arg :: rest
          when String.starts_with ~prefix:"--shard-id=" arg
               || String.starts_with ~prefix:"--shard-count=" arg ->
            strip rest
        | arg :: rest -> arg :: strip rest
        | [] -> []
      in
      strip config.worker_args
      @ [
          "--shard-id";
          string_of_int shard_id;
          "--shard-count";
          string_of_int config.total_shards;
        ]

    let worker_environment (config : config) ~(shard_id : int) :
        (string * string) list =
      let reserved =
        [
          ("DISCORDML_SHARD_ID", string_of_int shard_id);
          ("DISCORDML_SHARD_COUNT", string_of_int config.total_shards);
          ("DISCORDML_TOKEN", config.token);
        ]
      in
      let reserved_keys = List.map fst reserved in
      let user =
        List.filter
          (fun (key, _) -> not (List.mem key reserved_keys))
          config.worker_env
      in
      user @ reserved

    let backoff_delay (config : config) ~(restart : int) : float =
      if restart <= 0 then config.backoff_initial
      else
        let exponent = float_of_int (restart - 1) in
        let delay = config.backoff_initial *. (2. ** exponent) in
        if not (is_finite delay) then config.backoff_max
        else min config.backoff_max delay

    let should_restart (config : config) ~(restarts : int) : bool =
      restarts < config.max_restarts

    let assoc_string fields name =
      match List.assoc_opt name fields with
      | Some (`String value) -> Some value
      | _ -> None

    let assoc_int fields name =
      match List.assoc_opt name fields with
      | Some (`Int value) -> Some value
      | _ -> None

    let encode_ipc (message : ipc_message) : string =
      let json =
        match message with
        | Ipc_ready -> `Assoc [ ("type", `String "ready") ]
        | Ipc_error message ->
            `Assoc [ ("type", `String "error"); ("message", `String message) ]
        | Ipc_disconnected { code; reason } ->
            `Assoc
              [
                ("type", `String "disconnect");
                ("code", `Int code);
                ("reason", `String reason);
              ]
        | Ipc_status status ->
            `Assoc [ ("type", `String "status"); ("status", `String status) ]
        | Ipc_response { request; payload } ->
            `Assoc
              [
                ("type", `String "response");
                ("request", `String request);
                ("payload", payload);
              ]
        | Ipc_unknown payload -> payload
      in
      ipc_prefix ^ Yojson.Safe.to_string json

    let decode_ipc (line : string) : ipc_message option =
      if not (String.starts_with ~prefix:ipc_prefix line) then None
      else
        let payload =
          String.sub line (String.length ipc_prefix)
            (String.length line - String.length ipc_prefix)
        in
        try
          match Yojson.Safe.from_string payload with
          | `Assoc fields as json -> (
              match assoc_string fields "type" with
              | Some "ready" -> Some Ipc_ready
              | Some "error" -> (
                  match assoc_string fields "message" with
                  | Some message -> Some (Ipc_error message)
                  | None -> Some (Ipc_unknown json))
              | Some "disconnect" -> (
                  match
                    (assoc_int fields "code", assoc_string fields "reason")
                  with
                  | Some code, Some reason ->
                      Some (Ipc_disconnected { code; reason })
                  | _ -> Some (Ipc_unknown json))
              | Some "status" -> (
                  match assoc_string fields "status" with
                  | Some status -> Some (Ipc_status status)
                  | None -> Some (Ipc_unknown json))
              | Some "response" -> (
                  match assoc_string fields "request" with
                  | Some request ->
                      let payload =
                        Option.value
                          (List.assoc_opt "payload" fields)
                          ~default:`Null
                      in
                      Some (Ipc_response { request; payload })
                  | None -> Some (Ipc_unknown json))
              | _ -> Some (Ipc_unknown json))
          | _ -> None
        with Yojson.Json_error _ -> None

    let encode_broadcast ~(request : string) ~(payload : Yojson.Safe.t) : string
        =
      Yojson.Safe.to_string
        (`Assoc
           [
             ("type", `String "broadcast");
             ("request", `String request);
             ("payload", payload);
           ])

    let decode_broadcast (line : string) : (string * Yojson.Safe.t) option =
      try
        match Yojson.Safe.from_string line with
        | `Assoc fields -> (
            match
              (assoc_string fields "type", assoc_string fields "request")
            with
            | Some "broadcast", Some request ->
                let payload =
                  Option.value (List.assoc_opt "payload" fields) ~default:`Null
                in
                Some (request, payload)
            | _ -> None)
        | _ -> None
      with Yojson.Json_error _ -> None

    type worker = {
      id : int;
      mutable state : state;
      mutable restarts : int;
      mutable pid : int option;
      mutable last_exit : exit_cause option;
      mutable write : (string -> (unit, string) result) option;
      mutable shutdown : (unit -> unit) option;
    }

    type t = {
      config : config;
      workers : (int, worker) Hashtbl.t;
      workers_mutex : Eio.Mutex.t;
      handlers : (t -> event -> unit) list Atomic.t;
      started : bool Atomic.t;
      running : bool Atomic.t;
      stop_requested : bool Atomic.t;
      failure_reason : string option Atomic.t;
      request_counter : int Atomic.t;
      stop_promise : unit Eio.Promise.t;
      stop_resolver : unit Eio.Promise.u;
      done_promise : unit Eio.Promise.t;
      done_resolver : unit Eio.Promise.u;
      active : int Atomic.t;
      mutable switch : Eio.Switch.t option;
    }

    let make_worker id =
      {
        id;
        state = Pending;
        restarts = 0;
        pid = None;
        last_exit = None;
        write = None;
        shutdown = None;
      }

    let create (config : config) : t =
      match validate_config config with
      | Error message -> invalid_arg ("Sharding_manager: " ^ message)
      | Ok () ->
          let workers = Hashtbl.create config.total_shards in
          for id = 0 to config.total_shards - 1 do
            Hashtbl.add workers id (make_worker id)
          done;
          let stop_promise, stop_resolver = Eio.Promise.create () in
          let done_promise, done_resolver = Eio.Promise.create () in
          {
            config;
            workers;
            workers_mutex = Eio.Mutex.create ();
            handlers = Atomic.make [];
            started = Atomic.make false;
            running = Atomic.make false;
            stop_requested = Atomic.make false;
            failure_reason = Atomic.make None;
            request_counter = Atomic.make 0;
            stop_promise;
            stop_resolver;
            done_promise;
            done_resolver;
            active = Atomic.make 0;
            switch = None;
          }

    let on_event (manager : t) (handler : t -> event -> unit) : unit =
      let rec add () =
        let old = Atomic.get manager.handlers in
        if not (Atomic.compare_and_set manager.handlers old (handler :: old))
        then add ()
      in
      add ()

    let emit (manager : t) (event : event) : unit =
      List.iter
        (fun handler ->
          try handler manager event with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              prerr_endline
                ("sharding manager handler error: " ^ Printexc.to_string exn))
        (Atomic.get manager.handlers)

    let worker_list (manager : t) : worker list =
      Eio.Mutex.use_ro manager.workers_mutex (fun () ->
          Hashtbl.fold (fun _ worker acc -> worker :: acc) manager.workers [])

    let find_worker (manager : t) (id : int) : worker option =
      Eio.Mutex.use_ro manager.workers_mutex (fun () ->
          Hashtbl.find_opt manager.workers id)

    let worker_snapshot (worker : worker) : shard =
      {
        id = worker.id;
        state = worker.state;
        restarts = worker.restarts;
        pid = worker.pid;
        last_exit = worker.last_exit;
      }

    let shards (manager : t) : shard list =
      worker_list manager |> List.map worker_snapshot
      |> List.sort (fun (a : shard) (b : shard) -> Int.compare a.id b.id)

    let shard (manager : t) (id : int) : shard option =
      Option.map worker_snapshot (find_worker manager id)

    let shard_ids (manager : t) : int list =
      List.init manager.config.total_shards Fun.id

    let state_name = function
      | Pending -> "pending"
      | Starting -> "starting"
      | Ready -> "ready"
      | Disconnected -> "disconnected"
      | Restarting -> "restarting"
      | Stopped -> "stopped"
      | Failed -> "failed"

    let show (manager : t) : string =
      let failure =
        match Atomic.get manager.failure_reason with
        | Some reason -> reason
        | None -> "none"
      in
      let shards =
        shards manager
        |> List.map (fun (shard : shard) ->
            Printf.sprintf "%d:%s:%d" shard.id (state_name shard.state)
              shard.restarts)
        |> String.concat ","
      in
      Printf.sprintf
        "Sharding_manager{total_shards=%d; running=%b; failure=%s; shards=[%s]}"
        manager.config.total_shards
        (Atomic.get manager.running)
        failure shards

    let is_running (manager : t) : bool = Atomic.get manager.running

    let is_failed (manager : t) : bool =
      Atomic.get manager.failure_reason <> None

    let failure (manager : t) : string option =
      Atomic.get manager.failure_reason

    let set_failure (manager : t) (reason : string) : unit =
      let rec loop () =
        match Atomic.get manager.failure_reason with
        | Some _ -> ()
        | None ->
            if
              not
                (Atomic.compare_and_set manager.failure_reason None
                   (Some reason))
            then loop ()
      in
      loop ()

    let update_worker (manager : t) (id : int) (f : worker -> unit) : unit =
      Eio.Mutex.use_rw ~protect:true manager.workers_mutex (fun () ->
          match Hashtbl.find_opt manager.workers id with
          | Some worker -> f worker
          | None -> ())

    let shutdown_worker (worker : worker) : unit =
      match worker.shutdown with
      | Some shutdown -> (
          try shutdown () with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | _ -> ())
      | None -> ()

    let request_stop ?reason (manager : t) : unit =
      (match reason with
      | Some reason -> set_failure manager reason
      | None -> ());
      if Atomic.compare_and_set manager.stop_requested false true then begin
        Eio.Promise.resolve manager.stop_resolver ();
        List.iter shutdown_worker (worker_list manager)
      end

    let stop (manager : t) : unit =
      if Atomic.get manager.running then request_stop manager

    let describe_exit (cause : exit_cause) : string =
      match cause with
      | Exited code -> Printf.sprintf "worker exited with code %d" code
      | Signaled signal ->
          Printf.sprintf "worker was terminated by signal %d" signal
      | Spawn_failed message -> "worker failed to start: " ^ message

    let environment (config : config) ~(shard_id : int) : string array =
      let extras = worker_environment config ~shard_id in
      let reserved = List.map fst extras in
      let inherited =
        Unix.environment () |> Array.to_list
        |> List.filter (fun entry ->
            match String.index_opt entry '=' with
            | Some index ->
                let key = String.sub entry 0 index in
                not (List.mem key reserved)
            | None -> true)
      in
      let extra_entries =
        List.map (fun (key, value) -> key ^ "=" ^ value) extras
      in
      Array.of_list (inherited @ extra_entries)

    let handle_output manager worker stream line =
      let line = redact manager.config line in
      let label = match stream with Stdout -> "stdout" | Stderr -> "stderr" in
      prerr_endline (Printf.sprintf "[shard %d %s] %s" worker.id label line);
      emit manager (Shard_output { shard_id = worker.id; stream; line })

    let handle_ipc manager worker (message : ipc_message) : unit =
      match message with
      | Ipc_ready ->
          update_worker manager worker.id (fun worker -> worker.state <- Ready);
          emit manager (Shard_ready { shard_id = worker.id })
      | Ipc_error message ->
          emit manager
            (Shard_error
               { shard_id = worker.id; message = redact manager.config message })
      | Ipc_disconnected { code; reason } ->
          update_worker manager worker.id (fun worker ->
              worker.state <- Disconnected);
          emit manager
            (Shard_disconnected
               {
                 shard_id = worker.id;
                 code;
                 reason = redact manager.config reason;
               })
      | Ipc_status status ->
          update_worker manager worker.id (fun worker ->
              let normalized = String.lowercase_ascii status in
              if normalized = "ready" then worker.state <- Ready
              else if normalized = "disconnected" then
                worker.state <- Disconnected);
          emit manager
            (Shard_status
               { shard_id = worker.id; status = redact manager.config status })
      | Ipc_response { request; payload } ->
          emit manager
            (Shard_response { shard_id = worker.id; request; payload })
      | Ipc_unknown payload ->
          emit manager (Shard_ipc { shard_id = worker.id; payload })

    let max_output_line = 1_000_000

    let fail_output_stream manager worker stream exn =
      if not (Atomic.get manager.stop_requested) then begin
        let label =
          match stream with Stdout -> "stdout" | Stderr -> "stderr"
        in
        let message =
          match exn with
          | Eio.Buf_read.Buffer_limit_exceeded ->
              Printf.sprintf "%s line exceeded %d bytes" label max_output_line
          | exn ->
              Printf.sprintf "%s read failed: %s" label (Printexc.to_string exn)
        in
        emit manager
          (Shard_error
             { shard_id = worker.id; message = redact manager.config message });
        shutdown_worker worker
      end

    let read_output manager worker stream flow =
      let reader = Eio.Buf_read.of_flow flow ~max_size:max_output_line in
      let rec loop () =
        match Eio.Buf_read.line reader with
        | line ->
            let line =
              if String.length line > 0 && line.[String.length line - 1] = '\r'
              then String.sub line 0 (String.length line - 1)
              else line
            in
            (match decode_ipc line with
            | Some message -> handle_ipc manager worker message
            | None -> handle_output manager worker stream line);
            loop ()
        | exception End_of_file -> ()
        | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
        | exception Stop_timeout -> raise Stop_timeout
        | exception exn -> fail_output_stream manager worker stream exn
      in
      loop ()

    let clear_process (manager : t) id =
      update_worker manager id (fun worker ->
          (match worker.shutdown with
          | Some shutdown -> ( try shutdown () with _ -> ())
          | None -> ());
          worker.write <- None;
          worker.shutdown <- None;
          worker.pid <- None)

    let run_process manager ~mgr ~sw (worker : worker) :
        (exit_cause, string) result =
      let stdin_read, stdin_write = Eio.Process.pipe ~sw mgr in
      let stdout_read, stdout_write = Eio.Process.pipe ~sw mgr in
      let stderr_read, stderr_write = Eio.Process.pipe ~sw mgr in
      let close_ends () =
        (try Eio.Flow.close stdin_read with _ -> ());
        (try Eio.Flow.close stdin_write with _ -> ());
        (try Eio.Flow.close stdout_read with _ -> ());
        (try Eio.Flow.close stdout_write with _ -> ());
        (try Eio.Flow.close stderr_read with _ -> ());
        try Eio.Flow.close stderr_write with _ -> ()
      in
      let args =
        manager.config.worker_executable
        :: worker_arguments manager.config ~shard_id:worker.id
      in
      let env = environment manager.config ~shard_id:worker.id in
      match
        Eio.Process.spawn ~sw mgr ~stdin:stdin_read ~stdout:stdout_write
          ~stderr:stderr_write ~env args
      with
      | process -> (
          Eio.Flow.close stdin_read;
          Eio.Flow.close stdout_write;
          Eio.Flow.close stderr_write;
          let pid = Eio.Process.pid process in
          let write line =
            try
              Eio.Flow.copy_string (line ^ "\n") stdin_write;
              Ok ()
            with exn -> Error (Printexc.to_string exn)
          in
          let shutdown () =
            (try Eio.Flow.close stdin_write with _ -> ());
            try Eio.Process.signal process Sys.sigterm with _ -> ()
          in
          update_worker manager worker.id (fun worker ->
              worker.state <- Starting;
              worker.pid <- Some pid;
              worker.write <- Some write;
              worker.shutdown <- Some shutdown);
          Eio.Fiber.fork ~sw (fun () ->
              read_output manager worker Stdout stdout_read);
          Eio.Fiber.fork ~sw (fun () ->
              read_output manager worker Stderr stderr_read);
          emit manager (Shard_started { shard_id = worker.id; pid });
          let status =
            try Ok (Eio.Process.await process) with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | Stop_timeout -> raise Stop_timeout
            | exn -> Error (Printexc.to_string exn)
          in
          clear_process manager worker.id;
          match status with
          | Ok (`Exited code) -> Ok (Exited code)
          | Ok (`Signaled signal) -> Ok (Signaled signal)
          | Error message -> Error message)
      | exception exn ->
          close_ends ();
          Error (Printexc.to_string exn)

    let sleep_or_stop manager ~(clock : _ Eio.Time.clock) delay =
      Eio.Fiber.first
        (fun () ->
          Eio.Time.sleep clock delay;
          true)
        (fun () ->
          Eio.Promise.await manager.stop_promise;
          false)

    let record_exit manager (worker : worker) (cause : exit_cause) : unit =
      update_worker manager worker.id (fun worker ->
          worker.last_exit <- Some cause);
      emit manager (Shard_exited { shard_id = worker.id; cause })

    let rec supervise manager ~mgr ~sw ~clock (worker : worker) : unit =
      match run_process manager ~mgr ~sw worker with
      | Ok cause ->
          record_exit manager worker cause;
          handle_exit manager ~mgr ~sw ~clock worker cause
      | Error message ->
          let cause = Spawn_failed (redact manager.config message) in
          record_exit manager worker cause;
          handle_exit manager ~mgr ~sw ~clock worker cause

    and handle_exit manager ~mgr ~sw ~clock (worker : worker)
        (cause : exit_cause) : unit =
      if Atomic.get manager.stop_requested then begin
        update_worker manager worker.id (fun worker -> worker.state <- Stopped);
        emit manager (Shard_stopped { shard_id = worker.id })
      end
      else if should_restart manager.config ~restarts:worker.restarts then begin
        let restarts = worker.restarts + 1 in
        let delay = backoff_delay manager.config ~restart:restarts in
        update_worker manager worker.id (fun worker ->
            worker.restarts <- restarts;
            worker.state <- Restarting);
        emit manager
          (Shard_restarting { shard_id = worker.id; restarts; delay });
        if sleep_or_stop manager ~clock delay then
          supervise manager ~mgr ~sw ~clock worker
        else begin
          update_worker manager worker.id (fun worker ->
              worker.state <- Stopped);
          emit manager (Shard_stopped { shard_id = worker.id })
        end
      end
      else begin
        let reason =
          Printf.sprintf "shard %d stopped after %d restart(s): %s" worker.id
            worker.restarts
            (redact manager.config (describe_exit cause))
        in
        update_worker manager worker.id (fun worker -> worker.state <- Failed);
        emit manager (Shard_failed { shard_id = worker.id; reason });
        request_stop manager ~reason
      end

    let rec run_worker manager ~mgr ~sw ~clock (worker : worker) : unit =
      Fun.protect
        ~finally:(fun () ->
          if Atomic.fetch_and_add manager.active (-1) = 1 then
            Eio.Promise.resolve manager.done_resolver ())
        (fun () ->
          try supervise manager ~mgr ~sw ~clock worker with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Stop_timeout -> raise Stop_timeout
          | exn ->
              let message = Printexc.to_string exn in
              let reason =
                Printf.sprintf "shard %d supervisor failed: %s" worker.id
                  (redact manager.config message)
              in
              update_worker manager worker.id (fun worker ->
                  worker.state <- Failed);
              emit manager (Shard_failed { shard_id = worker.id; reason });
              request_stop manager ~reason)

    let start ~(env : Eio_unix.Stdenv.base) (manager : t) : unit =
      if Atomic.exchange manager.started true then
        invalid_arg "Sharding_manager.start: manager was already started";
      let clock = Eio.Stdenv.clock env in
      let mgr = Eio.Stdenv.process_mgr env in
      Atomic.set manager.running true;
      Atomic.set manager.active manager.config.total_shards;
      Fun.protect
        ~finally:(fun () ->
          Atomic.set manager.running false;
          manager.switch <- None)
        (fun () ->
          try
            Eio.Switch.run @@ fun sw ->
            manager.switch <- Some sw;
            Eio.Fiber.fork ~sw (fun () ->
                Eio.Fiber.first
                  (fun () ->
                    Eio.Promise.await manager.stop_promise;
                    Eio.Time.sleep clock manager.config.stop_timeout;
                    Eio.Switch.fail sw Stop_timeout)
                  (fun () -> Eio.Promise.await manager.done_promise));
            let workers =
              worker_list manager
              |> List.sort (fun (a : worker) (b : worker) ->
                  Int.compare a.id b.id)
            in
            List.iter
              (fun worker ->
                if Atomic.get manager.stop_requested then begin
                  update_worker manager worker.id (fun worker ->
                      worker.state <- Stopped);
                  emit manager (Shard_stopped { shard_id = worker.id });
                  if Atomic.fetch_and_add manager.active (-1) = 1 then
                    Eio.Promise.resolve manager.done_resolver ()
                end
                else
                  Eio.Fiber.fork ~sw (fun () ->
                      run_worker manager ~mgr ~sw ~clock worker))
              workers;
            Eio.Promise.await manager.done_promise
          with
          | Stop_timeout -> ()
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              let reason = redact manager.config (Printexc.to_string exn) in
              set_failure manager reason);
      match Atomic.get manager.failure_reason with
      | Some reason -> emit manager (Manager_failed reason)
      | None -> emit manager Manager_stopped

    let current_send manager id =
      Option.bind (find_worker manager id) (fun worker -> worker.write)

    let all_sends manager =
      List.filter_map (fun worker -> worker.write) (worker_list manager)

    let send (manager : t) (id : int) (payload : Yojson.Safe.t) :
        (string, string) result =
      if not (Atomic.get manager.running) then Error "manager is not running"
      else if Atomic.get manager.stop_requested then Error "manager is stopping"
      else
        match current_send manager id with
        | None -> Error (Printf.sprintf "shard %d worker is not running" id)
        | Some write -> (
            let request =
              string_of_int (Atomic.fetch_and_add manager.request_counter 1)
            in
            let line = encode_broadcast ~request ~payload in
            match write line with
            | Ok () -> Ok request
            | Error message -> Error (redact manager.config message))

    let broadcast (manager : t) (payload : Yojson.Safe.t) :
        (string * int, string) result =
      if not (Atomic.get manager.running) then Error "manager is not running"
      else if Atomic.get manager.stop_requested then Error "manager is stopping"
      else
        let request =
          string_of_int (Atomic.fetch_and_add manager.request_counter 1)
        in
        let line = encode_broadcast ~request ~payload in
        let delivered =
          List.fold_left
            (fun count write ->
              match write line with Ok () -> count + 1 | Error _ -> count)
            0 (all_sends manager)
        in
        if delivered = 0 then Error "no shard workers are connected"
        else Ok (request, delivered)
  end :
    Sharding_manager)
