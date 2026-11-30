open Discord
open Discord.Sharding_manager
open Test_util

let worker_path =
  Filename.concat (Filename.dirname Sys.executable_name) "fake_shard_worker.exe"

let contains haystack needle =
  let haystack_length = String.length haystack in
  let needle_length = String.length needle in
  let rec loop index =
    index + needle_length <= haystack_length
    && (String.sub haystack index needle_length = needle || loop (index + 1))
  in
  loop 0

let config ?(token = "test-token") ?(total_shards = 1) mode =
  {
    (default_config ~token ~total_shards ~worker_executable:worker_path) with
    worker_env = [ ("FAKE_SHARD_MODE", mode) ];
    max_restarts = 2;
    backoff_initial = 0.01;
    backoff_max = 0.05;
    stop_timeout = 1.;
  }

let wait_event clock events predicate =
  let deadline = Eio.Time.now clock +. 5. in
  let rec loop () =
    let remaining = deadline -. Eio.Time.now clock in
    if remaining <= 0. then None
    else
      match
        Eio.Time.with_timeout_exn clock remaining (fun () ->
            Eio.Stream.take events)
      with
      | event -> if predicate event then Some event else loop ()
      | exception Eio.Time.Timeout -> None
  in
  loop ()

let check_event name = function Some _ -> () | None -> check name false

let run_manager env config callback =
  let manager = create config in
  let events = Eio.Stream.create max_int in
  on_event manager (fun _ event -> Eio.Stream.add events event);
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () -> start ~env manager);
  Fun.protect
    ~finally:(fun () -> stop manager)
    (fun () -> callback manager events);
  manager

let test_configuration () =
  let valid = config "ready" in
  check_that (validate_config valid = Ok ());

  let invalid =
    [
      ({ valid with token = "" }, "empty token");
      ({ valid with total_shards = 0 }, "zero shards");
      ({ valid with worker_executable = "" }, "empty worker");
      ({ valid with max_restarts = -1 }, "negative restarts");
      ({ valid with backoff_initial = -1. }, "negative backoff");
      ({ valid with backoff_max = 0.001 }, "backoff max below initial");
      ({ valid with stop_timeout = -1. }, "negative stop timeout");
    ]
  in
  List.iter
    (fun (config, name) ->
      check name
        (match validate_config config with Error _ -> true | Ok () -> false))
    invalid;
  let raised =
    try
      ignore (create (List.hd invalid |> fst));
      false
    with Invalid_argument _ -> true
  in
  check "create rejects invalid config" raised;
  let shown = show (create (config ~token:"show-secret" "ready")) in
  check "show hides token" (not (contains shown "show-secret"));
  check "show includes shard count" (contains shown "total_shards=1")

let test_worker_construction () =
  let config =
    {
      (config "ready") with
      worker_args =
        [
          "extra";
          "value";
          "--shard-id";
          "9";
          "--shard-count";
          "99";
          "--shard-id=8";
          "--shard-count=88";
          "--shard-count";
        ];
      worker_env =
        [
          ("CUSTOM", "yes");
          ("DISCORDML_SHARD_ID", "not-used");
          ("DISCORDML_TOKEN", "not-used");
          ("MY_TOKEN", "worker-secret");
        ];
    }
  in
  check_list "worker arguments"
    (worker_arguments config ~shard_id:3)
    [ "extra"; "value"; "--shard-id"; "3"; "--shard-count"; "1" ];
  check_list "worker environment"
    (worker_environment config ~shard_id:3)
    [
      ("CUSTOM", "yes");
      ("MY_TOKEN", "worker-secret");
      ("DISCORDML_SHARD_ID", "3");
      ("DISCORDML_SHARD_COUNT", "1");
      ("DISCORDML_TOKEN", "test-token");
    ];
  check_string "redacted token"
    (redact config "test-token worker-secret")
    "<redacted> <redacted>";
  check_string "redacted environment value"
    (redact config "worker-secret")
    "<redacted>"

let test_backoff_policy () =
  let config =
    { (config "ready") with backoff_initial = 1.; backoff_max = 8. }
  in
  check_that (backoff_delay config ~restart:1 = 1.);
  check_that (backoff_delay config ~restart:2 = 2.);
  check_that (backoff_delay config ~restart:3 = 4.);
  check_that (backoff_delay config ~restart:4 = 8.);
  check_that (backoff_delay config ~restart:100 = 8.);
  check_that (should_restart config ~restarts:0);
  check_that (should_restart config ~restarts:1);
  check_that (not (should_restart { config with max_restarts = 1 } ~restarts:1))

let test_ipc_framing () =
  check_string "ready encoding" (encode_ipc Ipc_ready)
    (ipc_prefix ^ {|{"type":"ready"}|});
  check_that (decode_ipc (encode_ipc Ipc_ready) = Some Ipc_ready);
  check_that
    (decode_ipc (encode_ipc (Ipc_error "boom")) = Some (Ipc_error "boom"));
  check_that
    (decode_ipc (encode_ipc (Ipc_disconnected { code = 4004; reason = "auth" }))
    = Some (Ipc_disconnected { code = 4004; reason = "auth" }));
  check_that
    (decode_ipc (encode_ipc (Ipc_status "connected"))
    = Some (Ipc_status "connected"));
  check_that
    (decode_ipc
       (encode_ipc
          (Ipc_response
             { request = "7"; payload = `Assoc [ ("ok", `Bool true) ] }))
    = Some
        (Ipc_response { request = "7"; payload = `Assoc [ ("ok", `Bool true) ] })
    );
  check_none "unprefixed line" (decode_ipc "{\"type\":\"ready\"}");
  check_none "malformed line" (decode_ipc (ipc_prefix ^ "{not-json"));
  check_that
    (decode_ipc
       (encode_ipc (Ipc_unknown (`Assoc [ ("type", `String "other") ])))
    = Some (Ipc_unknown (`Assoc [ ("type", `String "other") ])));
  let line =
    encode_broadcast ~request:"3" ~payload:(`Assoc [ ("x", `Int 1) ])
  in
  check_that (decode_broadcast line = Some ("3", `Assoc [ ("x", `Int 1) ]));
  check_none "non-broadcast line" (decode_broadcast {|{"type":"other"}|})

let test_ready_broadcast_stop env =
  let config = config "ready" in
  let manager =
    run_manager env config (fun manager events ->
        let clock = Eio.Stdenv.clock env in
        check_event "status received"
          (wait_event clock events (function
            | Shard_status { shard_id = 0; status = "shard 0 of 1" } -> true
            | _ -> false));
        check_event "ready received"
          (wait_event clock events (function
            | Shard_ready { shard_id = 0 } -> true
            | _ -> false));
        (match shard manager 0 with
        | Some shard -> check "ready state" (shard.state = Ready)
        | None -> check "shard exists" false);
        let payload = `Assoc [ ("hello", `String "world") ] in
        let request =
          match broadcast manager payload with
          | Ok (request, 1) -> request
          | Ok (_, count) ->
              check "broadcast delivery count" false;
              ignore count;
              ""
          | Error message ->
              check ("broadcast failed: " ^ message) false;
              ""
        in
        check_event "broadcast response"
          (wait_event clock events (function
            | Shard_response
                { shard_id = 0; request = received; payload = body }
              when received = request && body = payload ->
                true
            | _ -> false)))
  in
  check "not failed" (not (is_failed manager));
  match shard manager 0 with
  | Some shard -> check "stopped state" (shard.state = Stopped)
  | None -> check "shard exists after stop" false

let test_two_shards env =
  let config = config ~total_shards:2 "ready" in
  let manager =
    run_manager env config (fun manager events ->
        let clock = Eio.Stdenv.clock env in
        let ready = Hashtbl.create 2 in
        check_event "both shards ready"
          (wait_event clock events (function
            | Shard_ready { shard_id } when shard_id = 0 || shard_id = 1 ->
                Hashtbl.replace ready shard_id ();
                Hashtbl.length ready = 2
            | _ -> false));
        check_int "shard count" (List.length (shards manager)) 2;
        match broadcast manager (`Assoc [ ("ping", `Bool true) ]) with
        | Ok (_, 2) -> ()
        | Ok (_, count) -> check_int "two shard broadcast count" count 2
        | Error message ->
            check ("two shard broadcast failed: " ^ message) false)
  in
  check "two shard manager not failed" (not (is_failed manager))

let test_restart_and_terminal_failure env =
  let config = config "crash" in
  let manager =
    run_manager env config (fun manager events ->
        let clock = Eio.Stdenv.clock env in
        check_event "terminal failure event"
          (wait_event clock events (function
            | Shard_failed { shard_id = 0; _ } -> true
            | _ -> false));
        match shard manager 0 with
        | Some shard -> check_int "restart count" shard.restarts 2
        | None -> check "failed shard exists" false)
  in
  check "manager failure" (is_failed manager);
  check_some "failure reason" (failure manager);
  match shard manager 0 with
  | Some shard -> check "failed state" (shard.state = Failed)
  | None -> check "failed shard exists after stop" false

let test_output_redaction env =
  let token = "super-secret-token" in
  let config = config ~token "noisy" in
  let manager =
    run_manager env config (fun _ events ->
        let clock = Eio.Stdenv.clock env in
        let outputs = Hashtbl.create 2 in
        check_event "stdout and stderr forwarded"
          (wait_event clock events (function
            | Shard_output { shard_id = 0; stream; line }
              when String.contains line '<' ->
                Hashtbl.replace outputs stream line;
                Hashtbl.mem outputs Stdout && Hashtbl.mem outputs Stderr
            | _ -> false));
        (match Hashtbl.find_opt outputs Stdout with
        | Some line ->
            check_string "stdout redacted" line "worker token=<redacted>"
        | None -> check "stdout forwarded" false);
        match Hashtbl.find_opt outputs Stderr with
        | Some line ->
            check_string "stderr redacted" line "worker secret=<redacted>"
        | None -> check "stderr forwarded" false)
  in
  check "noisy manager not failed" (not (is_failed manager))

let test_stop_without_ready env =
  let manager =
    run_manager env (config "silent") (fun _ events ->
        let clock = Eio.Stdenv.clock env in
        check_event "worker started"
          (wait_event clock events (function
            | Shard_started { shard_id = 0; _ } -> true
            | _ -> false)))
  in
  check "silent manager not failed" (not (is_failed manager));
  match shard manager 0 with
  | Some shard -> check "silent stopped state" (shard.state = Stopped)
  | None -> check "silent shard exists" false

let test_output_read_failure env =
  let config = { (config "oversized") with max_restarts = 0 } in
  let manager =
    run_manager env config (fun _ events ->
        let clock = Eio.Stdenv.clock env in
        check_event "oversized output error"
          (wait_event clock events (function
            | Shard_error { shard_id = 0; message } ->
                contains message "stdout line exceeded"
            | _ -> false));
        check_event "oversized output failure"
          (wait_event clock events (function
            | Shard_failed { shard_id = 0; _ } -> true
            | _ -> false)))
  in
  check "oversized manager failed" (is_failed manager);
  match shard manager 0 with
  | Some shard -> check "oversized failed state" (shard.state = Failed)
  | None -> check "oversized shard exists" false

let () =
  test_configuration ();
  test_worker_construction ();
  test_backoff_policy ();
  test_ipc_framing ();
  check "fake worker exists" (Sys.file_exists worker_path);
  Eio_main.run @@ fun env ->
  test_ready_broadcast_stop env;
  test_two_shards env;
  test_restart_and_terminal_failure env;
  test_output_redaction env;
  test_stop_without_ready env;
  test_output_read_failure env;
  finish ()
