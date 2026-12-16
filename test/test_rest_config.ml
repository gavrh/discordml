open Discord
open Test_util

let env_names =
  [
    "DISCORDML_REST_TIMEOUT";
    "DISCORDML_REST_POOL";
    "DISCORDML_REST_MAX_CONNECTIONS";
    "DISCORDML_REST_IDLE_TIMEOUT";
  ]

let with_env values f =
  let saved = List.map (fun name -> (name, Sys.getenv_opt name)) env_names in
  List.iter (fun name -> Unix.putenv name "") env_names;
  List.iter (fun (name, value) -> Unix.putenv name value) values;
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun (name, value) -> Unix.putenv name (Option.value value ~default:""))
        saved)
    f

let create_rest ?timeout ?pooling ?max_connections ?idle_timeout () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Rest.create ?timeout ?pooling ?max_connections ?idle_timeout ~sw
    ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ~token:"test-token"
    ()

let check_float name actual expected =
  check name (Float.abs (actual -. expected) < 0.000001)

let test_defaults () =
  with_env [] @@ fun () ->
  let rest = create_rest () in
  check_float "default timeout" (Rest.timeout rest) 30.;
  check_bool "default pooling" (Rest.pooling rest) true;
  check_int "default max connections" (Rest.max_connections rest) 2;
  check_float "default idle timeout" (Rest.idle_timeout rest) 30.

let test_explicit_overrides () =
  with_env [] @@ fun () ->
  let rest =
    create_rest ~timeout:7.5 ~pooling:false ~max_connections:5
      ~idle_timeout:12.5 ()
  in
  check_float "explicit timeout" (Rest.timeout rest) 7.5;
  check_bool "explicit pooling" (Rest.pooling rest) false;
  check_int "explicit max connections" (Rest.max_connections rest) 5;
  check_float "explicit idle timeout" (Rest.idle_timeout rest) 12.5

let test_env_fallback_precedence () =
  let env =
    [
      ("DISCORDML_REST_TIMEOUT", "11.5");
      ("DISCORDML_REST_POOL", "off");
      ("DISCORDML_REST_MAX_CONNECTIONS", "9");
      ("DISCORDML_REST_IDLE_TIMEOUT", "22.5");
    ]
  in
  with_env env @@ fun () ->
  let from_env = create_rest () in
  check_float "env timeout" (Rest.timeout from_env) 11.5;
  check_bool "env pooling" (Rest.pooling from_env) false;
  check_int "env max connections" (Rest.max_connections from_env) 9;
  check_float "env idle timeout" (Rest.idle_timeout from_env) 22.5;
  let explicit =
    create_rest ~timeout:3.5 ~pooling:true ~max_connections:4 ~idle_timeout:8.5
      ()
  in
  check_float "explicit timeout beats env" (Rest.timeout explicit) 3.5;
  check_bool "explicit pooling beats env" (Rest.pooling explicit) true;
  check_int "explicit max connections beats env"
    (Rest.max_connections explicit)
    4;
  check_float "explicit idle timeout beats env" (Rest.idle_timeout explicit) 8.5;
  with_env
    [
      ("DISCORDML_REST_TIMEOUT", "invalid");
      ("DISCORDML_REST_POOL", "0");
      ("DISCORDML_REST_MAX_CONNECTIONS", "0");
      ("DISCORDML_REST_IDLE_TIMEOUT", "-1");
    ]
  @@ fun () ->
  let invalid = create_rest () in
  check_float "invalid env timeout falls back" (Rest.timeout invalid) 30.;
  check_bool "env pool disabled" (Rest.pooling invalid) false;
  check_int "invalid env max connections falls back"
    (Rest.max_connections invalid)
    2;
  check_float "invalid env idle timeout falls back"
    (Rest.idle_timeout invalid)
    30.

let test_timeout_setter_and_override () =
  Eio_mock.Backend.run_full @@ fun env ->
  let net = Eio_mock.Net.make "net" in
  let block_lookup () =
    Eio_mock.Net.on_getaddrinfo net
      [ `Run (fun () -> (Eio.Fiber.await_cancel () : Eio.Net.Sockaddr.t list)) ]
  in
  Eio.Switch.run @@ fun sw ->
  let rest =
    Rest.create ~sw ~net ~clock:env#clock ~token:"test-token" ~timeout:30. ()
  in
  let elapsed thunk =
    let started = Eio.Time.now env#clock in
    let result = thunk () in
    let duration = Eio.Time.now env#clock -. started in
    (result, duration)
  in
  block_lookup ();
  let result, duration =
    elapsed (fun () ->
        Rest.request_result rest ~timeout:7.5 Rest.Get "/channels/1/messages")
  in
  check "per-request timeout error"
    (match result with Error (Rest.Timeout _) -> true | _ -> false);
  check_float "per-request timeout duration" duration 7.5;
  check_float "per-request timeout leaves config" (Rest.timeout rest) 30.;
  Rest.set_timeout rest 4.0;
  check_float "timeout setter getter" (Rest.timeout rest) 4.0;
  block_lookup ();
  let result, duration =
    elapsed (fun () -> Rest.request_result rest Rest.Get "/channels/1/messages")
  in
  check "setter timeout error"
    (match result with Error (Rest.Timeout _) -> true | _ -> false);
  check_float "setter timeout duration" duration 4.0;
  block_lookup ();
  let result, duration =
    elapsed (fun () ->
        Rest.request_result rest ~timeout:6.0 Rest.Get "/channels/1/messages")
  in
  check "setter overridden per request"
    (match result with Error (Rest.Timeout _) -> true | _ -> false);
  check_float "per-request overrides setter duration" duration 6.0

let test_pooling_disabled () =
  with_env [ ("DISCORDML_REST_POOL", "0") ] @@ fun () ->
  let from_env = create_rest () in
  check_bool "pooling disabled from env" (Rest.pooling from_env) false;
  let explicit = create_rest ~pooling:false () in
  check_bool "pooling disabled explicit" (Rest.pooling explicit) false;
  let enabled = create_rest ~pooling:true () in
  check_bool "pooling enabled explicit" (Rest.pooling enabled) true

let () =
  test_defaults ();
  test_explicit_overrides ();
  test_env_fallback_precedence ();
  test_timeout_setter_and_override ();
  test_pooling_disabled ();
  finish ()
