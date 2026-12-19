open Discord
open Test_util

let env_names =
  [
    "DISCORDML_REST_ENDPOINT";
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

let create_rest ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Rest.create ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout ~sw
    ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ~token:"test-token"
    ()

let check_float name actual expected =
  check name (Float.abs (actual -. expected) < 0.000001)

let test_defaults () =
  with_env [] @@ fun () ->
  let rest = create_rest () in
  check_string "default endpoint" (Rest.endpoint rest)
    "https://discord.com/api/v10";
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

let test_endpoint_override_and_normalization () =
  with_env [] @@ fun () ->
  let explicit =
    create_rest ~endpoint:"https://example.test/custom/api/v10" ()
  in
  check_string "explicit endpoint" (Rest.endpoint explicit)
    "https://example.test/custom/api/v10";
  let trailing =
    create_rest ~endpoint:"https://example.test/custom/api/v10///" ()
  in
  check_string "single trailing slash normalized" (Rest.endpoint trailing)
    "https://example.test/custom/api/v10";
  let root = create_rest ~endpoint:"http://localhost:8080/" () in
  check_string "root trailing slash normalized" (Rest.endpoint root)
    "http://localhost:8080";
  let http = create_rest ~endpoint:"http://127.0.0.1:9000/api/" () in
  check_string "http endpoint" (Rest.endpoint http) "http://127.0.0.1:9000/api"

let test_endpoint_env_precedence () =
  let env =
    [ ("DISCORDML_REST_ENDPOINT", "http://env.example:8080/api/v10/") ]
  in
  with_env env @@ fun () ->
  let from_env = create_rest () in
  check_string "endpoint from env" (Rest.endpoint from_env)
    "http://env.example:8080/api/v10";
  let explicit = create_rest ~endpoint:"https://explicit.example/api/v10/" () in
  check_string "explicit endpoint beats env" (Rest.endpoint explicit)
    "https://explicit.example/api/v10"

let check_invalid_endpoint name endpoint =
  match create_rest ~endpoint () with
  | _ -> check ("invalid endpoint rejected: " ^ name) false
  | exception Invalid_argument _ -> ()

let test_endpoint_rejection () =
  with_env [] @@ fun () ->
  List.iter
    (fun (name, endpoint) -> check_invalid_endpoint name endpoint)
    [
      ("empty", "");
      ("blank", "   ");
      ("relative", "discord.com/api/v10");
      ("unsupported scheme", "ftp://example.test/api");
      ("missing host", "http://");
      ("missing host with path", "https:///api/v10");
      ("protocol relative", "//example.test/api");
      ("query string", "https://example.test/api/v10?key=1");
      ("query string after slash", "https://example.test/api/v10/?key=1");
      ("empty query", "https://example.test/api/v10/?");
      ("fragment", "https://example.test/api/v10/#frag");
      ("empty fragment", "https://example.test/api/v10/#");
    ];
  with_env [ ("DISCORDML_REST_ENDPOINT", "ftp://example.test/api") ]
  @@ fun () ->
  check "invalid env endpoint rejected"
    (match create_rest () with
    | _ -> false
    | exception Invalid_argument _ -> true)

let test_uri_construction () =
  with_env [] @@ fun () ->
  let http = create_rest ~endpoint:"http://localhost:8080/api/" () in
  let http_uri = Uri.of_string (Rest.endpoint http ^ "/channels/1/messages") in
  check_string "http uri scheme" (Uri.scheme http_uri |> Option.get) "http";
  check_string "http uri host" (Uri.host http_uri |> Option.get) "localhost";
  check_int "http uri port" (Uri.port http_uri |> Option.get) 8080;
  check_string "http uri path" (Uri.path http_uri) "/api/channels/1/messages";
  let https = create_rest ~endpoint:"https://api.example.test/v10/" () in
  let https_uri = Uri.of_string (Rest.endpoint https ^ "/gateway/bot") in
  check_string "https uri scheme" (Uri.scheme https_uri |> Option.get) "https";
  check_string "https uri host"
    (Uri.host https_uri |> Option.get)
    "api.example.test";
  check_string "https uri path" (Uri.path https_uri) "/v10/gateway/bot"

let with_http_server ~response f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let listening =
    Eio.Net.listen ~sw ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listening with
    | `Tcp (_, port) -> port
    | _ -> failwith "unexpected listening address"
  in
  let requests = ref [] in
  Eio.Fiber.fork ~sw (fun () ->
      let connection, _ = Eio.Net.accept ~sw listening in
      Fun.protect
        ~finally:(fun () -> Eio.Flow.close connection)
        (fun () ->
          let reader = Eio.Buf_read.of_flow ~max_size:65536 connection in
          let request_line = Eio.Buf_read.line reader in
          let host = ref "" in
          let rec read_headers () =
            let line = Eio.Buf_read.line reader in
            if line = "" then ()
            else begin
              (match String.index_opt line ':' with
              | Some index
                when String.lowercase_ascii
                       (String.trim (String.sub line 0 index))
                     = "host" ->
                  host :=
                    String.trim
                      (String.sub line (index + 1)
                         (String.length line - index - 1))
              | _ -> ());
              read_headers ()
            end
          in
          read_headers ();
          requests := (request_line, !host) :: !requests;
          Eio.Flow.copy_string
            (Printf.sprintf
               "HTTP/1.1 200 OK\r\n\
                Content-Length: %d\r\n\
                Connection: close\r\n\
                Content-Type: application/json\r\n\
                \r\n\
                %s"
               (String.length response) response)
            connection));
  f ~net ~clock:(Eio.Stdenv.clock env)
    ~endpoint:(Printf.sprintf "http://127.0.0.1:%d/api/v10/" port)
    requests

let test_fake_server_round_trip () =
  with_env [] @@ fun () ->
  with_http_server ~response:"{}" @@ fun ~net ~clock ~endpoint requests ->
  Eio.Switch.run @@ fun sw ->
  let rest = Rest.create ~endpoint ~sw ~net ~clock ~token:"test-token" () in
  let status, body =
    Rest.request rest Rest.Get "/channels/1/messages?limit=1"
  in
  check_int "fake server status" status 200;
  check_string "fake server body" body "{}";
  let request_line, host =
    match !requests with
    | [ request ] -> request
    | _ -> failwith "unexpected fake server request count"
  in
  check_string "http request line" request_line
    "GET /api/v10/channels/1/messages?limit=1 HTTP/1.1";
  let uri = Uri.of_string endpoint in
  let expected_host =
    let host = Uri.host_with_default ~default:"localhost" uri in
    match Uri.port uri with
    | Some port -> Printf.sprintf "%s:%d" host port
    | None -> host
  in
  check_string "http request host" host expected_host

let test_fake_server_gateway_bot () =
  with_env [] @@ fun () ->
  let response =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("url", `String "wss://gateway.example.test");
           ("shards", `Int 2);
           ( "session_start_limit",
             `Assoc
               [
                 ("max_concurrency", `Int 3);
                 ("remaining", `Int 9);
                 ("reset_after", `Int 1000);
               ] );
         ])
  in
  with_http_server ~response @@ fun ~net ~clock ~endpoint requests ->
  Eio.Switch.run @@ fun sw ->
  let rest = Rest.create ~endpoint ~sw ~net ~clock ~token:"test-token" () in
  let info = Rest.gateway_bot rest in
  check_string "gateway bot url" info.Rest.url "wss://gateway.example.test";
  check_int "gateway bot shards" info.Rest.shards 2;
  check_int "gateway bot max concurrency" info.Rest.max_concurrency 3;
  check_int "gateway bot sessions remaining" info.Rest.sessions_remaining 9;
  check_float "gateway bot sessions reset" info.Rest.sessions_reset_after 1.;
  let request_line, _ =
    match !requests with
    | [ request ] -> request
    | _ -> failwith "unexpected fake server request count"
  in
  check_string "gateway bot request line" request_line
    "GET /api/v10/gateway/bot HTTP/1.1"

let () =
  test_defaults ();
  test_explicit_overrides ();
  test_env_fallback_precedence ();
  test_timeout_setter_and_override ();
  test_pooling_disabled ();
  test_endpoint_override_and_normalization ();
  test_endpoint_env_precedence ();
  test_endpoint_rejection ();
  test_uri_construction ();
  test_fake_server_round_trip ();
  test_fake_server_gateway_bot ();
  finish ()
