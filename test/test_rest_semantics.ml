open Discord
open Test_util

let check_error name (expected : Rest.error) (result : ('a, Rest.error) result)
    =
  match result with
  | Ok _ -> check (name ^ ": expected error") false
  | Error actual -> check name (actual = expected)

let check_raises name (matches : exn -> bool) (thunk : unit -> 'a) : unit =
  match try Ok (thunk ()) with exn -> Error exn with
  | Ok _ -> check name false
  | Error exn -> check name (matches exn)

let test_route_key () =
  check_string "route channel messages"
    (Rest.route_key Rest.Get "/channels/123/messages/456")
    "GET /channels/123/messages/:id";
  check_string "route query stripped"
    (Rest.route_key Rest.Get "/channels/123/messages?limit=10&after=5")
    "GET /channels/123/messages";
  check_string "route pagination query stripped"
    (Rest.route_key Rest.Get
       "/channels/123/messages?before=1&after=2&around=3&limit=4")
    "GET /channels/123/messages";
  check_string "route guild roles"
    (Rest.route_key Rest.Patch "/guilds/42/roles/99")
    "PATCH /guilds/42/roles/:id";
  check_string "route interaction token"
    (Rest.route_key Rest.Post "/interactions/123/token/callback")
    "POST /interactions/123/:token/callback";
  check_string "route webhook token"
    (Rest.route_key Rest.Get "/webhooks/1/token/messages/2")
    "GET /webhooks/1/:token/messages/:id"

let test_catch_only_rest_error () =
  let http_error =
    Rest.Http
      {
        status = 413;
        method_ = "POST";
        path = "/channels/1/messages";
        headers = [ ("x-ratelimit-bucket", "b") ];
        body = "payload too large";
      }
  in
  check_error "catch http" http_error
    (Rest.catch (fun () -> raise (Rest.Error http_error)));
  let rate_limited =
    Rest.Rate_limited { retry_after = 1.5; global = false; scope = Some "user" }
  in
  check_error "catch rate limited" rate_limited
    (Rest.catch (fun () -> raise (Rest.Error rate_limited)));
  let timeout = Rest.Timeout { method_ = "GET"; path = "/users/1" } in
  check_error "catch timeout" timeout
    (Rest.catch (fun () -> raise (Rest.Error timeout)));
  let network =
    Rest.Network { method_ = "GET"; path = "/users/1"; message = "refused" }
  in
  check_error "catch network" network
    (Rest.catch (fun () -> raise (Rest.Error network)));
  check_int "catch ok" (Rest.catch (fun () -> 42) |> Result.get_ok) 42;
  check_raises "catch failure propagated"
    (function Failure _ -> true | _ -> false)
    (fun () -> Rest.catch (fun () -> failwith "boom"));
  check_raises "catch stack overflow propagated"
    (function Stack_overflow -> true | _ -> false)
    (fun () -> Rest.catch (fun () -> raise Stack_overflow));
  check_raises "catch assertion propagated"
    (function Assert_failure _ -> true | _ -> false)
    (fun () -> Rest.catch (fun () -> assert false));
  check_raises "catch cancelled propagated"
    (function Eio.Cancel.Cancelled _ -> true | _ -> false)
    (fun () ->
      Rest.catch (fun () -> raise (Eio.Cancel.Cancelled (Failure "cancelled"))))

let with_rest (f : Rest.t -> unit) : unit =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let rest =
    Rest.create ~sw ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env)
      ~token:"test-token" ()
  in
  f rest

let test_rate_limit_introspection () =
  with_rest @@ fun rest ->
  check_bool "unknown wait"
    (Rest.wait_time rest Rest.Get "/channels/1/messages" = 0.0)
    true;
  let snapshot = Rest.rate_limit rest Rest.Get "/channels/1/messages" in
  check "snapshot remaining unknown" (snapshot.Rest.remaining = None);
  check "snapshot reset unknown" (snapshot.Rest.reset = None);
  check "snapshot wait unknown" (snapshot.Rest.wait = 0.0);
  check_bool "snapshot global unknown" snapshot.Rest.global false;
  Rest.set_timeout rest 5.0;
  check "timeout override" (Rest.timeout rest = 5.0);
  Rest.set_observer rest (Some (fun _ -> ()));
  Rest.set_observer rest None

let () =
  test_route_key ();
  test_catch_only_rest_error ();
  test_rate_limit_introspection ();
  finish ()
