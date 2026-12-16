open Test_util

let live_token () = Sys.getenv_opt "DISCORD_TOKEN"

let test_gateway_bot token =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let rest = Discord.Rest.create ~sw ~net ~clock ~token () in
  let info = Discord.Rest.gateway_bot rest in
  check_that (info.Discord.Rest.url <> "");
  check_that (info.Discord.Rest.shards > 0);
  check_that (info.Discord.Rest.max_concurrency >= 1)

let () =
  match live_token () with
  | None -> print_endline "live tests skipped: DISCORD_TOKEN is not set"
  | Some token ->
      test_gateway_bot token;
      finish ()
