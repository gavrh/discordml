open Discord
open Test_util

let test_client_application_accessor () =
  let client = Client.create 0 in
  check_none "application before ready" (Client.application client)

let test_application_self_parsing () =
  let application =
    json
      {|{"id":"app","name":"Bot App","bot":{"id":"bot","username":"bot","bot":true},"owner":{"id":"owner","username":"owner"},"verify_key":"key"}|}
    |> Application.of_yojson |> ok "application"
  in
  check_string "application id" (Application.id application) "app";
  check_string "application name" (Application.name application) "Bot App";
  check_string "application bot"
    (Application.bot application |> Option.get |> User.id)
    "bot";
  check_string "application owner"
    (Application.owner application |> Option.get |> User.id)
    "owner";
  check_string "application verify key"
    (Application.verify_key application)
    "key";
  let self =
    json
      {|{"id":"bot","username":"bot","global_name":"Bot","discriminator":"0","avatar":null,"bot":true}|}
    |> User.of_yojson |> ok "self user"
  in
  check_string "self id" (User.id self) "bot";
  check_string "self username" (User.username self) "bot";
  check_string_opt "self global name" (User.global_name self) (Some "Bot");
  check_none "self avatar" (User.avatar self);
  check_bool "self bot" (User.bot self) true

let () =
  test_client_application_accessor ();
  test_application_self_parsing ();
  finish ()
