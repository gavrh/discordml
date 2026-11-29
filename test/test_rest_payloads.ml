open Discord
open Test_util

let query_param url key =
  Uri.of_string url |> fun uri -> Uri.get_query_param uri key

let test_authorization_url () =
  let url =
    Oauth2.authorization_url ~client_id:"123" ~scopes:[ "identify"; "guilds" ]
      ~redirect_uri:"https://example.com/callback" ()
  in
  check_that (String.length url > 0);
  check_string "authorization base"
    (Uri.of_string url |> Uri.scheme |> Option.get)
    "https";
  check_string "authorization host"
    (Uri.of_string url |> Uri.host |> Option.get)
    "discord.com";
  check_string_opt "authorization response_type"
    (query_param url "response_type")
    (Some "code");
  check_string_opt "authorization client_id"
    (query_param url "client_id")
    (Some "123");
  check_string_opt "authorization scopes" (query_param url "scope")
    (Some "identify guilds");
  check_string_opt "authorization redirect"
    (query_param url "redirect_uri")
    (Some "https://example.com/callback");
  check_none "authorization permissions omitted" (query_param url "permissions");
  check_none "authorization guild omitted" (query_param url "guild_id");
  check_none "authorization disable_guild_select omitted"
    (query_param url "disable_guild_select")

let test_authorization_url_options () =
  let url =
    Oauth2.authorization_url ~client_id:"123" ~scopes:[]
      ~redirect_uri:"https://example.com/callback" ~permissions:8 ~guild_id:"g1"
      ~disable_guild_select:true ()
  in
  check_string_opt "authorization permissions"
    (query_param url "permissions")
    (Some "8");
  check_string_opt "authorization guild_id"
    (query_param url "guild_id")
    (Some "g1");
  check_string_opt "authorization disable_guild_select"
    (query_param url "disable_guild_select")
    (Some "true");
  check_string_opt "authorization empty scope" (query_param url "scope")
    (Some "");
  let disabled =
    Oauth2.authorization_url ~client_id:"1" ~scopes:[ "identify" ]
      ~redirect_uri:"https://example.com" ~disable_guild_select:false ()
  in
  check_string_opt "authorization disable_guild_select false"
    (query_param disabled "disable_guild_select")
    (Some "false");
  let special =
    Oauth2.authorization_url ~client_id:"1" ~scopes:[ "identify" ]
      ~redirect_uri:"https://example.com/a?b=c&d=e" ()
  in
  check_string_opt "authorization encoded redirect"
    (query_param special "redirect_uri")
    (Some "https://example.com/a?b=c&d=e")

let test_widget_image_url () =
  let url = Widget.image_url ~guild_id:"123" () in
  check_string "widget image url" url
    "https://discord.com/api/guilds/123/widget.png";
  check_none "widget image style omitted" (query_param url "style");
  let styled = Widget.image_url ~guild_id:"123" ~style:"banner2" () in
  check_string_opt "widget image style"
    (query_param styled "style")
    (Some "banner2")

let test_token_decoding () =
  let token =
    json
      {|{"access_token":"access","refresh_token":"refresh","expires_in":3600,"scope":"identify guilds","token_type":"Bearer","ignored":true}|}
    |> Oauth2.of_yojson |> ok "oauth token"
  in
  check_string "access token" (Oauth2.access_token token) "access";
  check_string_opt "refresh token" (Oauth2.refresh_token token) (Some "refresh");
  check_int "expires in" (Oauth2.expires_in token) 3600;
  check_list "scopes" (Oauth2.scopes token) [ "identify"; "guilds" ];
  check_string "token type" (Oauth2.token_type token) "Bearer";
  let minimal =
    json {|{"access_token":"a","token_type":"Bearer"}|}
    |> Oauth2.of_yojson |> ok "minimal token"
  in
  check_none "minimal refresh" (Oauth2.refresh_token minimal);
  check_int "minimal expires" (Oauth2.expires_in minimal) 0;
  check_list "minimal scopes" (Oauth2.scopes minimal) [];
  let spaced =
    json
      {|{"access_token":"a","token_type":"Bearer","scope":"  identify   guilds  "}|}
    |> Oauth2.of_yojson |> ok "spaced token"
  in
  check_list "spaced scopes" (Oauth2.scopes spaced) [ "identify"; "guilds" ];
  is_error "token without access"
    (Oauth2.of_yojson (json {|{"token_type":"Bearer"}|}))
  |> ignore;
  is_error "token without type"
    (Oauth2.of_yojson (json {|{"access_token":"a"}|}))
  |> ignore

let () =
  test_authorization_url ();
  test_authorization_url_options ();
  test_widget_image_url ();
  test_token_decoding ();
  finish ()
