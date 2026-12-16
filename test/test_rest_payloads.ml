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

let test_upload_payload () =
  let upload =
    Attachment.Upload.create ~description:"desc" ~spoiler:true ~flags:4
      ~content_type:"text/plain" ~name:"f.txt" "hello"
  in
  let encoded = Attachment.Upload.to_yojson ~id:"0" upload in
  let open Yojson.Safe.Util in
  check_string_opt "upload payload id"
    (encoded |> member "id" |> to_string_option)
    (Some "0");
  check_string_opt "upload payload filename"
    (encoded |> member "filename" |> to_string_option)
    (Some "f.txt");
  check_string_opt "upload payload description"
    (encoded |> member "description" |> to_string_option)
    (Some "desc");
  check_int_opt "upload payload spoiler flags"
    (encoded |> member "flags" |> to_int_option)
    (Some 12)

let contains text part =
  let text_length = String.length text in
  let part_length = String.length part in
  let rec loop index =
    if index + part_length > text_length then false
    else if String.sub text index part_length = part then true
    else loop (index + 1)
  in
  loop 0

let write_file path content =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel content)

let test_upload_sources () =
  let path = Filename.temp_file "discordml-attachment" ".bin" in
  let path_bytes = "path\000bytes\nline" in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () ->
      write_file path path_bytes;
      let upload =
        Attachment.Upload.of_path ~content_type:"application/octet-stream"
          ~description:"path upload" ~spoiler:true ~flags:4 ~name:"file.bin"
          path
      in
      check_string "path upload content"
        (Attachment.Upload.content upload)
        path_bytes;
      check_string "path upload name" (Attachment.Upload.name upload) "file.bin";
      check_string_opt "path upload content type"
        (Attachment.Upload.content_type upload)
        (Some "application/octet-stream");
      check_string_opt "path upload description"
        (Attachment.Upload.description upload)
        (Some "path upload");
      check_bool "path upload spoiler" (Attachment.Upload.spoiler upload) true;
      check_int_opt "path upload flags"
        (Attachment.Upload.flags upload)
        (Some 4));
  let missing_path = Filename.temp_file "discordml-missing" ".bin" in
  Sys.remove missing_path;
  let missing_message =
    try
      ignore (Attachment.Upload.of_path ~name:"missing.bin" missing_path);
      None
    with
    | Failure message -> Some message
    | _ -> None
  in
  (match missing_message with
  | Some message ->
      check "missing path error names path" (contains message missing_path)
  | None -> check "missing path raises Failure" false);
  let buffer = Buffer.create 16 in
  Buffer.add_string buffer "before";
  let buffer_upload =
    Attachment.Upload.of_buffer ~content_type:"text/plain"
      ~description:"buffer upload" ~spoiler:false ~flags:2 ~name:"buffer.txt"
      buffer
  in
  Buffer.clear buffer;
  Buffer.add_string buffer "after";
  check_string "buffer upload snapshot"
    (Attachment.Upload.content buffer_upload)
    "before";
  check_string "buffer upload name"
    (Attachment.Upload.name buffer_upload)
    "buffer.txt";
  check_string_opt "buffer upload content type"
    (Attachment.Upload.content_type buffer_upload)
    (Some "text/plain");
  check_string_opt "buffer upload description"
    (Attachment.Upload.description buffer_upload)
    (Some "buffer upload");
  check_bool "buffer upload spoiler"
    (Attachment.Upload.spoiler buffer_upload)
    false;
  check_int_opt "buffer upload flags"
    (Attachment.Upload.flags buffer_upload)
    (Some 2);
  let cstruct_bytes = "cstruct\000bytes" in
  let cstruct_upload =
    Attachment.Upload.of_cstruct ~content_type:"application/octet-stream"
      ~description:"cstruct upload" ~spoiler:true ~flags:8 ~name:"data.bin"
      (Cstruct.of_string cstruct_bytes)
  in
  check_string "cstruct upload content"
    (Attachment.Upload.content cstruct_upload)
    cstruct_bytes;
  check_string "cstruct upload name"
    (Attachment.Upload.name cstruct_upload)
    "data.bin";
  check_string_opt "cstruct upload content type"
    (Attachment.Upload.content_type cstruct_upload)
    (Some "application/octet-stream");
  check_string_opt "cstruct upload description"
    (Attachment.Upload.description cstruct_upload)
    (Some "cstruct upload");
  check_bool "cstruct upload spoiler"
    (Attachment.Upload.spoiler cstruct_upload)
    true;
  check_int_opt "cstruct upload flags"
    (Attachment.Upload.flags cstruct_upload)
    (Some 8)

let test_upload_multipart_inputs () =
  let buffer = Buffer.create 16 in
  Buffer.add_string buffer "buffer content";
  let uploads =
    [
      Attachment.Upload.create ~content_type:"text/plain" ~description:"first"
        ~spoiler:false ~flags:1 ~name:"a.txt" "alpha";
      Attachment.Upload.of_buffer ~content_type:"text/plain"
        ~description:"second" ~spoiler:true ~flags:2 ~name:"b.txt" buffer;
      Attachment.Upload.of_cstruct ~content_type:"application/octet-stream"
        ~description:"third" ~spoiler:false ~flags:4 ~name:"c.bin"
        (Cstruct.of_string "gamma");
    ]
  in
  let expected_names = [ "a.txt"; "b.txt"; "c.bin" ] in
  let expected_contents = [ "alpha"; "buffer content"; "gamma" ] in
  let expected_descriptions = [ "first"; "second"; "third" ] in
  let expected_flags = [ 1; 10; 4 ] in
  check_int "multipart upload count" (List.length uploads) 3;
  List.iteri
    (fun i upload ->
      let open Yojson.Safe.Util in
      check_string "multipart upload name"
        (Attachment.Upload.name upload)
        (List.nth expected_names i);
      check_string "multipart upload content"
        (Attachment.Upload.content upload)
        (List.nth expected_contents i);
      let encoded = Attachment.Upload.to_yojson ~id:(string_of_int i) upload in
      check_string "multipart payload id"
        (encoded |> member "id" |> to_string)
        (string_of_int i);
      check_string "multipart payload filename"
        (encoded |> member "filename" |> to_string)
        (List.nth expected_names i);
      check_string "multipart payload description"
        (encoded |> member "description" |> to_string)
        (List.nth expected_descriptions i);
      check_int "multipart payload flags"
        (encoded |> member "flags" |> to_int)
        (List.nth expected_flags i))
    uploads

let test_component_payload () =
  let message = load "message.json" |> Message.of_yojson |> ok "component" in
  let component = List.hd (Message.components message) in
  let encoded = Component.to_yojson component in
  let open Yojson.Safe.Util in
  check_int "component payload type" (encoded |> member "type" |> to_int) 1;
  let children = encoded |> member "components" |> to_list in
  check_int "component payload child count" (List.length children) 1;
  let button = List.hd children in
  check_int "component payload button type"
    (button |> member "type" |> to_int)
    2;
  check_int "component payload button style"
    (button |> member "style" |> to_int)
    1;
  check_string "component payload button label"
    (button |> member "label" |> to_string)
    "Click";
  check_string "component payload button custom_id"
    (button |> member "custom_id" |> to_string)
    "btn";
  check_bool "component payload button disabled"
    (button |> member "disabled" |> to_bool)
    false

let field name json = Yojson.Safe.Util.member name json

let has_field name json =
  match json with `Assoc fields -> List.mem_assoc name fields | _ -> false

let test_guild_edit_payload () =
  let payload =
    Guild.edit_payload ~name:"guild" ~verification_level:2
      ~default_message_notifications:1 ~explicit_content_filter:2
      ~afk_channel_id:None ~afk_timeout:300 ~icon:None ~system_channel_flags:4
      ~preferred_locale:"en-US" ~features:[ "COMMUNITY"; "NEWS" ]
      ~description:(Some "desc") ~premium_progress_bar_enabled:true
      ~safety_alerts_channel_id:(Some "s") ()
  in
  check_string "guild edit name"
    (field "name" payload |> Yojson.Safe.Util.to_string)
    "guild";
  check_int "guild edit verification"
    (field "verification_level" payload |> Yojson.Safe.Util.to_int)
    2;
  check_int "guild edit notifications"
    (field "default_message_notifications" payload |> Yojson.Safe.Util.to_int)
    1;
  check_int "guild edit content filter"
    (field "explicit_content_filter" payload |> Yojson.Safe.Util.to_int)
    2;
  check "guild edit afk null" (field "afk_channel_id" payload = `Null);
  check "guild edit icon null" (field "icon" payload = `Null);
  check_int "guild edit system flags"
    (field "system_channel_flags" payload |> Yojson.Safe.Util.to_int)
    4;
  check_string "guild edit locale"
    (field "preferred_locale" payload |> Yojson.Safe.Util.to_string)
    "en-US";
  check_list "guild edit features"
    (field "features" payload |> Yojson.Safe.Util.to_list)
    [ `String "COMMUNITY"; `String "NEWS" ];
  check_string "guild edit description"
    (field "description" payload |> Yojson.Safe.Util.to_string)
    "desc";
  check_bool "guild edit premium"
    (field "premium_progress_bar_enabled" payload |> Yojson.Safe.Util.to_bool)
    true;
  check_string "guild edit safety channel"
    (field "safety_alerts_channel_id" payload |> Yojson.Safe.Util.to_string)
    "s";
  let empty = Guild.edit_payload () in
  check "guild edit empty" (not (has_field "name" empty));
  check "guild edit empty afk" (not (has_field "afk_channel_id" empty))

let test_channel_payloads () =
  let overwrite =
    json {|{"id":"o","type":0,"allow":"1024","deny":"0"}|}
    |> Channel.Overwrite.of_yojson |> ok "overwrite"
  in
  let emoji =
    json {|{"id":"e","name":"wave"}|} |> Emoji.of_yojson |> ok "emoji"
  in
  let payload =
    Channel.create_payload ~name:"general" ~type_:0 ~topic:"chat" ~nsfw:true
      ~parent_id:"cat" ~position:2 ~rate_limit_per_user:10
      ~permission_overwrites:[ overwrite ] ~default_reaction_emoji:emoji ()
  in
  check_string "channel create name"
    (field "name" payload |> Yojson.Safe.Util.to_string)
    "general";
  check_int "channel create type"
    (field "type" payload |> Yojson.Safe.Util.to_int)
    0;
  check_string "channel create topic"
    (field "topic" payload |> Yojson.Safe.Util.to_string)
    "chat";
  check_bool "channel create nsfw"
    (field "nsfw" payload |> Yojson.Safe.Util.to_bool)
    true;
  check_string "channel create parent"
    (field "parent_id" payload |> Yojson.Safe.Util.to_string)
    "cat";
  check_int "channel create position"
    (field "position" payload |> Yojson.Safe.Util.to_int)
    2;
  check_int "channel create slowmode"
    (field "rate_limit_per_user" payload |> Yojson.Safe.Util.to_int)
    10;
  let encoded_overwrite =
    field "permission_overwrites" payload |> Yojson.Safe.Util.to_list |> List.hd
  in
  check_string "channel overwrite allow"
    (field "allow" encoded_overwrite |> Yojson.Safe.Util.to_string)
    "1024";
  check_string "channel reaction emoji"
    (field "default_reaction_emoji" payload
    |> field "emoji_id" |> Yojson.Safe.Util.to_string)
    "e";
  let minimal = Channel.create_payload ~name:"minimal" () in
  check "channel create minimal topic" (not (has_field "topic" minimal));
  check "channel create minimal nsfw" (not (has_field "nsfw" minimal));
  let edit =
    Channel.edit_payload ~name:"renamed" ~nsfw:false ~rate_limit_per_user:10
      ~archived:true ~applied_tags:[ "a"; "b" ] ()
  in
  check_string "channel edit name"
    (field "name" edit |> Yojson.Safe.Util.to_string)
    "renamed";
  check_bool "channel edit nsfw"
    (field "nsfw" edit |> Yojson.Safe.Util.to_bool)
    false;
  check_int "channel edit slowmode"
    (field "rate_limit_per_user" edit |> Yojson.Safe.Util.to_int)
    10;
  check_bool "channel edit archived"
    (field "archived" edit |> Yojson.Safe.Util.to_bool)
    true;
  check_list "channel edit tags"
    (field "applied_tags" edit |> Yojson.Safe.Util.to_list)
    [ `String "a"; `String "b" ];
  let positions =
    Channel.positions_payload
      [
        {
          Channel.update_channel_id = "c1";
          update_position = 3;
          update_lock_permissions = Some true;
          update_parent_id = Some "p";
        };
        {
          Channel.update_channel_id = "c2";
          update_position = 0;
          update_lock_permissions = None;
          update_parent_id = None;
        };
      ]
  in
  let updates = Yojson.Safe.Util.to_list positions in
  let first = List.hd updates in
  check_string "channel position id"
    (field "id" first |> Yojson.Safe.Util.to_string)
    "c1";
  check_int "channel position"
    (field "position" first |> Yojson.Safe.Util.to_int)
    3;
  check_bool "channel position lock"
    (field "lock_permissions" first |> Yojson.Safe.Util.to_bool)
    true;
  check_string "channel position parent"
    (field "parent_id" first |> Yojson.Safe.Util.to_string)
    "p";
  let second = List.nth updates 1 in
  check "channel position lock omitted"
    (not (has_field "lock_permissions" second));
  check "channel position parent omitted" (not (has_field "parent_id" second))

let test_role_payloads () =
  let permissions =
    Int64.logor Permission.view_channel Permission.manage_roles
  in
  let payload =
    Role.create_payload ~name:"Mods" ~permissions ~color:0x00ff00 ~hoist:true
      ~mentionable:true ~icon:(Some "data:image/png;base64,abc")
      ~unicode_emoji:None ()
  in
  check_string "role create name"
    (field "name" payload |> Yojson.Safe.Util.to_string)
    "Mods";
  check_string "role create permissions"
    (field "permissions" payload |> Yojson.Safe.Util.to_string)
    (Int64.to_string permissions);
  check_int "role create color"
    (field "color" payload |> Yojson.Safe.Util.to_int)
    0x00ff00;
  check_bool "role create hoist"
    (field "hoist" payload |> Yojson.Safe.Util.to_bool)
    true;
  check_bool "role create mentionable"
    (field "mentionable" payload |> Yojson.Safe.Util.to_bool)
    true;
  check_string "role create icon"
    (field "icon" payload |> Yojson.Safe.Util.to_string)
    "data:image/png;base64,abc";
  check "role create unicode null" (field "unicode_emoji" payload = `Null);
  let edit =
    Role.edit_payload ~name:"Renamed" ~permissions:Permission.administrator ()
  in
  check_string "role edit name"
    (field "name" edit |> Yojson.Safe.Util.to_string)
    "Renamed";
  check_string "role edit permissions"
    (field "permissions" edit |> Yojson.Safe.Util.to_string)
    (Int64.to_string Permission.administrator);
  let positions =
    Role.positions_payload [ ("r1", 1); ("r2", 2) ] |> Yojson.Safe.Util.to_list
  in
  let first = List.hd positions in
  check_string "role position id"
    (field "id" first |> Yojson.Safe.Util.to_string)
    "r1";
  check_int "role position"
    (field "position" first |> Yojson.Safe.Util.to_int)
    1

let test_member_payloads () =
  let add =
    Member.add_payload ~access_token:"token" ~nick:"nick" ~roles:[ "r1"; "r2" ]
      ~mute:true ~deaf:false ()
  in
  check_string "member add token"
    (field "access_token" add |> Yojson.Safe.Util.to_string)
    "token";
  check_string "member add nick"
    (field "nick" add |> Yojson.Safe.Util.to_string)
    "nick";
  check_list "member add roles"
    (field "roles" add |> Yojson.Safe.Util.to_list)
    [ `String "r1"; `String "r2" ];
  check_bool "member add mute"
    (field "mute" add |> Yojson.Safe.Util.to_bool)
    true;
  check_bool "member add deaf"
    (field "deaf" add |> Yojson.Safe.Util.to_bool)
    false;
  let edit =
    Member.edit_payload ~nick:None ~roles:[ "r1" ] ~channel_id:(Some "c")
      ~communication_disabled_until:(Some "2026-01-01T00:00:00Z") ()
  in
  check "member edit nick null" (field "nick" edit = `Null);
  check_list "member edit roles"
    (field "roles" edit |> Yojson.Safe.Util.to_list)
    [ `String "r1" ];
  check_string "member edit channel"
    (field "channel_id" edit |> Yojson.Safe.Util.to_string)
    "c";
  check_string "member edit timeout"
    (field "communication_disabled_until" edit |> Yojson.Safe.Util.to_string)
    "2026-01-01T00:00:00Z";
  let nick = Member.edit_payload ~nick:(Some "new") () in
  check_string "member edit nick"
    (field "nick" nick |> Yojson.Safe.Util.to_string)
    "new";
  let empty = Member.edit_payload () in
  check "member edit empty nick" (not (has_field "nick" empty))

let test_ban_payloads () =
  let create = Guild_ban.create_payload ~delete_message_seconds:3600 () in
  check_int "ban create delete seconds"
    (field "delete_message_seconds" create |> Yojson.Safe.Util.to_int)
    3600;
  let empty = Guild_ban.create_payload () in
  check "ban create empty" (not (has_field "delete_message_seconds" empty));
  let bulk =
    Guild_ban.bulk_payload ~user_ids:[ "u1"; "u2" ] ~delete_message_seconds:0 ()
  in
  check_list "bulk ban users"
    (field "user_ids" bulk |> Yojson.Safe.Util.to_list)
    [ `String "u1"; `String "u2" ];
  check_int "bulk ban delete seconds"
    (field "delete_message_seconds" bulk |> Yojson.Safe.Util.to_int)
    0;
  let result =
    json {|{"banned_users":["u1"],"failed_users":["u2"]}|}
    |> Guild_ban.bulk_ban_result_of_yojson |> ok "bulk ban result"
  in
  check_list "bulk ban banned" (Guild_ban.banned_users result) [ "u1" ];
  check_list "bulk ban failed" (Guild_ban.failed_users result) [ "u2" ]

let test_voice_state_payloads () =
  let edit =
    Voice_state.edit_payload ~channel_id:(Some "v") ~suppress:true ()
  in
  check_string "voice edit channel"
    (field "channel_id" edit |> Yojson.Safe.Util.to_string)
    "v";
  check_bool "voice edit suppress"
    (field "suppress" edit |> Yojson.Safe.Util.to_bool)
    true;
  let disconnect = Voice_state.edit_payload ~channel_id:None () in
  check "voice edit disconnect" (field "channel_id" disconnect = `Null);
  check "voice edit suppress omitted" (not (has_field "suppress" disconnect))

let () =
  test_authorization_url ();
  test_authorization_url_options ();
  test_widget_image_url ();
  test_token_decoding ();
  test_upload_payload ();
  test_upload_sources ();
  test_upload_multipart_inputs ();
  test_component_payload ();
  test_guild_edit_payload ();
  test_channel_payloads ();
  test_role_payloads ();
  test_member_payloads ();
  test_ban_payloads ();
  test_voice_state_payloads ();
  finish ()
