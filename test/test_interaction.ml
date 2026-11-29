open Discord
open Test_util

let resolved_of data =
  match Interaction.Command_data.resolved data with
  | Some resolved -> resolved
  | None ->
      check "command resolved data" false;
      failwith "missing resolved data"

let test_command_interaction () =
  let interaction =
    load "interaction_command.json"
    |> Interaction.of_yojson |> ok "command interaction"
  in
  check_string "interaction id" (Interaction.id interaction) "i1";
  check_string "interaction application_id"
    (Interaction.application_id interaction)
    "app1";
  check_that (Interaction.type_ interaction = Interaction.Application_command);
  check_string "interaction token"
    (Interaction.token interaction)
    "fake-interaction-token";
  check_int "interaction version" (Interaction.version interaction) 1;
  check_string_opt "interaction guild_id"
    (Interaction.guild_id interaction)
    (Some "g1");
  check_string_opt "interaction channel_id"
    (Interaction.channel_id interaction)
    (Some "c1");
  check_some "interaction channel" (Interaction.channel interaction);
  check_string_opt "interaction channel name"
    (Option.bind (Interaction.channel interaction) Channel.name)
    (Some "general");
  check_some "interaction member" (Interaction.member interaction);
  check_int64 "interaction app_permissions"
    (Option.get (Interaction.app_permissions interaction))
    2048L;
  check_string_opt "interaction locale"
    (Interaction.locale interaction)
    (Some "en-US");
  check_string_opt "interaction guild_locale"
    (Interaction.guild_locale interaction)
    (Some "en-GB");
  match Interaction.data interaction with
  | Some (Interaction.Command_data data) ->
      check_string "command data id" (Interaction.Command_data.id data) "cmd1";
      check_string "command data name"
        (Interaction.Command_data.name data)
        "greet";
      check_int "command data type" (Interaction.Command_data.type_ data) 1;
      check_string_opt "command data guild_id"
        (Interaction.Command_data.guild_id data)
        (Some "g1");
      check_none "command data target_id"
        (Interaction.Command_data.target_id data);
      let resolved = resolved_of data in
      check_int "resolved users"
        (List.length (Interaction.Resolved.users resolved))
        2;
      check_int "resolved members"
        (List.length (Interaction.Resolved.members resolved))
        2;
      check_int "resolved roles"
        (List.length (Interaction.Resolved.roles resolved))
        1;
      check_int "resolved channels"
        (List.length (Interaction.Resolved.channels resolved))
        1;
      check_int "resolved messages"
        (List.length (Interaction.Resolved.messages resolved))
        1;
      check_int "resolved attachments"
        (List.length (Interaction.Resolved.attachments resolved))
        1;
      check_some "resolved user lookup"
        (Interaction.Resolved.user resolved "u1");
      check_none "resolved missing user"
        (Interaction.Resolved.user resolved "nope");
      check_none "resolved missing member"
        (Interaction.Resolved.member resolved "u3");
      check_string_opt "resolved member nick"
        (Option.bind (Interaction.Resolved.member resolved "u2") Member.nick)
        (Some "bob");
      check_string "resolved role name"
        (Option.map Role.name (Interaction.Resolved.role resolved "r1")
        |> Option.get)
        "role";
      check_string "resolved channel name"
        (Option.bind (Interaction.Resolved.channel resolved "c1") Channel.name
        |> Option.get)
        "general";
      let message = Interaction.Resolved.message resolved "m1" |> Option.get in
      check_string "resolved message content" (Message.content message) "hi";
      check_string "resolved message author"
        (User.username (Message.author message))
        "bob";
      check_string "resolved attachment name"
        (Attachment.name
           (Interaction.Resolved.attachment resolved "a1" |> Option.get))
        "f.txt";
      check_some "nested option" (Interaction.Command_data.option data "who");
      check_that
        (Interaction.Command_data.value data "who"
        = Some (Application_command.Command_option.String "alice"));
      check_none "missing option"
        (Interaction.Command_data.value data "missing")
  | Some _ ->
      check "command data variant" false;
      failwith "unexpected interaction data"
  | None ->
      check "command data" false;
      failwith "missing interaction data"

let test_component_interaction () =
  let interaction =
    load "interaction_component.json"
    |> Interaction.of_yojson |> ok "component interaction"
  in
  check_that (Interaction.type_ interaction = Interaction.Message_component);
  check_some "component message" (Interaction.message interaction);
  check_string "component message content"
    (Message.content (Option.get (Interaction.message interaction)))
    "menu";
  match Interaction.data interaction with
  | Some (Interaction.Component_data data) ->
      check_string "component custom_id"
        (Interaction.Component_data.custom_id data)
        "select";
      check_int "component type"
        (Interaction.Component_data.component_type data)
        3;
      check_list "component values"
        (Interaction.Component_data.values data)
        [ "a"; "b" ];
      check_some "component resolved" (Interaction.Component_data.resolved data);
      check_some "component resolved user"
        (Option.bind (Interaction.Component_data.resolved data) (fun resolved ->
             Interaction.Resolved.user resolved "u1"))
  | Some _ ->
      check "component data variant" false;
      failwith "unexpected interaction data"
  | None ->
      check "component data" false;
      failwith "missing interaction data"

let test_modal_interaction () =
  let interaction =
    load "interaction_modal.json"
    |> Interaction.of_yojson |> ok "modal interaction"
  in
  check_that (Interaction.type_ interaction = Interaction.Modal_submit);
  match Interaction.data interaction with
  | Some (Interaction.Modal_data data) ->
      check_string "modal custom_id"
        (Interaction.Modal_data.custom_id data)
        "modal1";
      check_int "modal components"
        (List.length (Interaction.Modal_data.components data))
        1;
      check_list "modal values"
        (Interaction.Modal_data.values data)
        [ ("name", "Alice") ];
      check_string_opt "modal field"
        (Interaction.Modal_data.field data "name")
        (Some "Alice");
      check_none "modal missing field" (Interaction.Modal_data.field data "bio");
      check_none "modal unknown field"
        (Interaction.Modal_data.field data "unknown")
  | Some _ ->
      check "modal data variant" false;
      failwith "unexpected interaction data"
  | None ->
      check "modal data" false;
      failwith "missing interaction data"

let test_autocomplete_interaction () =
  let interaction =
    load "interaction_autocomplete.json"
    |> Interaction.of_yojson
    |> ok "autocomplete interaction"
  in
  check_that (Interaction.type_ interaction = Interaction.Autocomplete);
  match Interaction.data interaction with
  | Some (Interaction.Autocomplete_data data) ->
      check_string "autocomplete id"
        (Interaction.Autocomplete_data.id data)
        "cmd";
      check_string "autocomplete name"
        (Interaction.Autocomplete_data.name data)
        "search";
      check_int "autocomplete type" (Interaction.Autocomplete_data.type_ data) 1;
      let focused =
        Interaction.Autocomplete_data.focused_option data |> Option.get
      in
      check_string "focused option name"
        (Application_command.Command_option.name focused)
        "q";
      check_that
        (Application_command.Command_option.value focused
        = Some (Application_command.Command_option.String "ab"))
  | Some _ ->
      check "autocomplete data variant" false;
      failwith "unexpected interaction data"
  | None ->
      check "autocomplete data" false;
      failwith "missing interaction data"

let test_ping_and_unknown () =
  let ping =
    json {|{"id":"p","application_id":"a","type":1,"token":"t"}|}
    |> Interaction.of_yojson |> ok "ping"
  in
  check_that (Interaction.type_ ping = Interaction.Ping);
  check_none "ping data" (Interaction.data ping);
  let unknown =
    json {|{"id":"p","application_id":"a","type":99,"token":"t"}|}
    |> Interaction.of_yojson |> ok "unknown"
  in
  check_that (Interaction.type_ unknown = Interaction.Unknown 99);
  check_none "unknown data" (Interaction.data unknown)

let test_interaction_defaults () =
  let interaction =
    json {|{"id":"p","application_id":"a","type":2}|}
    |> Interaction.of_yojson |> ok "defaults"
  in
  check_string "default token" (Interaction.token interaction) "";
  check_int "default version" (Interaction.version interaction) 0;
  check_none "default app_permissions" (Interaction.app_permissions interaction);
  let permissions =
    json {|{"id":"p","application_id":"a","type":2,"app_permissions":8}|}
    |> Interaction.of_yojson |> ok "int permissions"
  in
  check_int64 "int app_permissions"
    (Option.get (Interaction.app_permissions permissions))
    8L

let test_resolved_best_effort () =
  let interaction =
    json
      {|{"id":"p","application_id":"a","type":3,"data":{"custom_id":"c","resolved":{"users":{"u1":{"id":"u1","username":"a"},"bad":{}},"members":{"u1":{"nick":"n"},"u2":{"nick":"missing"}}}}}|}
    |> Interaction.of_yojson |> ok "resolved best effort"
  in
  match Interaction.data interaction with
  | Some (Interaction.Component_data data) ->
      let resolved = Option.get (Interaction.Component_data.resolved data) in
      check_int "best effort resolved users"
        (List.length (Interaction.Resolved.users resolved))
        1;
      check_int "best effort resolved members"
        (List.length (Interaction.Resolved.members resolved))
        1;
      check_some "best effort member"
        (Interaction.Resolved.member resolved "u1")
  | _ ->
      check "best effort data" false;
      failwith "missing component data"

let test_allowed_mentions () =
  let mentions =
    Interaction.allowed_mentions
      ~parse:[ Interaction.Users; Interaction.Roles ]
      ~users:[ "u1" ] ~roles:[ "r1" ] ~everyone:true ~replied_user:false ()
  in
  check_that
    (mentions.Interaction.parse = [ Interaction.Users; Interaction.Roles ]);
  check_list "allowed users" mentions.Interaction.users [ "u1" ];
  check_list "allowed roles" mentions.Interaction.roles [ "r1" ];
  check_bool_opt "allowed everyone" mentions.Interaction.everyone (Some true);
  check_bool_opt "allowed replied_user" mentions.Interaction.replied_user
    (Some false)

let () =
  test_command_interaction ();
  test_component_interaction ();
  test_modal_interaction ();
  test_autocomplete_interaction ();
  test_ping_and_unknown ();
  test_interaction_defaults ();
  test_resolved_best_effort ();
  test_allowed_mentions ();
  finish ()
