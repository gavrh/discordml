open Discord
open Test_util

let has_field name json =
  match json with `Assoc fields -> List.mem_assoc name fields | _ -> false

let test_command_make_defaults () =
  let command =
    Application_command.make ~name:"ping" ~description:"Ping"
      ~type_:Application_command.Chat_input ()
  in
  check_string "default id" (Application_command.id command) "";
  check_string "default application_id"
    (Application_command.application_id command)
    "";
  check_string "default version" (Application_command.version command) "";
  check_int "default options"
    (List.length (Application_command.options command))
    0;
  check_none "default guild_id" (Application_command.guild_id command);
  check_none "default permissions"
    (Application_command.default_member_permissions command);
  let encoded = Application_command.to_yojson command in
  check_string "encoded name"
    Yojson.Safe.Util.(encoded |> member "name" |> to_string)
    "ping";
  check_string "encoded description"
    Yojson.Safe.Util.(encoded |> member "description" |> to_string)
    "Ping";
  check_int "encoded type"
    Yojson.Safe.Util.(encoded |> member "type" |> to_int)
    1;
  check_that (not (has_field "id" encoded));
  check_that (not (has_field "application_id" encoded));
  check_that (not (has_field "version" encoded));
  check_that (not (has_field "options" encoded))

let test_command_serialization () =
  let options =
    [
      Application_command.Command_option.make ~type_:3 ~name:"who"
        ~description:"Who" ~required:true
        ~choices:
          [
            Application_command.Choice.make ~name:"A"
              ~value:(Application_command.Choice.String "a") ();
            Application_command.Choice.make ~name:"B"
              ~value:(Application_command.Choice.Integer 2) ();
          ]
        ();
    ]
  in
  let command =
    Application_command.make ~name:"greet" ~description:"Greet"
      ~type_:Application_command.Chat_input ~options ~guild_id:"g1"
      ~default_member_permissions:Permission.administrator ~dm_permission:false
      ~default_permission:true ~nsfw:true
      ~name_localizations:[ ("fr", "saluer") ]
      ~description_localizations:[ ("fr", "Saluer") ]
      ~integration_types:[ 0; 1 ] ~contexts:[ 0; 1; 2 ] ()
  in
  let command =
    { command with id = "1"; application_id = "2"; version = "1" }
  in
  let encoded = Application_command.to_yojson command in
  check_string "command guild_id"
    Yojson.Safe.Util.(encoded |> member "guild_id" |> to_string)
    "g1";
  check_string "command permissions"
    Yojson.Safe.Util.(
      encoded |> member "default_member_permissions" |> to_string)
    "8";
  check_bool "command dm_permission"
    Yojson.Safe.Util.(encoded |> member "dm_permission" |> to_bool)
    false;
  check_bool "command default_permission"
    Yojson.Safe.Util.(encoded |> member "default_permission" |> to_bool)
    true;
  check_bool "command nsfw"
    Yojson.Safe.Util.(encoded |> member "nsfw" |> to_bool)
    true;
  check_string "command localized name"
    Yojson.Safe.Util.(
      encoded |> member "name_localizations" |> member "fr" |> to_string)
    "saluer";
  check_list "command integration types"
    Yojson.Safe.Util.(
      encoded |> member "integration_types" |> to_list |> List.map to_int)
    [ 0; 1 ];
  check_list "command contexts"
    Yojson.Safe.Util.(
      encoded |> member "contexts" |> to_list |> List.map to_int)
    [ 0; 1; 2 ];
  let option =
    Yojson.Safe.Util.(encoded |> member "options" |> to_list |> List.hd)
  in
  check_string "option name"
    Yojson.Safe.Util.(option |> member "name" |> to_string)
    "who";
  check_bool "option required"
    Yojson.Safe.Util.(option |> member "required" |> to_bool)
    true;
  check_int "option choice count"
    Yojson.Safe.Util.(option |> member "choices" |> to_list |> List.length)
    2;
  let decoded = Application_command.of_yojson encoded |> ok "decoded command" in
  check "command roundtrip" (Application_command.equal command decoded);
  check_int "decoded option count"
    (List.length (Application_command.options decoded))
    1;
  check_string "decoded permission"
    (Permission.to_string
       (Option.get (Application_command.default_member_permissions decoded)))
    "8"

let test_command_types () =
  let user =
    Application_command.make ~name:"u" ~description:"U"
      ~type_:Application_command.User ()
  in
  check_int "user command type"
    Yojson.Safe.Util.(
      Application_command.to_yojson user |> member "type" |> to_int)
    2;
  let message =
    Application_command.make ~name:"m" ~description:"M"
      ~type_:Application_command.Message ()
  in
  check_int "message command type"
    Yojson.Safe.Util.(
      Application_command.to_yojson message |> member "type" |> to_int)
    3;
  let unknown =
    Application_command.make ~name:"x" ~description:"X"
      ~type_:(Application_command.Unknown 42) ()
  in
  check_int "unknown command type"
    Yojson.Safe.Util.(
      Application_command.to_yojson unknown |> member "type" |> to_int)
    42;
  let decoded =
    json
      {|{"id":"1","application_id":"2","name":"u","description":"U","type":2}|}
    |> Application_command.of_yojson |> ok "user command"
  in
  check_that (Application_command.type_ decoded = Application_command.User);
  let decoded_unknown =
    json
      {|{"id":"1","application_id":"2","name":"x","description":"X","type":42}|}
    |> Application_command.of_yojson |> ok "unknown command"
  in
  check_that
    (Application_command.type_ decoded_unknown = Application_command.Unknown 42);
  let decoded_default =
    json {|{"id":"1","application_id":"2","name":"d"}|}
    |> Application_command.of_yojson |> ok "default command"
  in
  check_that
    (Application_command.type_ decoded_default = Application_command.Chat_input);
  check_string "default command description"
    (Application_command.description decoded_default)
    ""

let test_choices () =
  let check_roundtrip choice =
    let encoded = Application_command.Choice.to_yojson choice in
    let decoded = Application_command.Choice.of_yojson encoded |> ok "choice" in
    check "choice roundtrip" (Application_command.Choice.equal choice decoded)
  in
  let string_choice =
    Application_command.Choice.make ~name:"s"
      ~value:(Application_command.Choice.String "v") ()
  in
  check_roundtrip string_choice;
  check_that
    (Application_command.Choice.value string_choice
    = Application_command.Choice.String "v");
  let int_choice =
    Application_command.Choice.make ~name:"i"
      ~value:(Application_command.Choice.Integer 7)
      ~name_localizations:[ ("fr", "sept") ]
      ()
  in
  check_roundtrip int_choice;
  check_that
    (Application_command.Choice.value int_choice
    = Application_command.Choice.Integer 7);
  check_list "choice localizations"
    (Application_command.Choice.name_localizations int_choice)
    [ ("fr", "sept") ];
  let number_choice =
    Application_command.Choice.make ~name:"n"
      ~value:(Application_command.Choice.Number 1.5) ()
  in
  check_roundtrip number_choice;
  let encoded = Application_command.Choice.to_yojson number_choice in
  check_string "number choice value"
    (match Yojson.Safe.Util.(encoded |> member "value") with
    | `Float value -> string_of_float value
    | _ -> "not a float")
    "1.5"

let test_command_options () =
  let nested =
    Application_command.Command_option.make ~type_:3 ~name:"q"
      ~description:"Query" ~required:true ~autocomplete:true ()
  in
  let option =
    Application_command.Command_option.make ~type_:1 ~name:"sub"
      ~description:"Sub" ~options:[ nested ]
      ~name_localizations:[ ("fr", "sous") ]
      ~description_localizations:[ ("fr", "Sous") ]
      ()
  in
  let encoded = Application_command.Command_option.to_yojson option in
  check_string "option description"
    Yojson.Safe.Util.(encoded |> member "description" |> to_string)
    "Sub";
  let decoded =
    Application_command.Command_option.of_yojson encoded |> ok "option"
  in
  check "option roundtrip"
    (Application_command.Command_option.equal option decoded);
  check_int "decoded nested options"
    (List.length (Application_command.Command_option.options decoded))
    1;
  let nested_decoded =
    List.hd (Application_command.Command_option.options decoded)
  in
  check_bool_opt "decoded autocomplete"
    (Application_command.Command_option.autocomplete nested_decoded)
    (Some true);
  check_string "decoded localized description"
    Yojson.Safe.Util.(
      encoded |> member "description_localizations" |> member "fr" |> to_string)
    "Sous";
  let with_limits =
    Application_command.Command_option.make ~type_:10 ~name:"choice"
      ~description:"Choice" ~channel_types:[ 0; 2 ] ~min_value:1. ~max_value:9.
      ~min_length:2 ~max_length:5 ()
  in
  let limits = Application_command.Command_option.to_yojson with_limits in
  check_list "channel types"
    Yojson.Safe.Util.(
      limits |> member "channel_types" |> to_list |> List.map to_int)
    [ 0; 2 ];
  check_that (Yojson.Safe.Util.(limits |> member "min_value" |> to_float) = 1.);
  check_int "max length"
    Yojson.Safe.Util.(limits |> member "max_length" |> to_int)
    5;
  let empty =
    Application_command.Command_option.make ~type_:3 ~name:"e" ~description:"E"
      ()
  in
  let empty_json = Application_command.Command_option.to_yojson empty in
  check_that (not (has_field "choices" empty_json));
  check_that (not (has_field "options" empty_json));
  check_that (not (has_field "channel_types" empty_json));
  check_that (not (has_field "min_value" empty_json));
  check_that (not (has_field "required" empty_json));
  check_that (not (has_field "autocomplete" empty_json))

let test_option_values () =
  let decode text =
    json text |> Application_command.Command_option.of_yojson
    |> ok "option value"
  in
  let string_option =
    decode
      {|{"type":3,"name":"s","description":"S","value":"text","focused":true}|}
  in
  check_that
    (Application_command.Command_option.value string_option
    = Some (Application_command.Command_option.String "text"));
  check_bool_opt "focused value"
    (Application_command.Command_option.focused string_option)
    (Some true);
  let integer_option =
    decode {|{"type":4,"name":"i","description":"I","value":12}|}
  in
  check_that
    (Application_command.Command_option.value integer_option
    = Some (Application_command.Command_option.Integer 12));
  let boolean_option =
    decode {|{"type":5,"name":"b","description":"B","value":true}|}
  in
  check_that
    (Application_command.Command_option.value boolean_option
    = Some (Application_command.Command_option.Boolean true));
  let number_option =
    decode {|{"type":10,"name":"n","description":"N","value":2.5}|}
  in
  check_that
    (Application_command.Command_option.value number_option
    = Some (Application_command.Command_option.Number 2.5));
  let null_option =
    decode {|{"type":3,"name":"x","description":"X","value":null}|}
  in
  check_none "null option value"
    (Application_command.Command_option.value null_option);
  let defaults = decode {|{"name":"d"}|} in
  check_int "default option type"
    (Application_command.Command_option.type_ defaults)
    0;
  check_string "default option description"
    (Application_command.Command_option.description defaults)
    "";
  check_none "default option required"
    (Application_command.Command_option.required defaults)

let test_command_permissions () =
  let permissions =
    json
      {|{"id":"1","application_id":"2","guild_id":"3","permissions":[{"id":"4","type":1,"permission":true},{"id":"5","type":3,"permission":false}]}|}
    |> Application_command.Permissions.of_yojson |> ok "command permissions"
  in
  check_int "command permission entries"
    (List.length (Application_command.Permissions.permissions permissions))
    2;
  let role_entry =
    List.nth (Application_command.Permissions.permissions permissions) 0
  in
  check_that
    (Application_command.Permissions.Entry.type_ role_entry
    = Application_command.Permissions.Role);
  check_bool "command permission role allowed"
    (Application_command.Permissions.Entry.permission role_entry)
    true;
  let channel_entry =
    List.nth (Application_command.Permissions.permissions permissions) 1
  in
  check_that
    (Application_command.Permissions.Entry.type_ channel_entry
    = Application_command.Permissions.Channel);
  check_bool "command permission channel denied"
    (Application_command.Permissions.Entry.permission channel_entry)
    false;
  let roundtrip =
    Application_command.Permissions.to_yojson permissions
    |> Application_command.Permissions.of_yojson
    |> ok "serialized command permissions"
  in
  check_that (Application_command.Permissions.equal permissions roundtrip);
  let unknown =
    json {|{"id":"6","type":99,"permission":true}|}
    |> Application_command.Permissions.Entry.of_yojson
    |> ok "unknown permission type"
  in
  check_that
    (Application_command.Permissions.Entry.type_ unknown
    = Application_command.Permissions.Unknown 99)

let () =
  test_command_make_defaults ();
  test_command_serialization ();
  test_command_types ();
  test_choices ();
  test_command_options ();
  test_option_values ();
  test_command_permissions ();
  finish ()
