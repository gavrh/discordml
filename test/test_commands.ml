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

let decode_built_command encoded =
  let encoded =
    match encoded with
    | `Assoc fields ->
        `Assoc
          (("id", `String "1")
          :: ("application_id", `String "2")
          :: ("version", `String "1")
          :: fields)
    | _ -> encoded
  in
  Application_command.of_yojson encoded |> ok "decoded built command"

let with_response_fields (command : Application_command.t) =
  { command with id = "1"; application_id = "2"; version = "1" }

let multibyte_string count = String.concat "" (List.init count (fun _ -> "é"))

let test_command_builder_slash () =
  let choice_a =
    Command_builder.Choice.string ~name:"A" ~value:"a" () |> ok "choice a"
  in
  let choice_b =
    Command_builder.Choice.string ~name:"B" ~value:"b"
      ~name_localizations:[ ("fr", "Bé") ]
      ()
    |> ok "choice b"
  in
  let option =
    Command_builder.Option.string ~name:"who" ~description:"Who" ~required:true
      ~min_length:1 ~max_length:20 ~choices:[ choice_a; choice_b ]
      ~name_localizations:[ ("fr", "qui") ]
      ~description_localizations:[ ("fr", "Qui") ]
      ()
    |> ok "slash option"
  in
  let command =
    Command_builder.slash_command ~name:"greet" ~description:"Greet" ()
    |> Command_builder.guild "guild-1"
    |> Command_builder.name_localizations [ ("fr", "saluer") ]
    |> Command_builder.description_localizations [ ("fr", "Saluer") ]
    |> Command_builder.default_member_permissions Permission.administrator
    |> Command_builder.dm_permission false
    |> Command_builder.default_permission true
    |> Command_builder.nsfw true
    |> Command_builder.integration_types [ 0; 1 ]
    |> Command_builder.contexts [ 0; 1; 2 ]
    |> Command_builder.add_option option
  in
  let built = Command_builder.build command |> ok "built slash command" in
  check_string "builder slash name" (Application_command.name built) "greet";
  check_string "builder slash description"
    (Application_command.description built)
    "Greet";
  check_string_opt "builder slash guild_id"
    (Application_command.guild_id built)
    (Some "guild-1");
  check_string "builder slash permission"
    (Permission.to_string
       (Option.get (Application_command.default_member_permissions built)))
    "8";
  check_bool_opt "builder slash dm"
    (Application_command.dm_permission built)
    (Some false);
  check_bool_opt "builder slash default_permission"
    (Application_command.default_permission built)
    (Some true);
  check_bool_opt "builder slash nsfw"
    (Application_command.nsfw built)
    (Some true);
  check_list "builder slash integration types"
    (Application_command.integration_types built)
    [ 0; 1 ];
  check_list "builder slash contexts"
    (Application_command.contexts built)
    [ 0; 1; 2 ];
  check_list "builder slash name localizations"
    (Application_command.name_localizations built)
    [ ("fr", "saluer") ];
  check_list "builder slash description localizations"
    (Application_command.description_localizations built)
    [ ("fr", "Saluer") ];
  let encoded = Command_builder.to_yojson command |> ok "builder json" in
  check_string "builder json name"
    Yojson.Safe.Util.(encoded |> member "name" |> to_string)
    "greet";
  check_int "builder json option count"
    Yojson.Safe.Util.(encoded |> member "options" |> to_list |> List.length)
    1;
  let decoded = decode_built_command encoded in
  check "builder slash roundtrip"
    (Application_command.equal (with_response_fields built) decoded);
  let global =
    Command_builder.slash_command ~name:"ping" ~description:"Ping" ()
    |> Command_builder.guild "guild-1"
    |> Command_builder.global |> Command_builder.build |> ok "global command"
  in
  check_none "builder global guild_id" (Application_command.guild_id global);
  let renamed =
    Command_builder.slash_command ~name:"old" ~description:"Old" ()
    |> Command_builder.name "new"
    |> Command_builder.description "New"
    |> Command_builder.build |> ok "renamed command"
  in
  check_string "builder renamed" (Application_command.name renamed) "new";
  check_string "builder redescribed"
    (Application_command.description renamed)
    "New"

let test_command_builder_option_types () =
  let string_option =
    Command_builder.Option.string ~name:"s" ~description:"S" ()
    |> ok "string option"
  in
  let integer_option =
    Command_builder.Option.integer ~name:"i" ~description:"I" ()
    |> ok "integer option"
  in
  let boolean_option =
    Command_builder.Option.boolean ~name:"b" ~description:"B" ()
    |> ok "boolean option"
  in
  let user_option =
    Command_builder.Option.user ~name:"u" ~description:"U" ()
    |> ok "user option"
  in
  let channel_option =
    Command_builder.Option.channel ~name:"c" ~description:"C"
      ~channel_types:[ 0; 2 ] ()
    |> ok "channel option"
  in
  let role_option =
    Command_builder.Option.role ~name:"r" ~description:"R" ()
    |> ok "role option"
  in
  let mentionable_option =
    Command_builder.Option.mentionable ~name:"m" ~description:"M" ()
    |> ok "mentionable option"
  in
  let number_option =
    Command_builder.Option.number ~name:"n" ~description:"N" ()
    |> ok "number option"
  in
  let attachment_option =
    Command_builder.Option.attachment ~name:"a" ~description:"A" ()
    |> ok "attachment option"
  in
  List.iter
    (fun (name, expected_type, option) ->
      check_int name
        (Application_command.Command_option.type_ option)
        expected_type)
    [
      ("builder string type", 3, string_option);
      ("builder integer type", 4, integer_option);
      ("builder boolean type", 5, boolean_option);
      ("builder user type", 6, user_option);
      ("builder channel type", 7, channel_option);
      ("builder role type", 8, role_option);
      ("builder mentionable type", 9, mentionable_option);
      ("builder number type", 10, number_option);
      ("builder attachment type", 11, attachment_option);
    ];
  let command =
    Command_builder.slash_command ~name:"all" ~description:"All" ()
    |> Command_builder.add_options
         [
           string_option;
           integer_option;
           boolean_option;
           user_option;
           channel_option;
           role_option;
           mentionable_option;
           number_option;
           attachment_option;
         ]
    |> Command_builder.build |> ok "all options command"
  in
  let encoded = Command_builder.to_yojson command |> ok "all options json" in
  check_int "builder all option count"
    Yojson.Safe.Util.(encoded |> member "options" |> to_list |> List.length)
    9;
  let decoded = decode_built_command encoded in
  check "builder all options roundtrip"
    (Application_command.equal (with_response_fields command) decoded);
  let channel_json =
    Application_command.options command
    |> List.find (fun option ->
        Application_command.Command_option.name option = "c")
    |> Application_command.Command_option.to_yojson
  in
  check_list "builder channel types"
    Yojson.Safe.Util.(
      channel_json |> member "channel_types" |> to_list |> List.map to_int)
    [ 0; 2 ]

let test_command_builder_choices_autocomplete () =
  let string_choice =
    Command_builder.Choice.string ~name:"Red" ~value:"red" ()
    |> ok "string choice"
  in
  let string_option =
    Command_builder.Option.string ~name:"color" ~description:"Color"
      ~choices:[ string_choice ] ()
    |> ok "string choices"
  in
  let integer_option =
    Command_builder.Option.integer ~name:"count" ~description:"Count"
      ~choices:
        [
          Command_builder.Choice.integer ~name:"One" ~value:1 ()
          |> ok "integer choice";
        ]
      ~min_value:1. ~max_value:10. ()
    |> ok "integer choices"
  in
  let number_option =
    Command_builder.Option.number ~name:"ratio" ~description:"Ratio"
      ~choices:
        [
          Command_builder.Choice.number ~name:"Half" ~value:0.5 ()
          |> ok "number choice";
        ]
      ()
    |> ok "number choices"
  in
  let autocomplete_string =
    Command_builder.Option.string ~name:"query" ~description:"Query"
      ~autocomplete:true ()
    |> ok "autocomplete string"
  in
  let autocomplete_integer =
    Command_builder.Option.integer ~name:"id" ~description:"Id"
      ~autocomplete:true ()
    |> ok "autocomplete integer"
  in
  let autocomplete_number =
    Command_builder.Option.number ~name:"amount" ~description:"Amount"
      ~autocomplete:true ()
    |> ok "autocomplete number"
  in
  check_bool_opt "builder string autocomplete"
    (Application_command.Command_option.autocomplete autocomplete_string)
    (Some true);
  check_bool_opt "builder integer autocomplete"
    (Application_command.Command_option.autocomplete autocomplete_integer)
    (Some true);
  check_bool_opt "builder number autocomplete"
    (Application_command.Command_option.autocomplete autocomplete_number)
    (Some true);
  check_that
    (Application_command.Command_option.min_value integer_option = Some 1.);
  check_that
    (Application_command.Command_option.max_value integer_option = Some 10.);
  let string_json =
    Application_command.Command_option.to_yojson string_option
  in
  check_int "builder string choice count"
    Yojson.Safe.Util.(string_json |> member "choices" |> to_list |> List.length)
    1;
  let command =
    Command_builder.slash_command ~name:"choices" ~description:"Choices" ()
    |> Command_builder.add_options
         [
           string_option;
           integer_option;
           number_option;
           autocomplete_string;
           autocomplete_integer;
           autocomplete_number;
         ]
    |> Command_builder.build |> ok "choices command"
  in
  let encoded = Command_builder.to_yojson command |> ok "choices json" in
  let decoded = decode_built_command encoded in
  check "builder choices roundtrip"
    (Application_command.equal (with_response_fields command) decoded);
  is_error "builder choice empty name"
    (Command_builder.Choice.string ~name:"" ~value:"v" ())
  |> ignore;
  is_error "builder choice long value"
    (Command_builder.Choice.string ~name:"n" ~value:(String.make 101 'a') ())
  |> ignore;
  is_error "builder string choice on integer"
    (Command_builder.Option.integer ~name:"n" ~description:"N"
       ~choices:[ string_choice ] ())
  |> ignore;
  is_error "builder autocomplete with choices"
    (Command_builder.Option.string ~name:"n" ~description:"N"
       ~choices:[ string_choice ] ~autocomplete:true ())
  |> ignore;
  is_error "builder integer min exceeds max"
    (Command_builder.Option.integer ~name:"n" ~description:"N" ~min_value:5.
       ~max_value:1. ())
  |> ignore;
  is_error "builder length min exceeds max"
    (Command_builder.Option.string ~name:"n" ~description:"N" ~min_length:5
       ~max_length:1 ())
  |> ignore;
  is_error "builder number non-finite choice"
    (Command_builder.Choice.number ~name:"n" ~value:Float.nan ())
  |> ignore

let test_command_builder_nested () =
  let query =
    Command_builder.Option.string ~name:"query" ~description:"Query"
      ~required:true ~autocomplete:true ()
    |> ok "query option"
  in
  let search =
    Command_builder.Option.sub_command ~name:"search" ~description:"Search"
      ~options:[ query ] ()
    |> ok "search subcommand"
  in
  let reason =
    Command_builder.Option.string ~name:"reason" ~description:"Reason" ()
    |> ok "reason option"
  in
  let kick =
    Command_builder.Option.sub_command ~name:"kick" ~description:"Kick"
      ~options:[ reason ] ()
    |> ok "kick subcommand"
  in
  let admin =
    Command_builder.Option.sub_command_group ~name:"admin" ~description:"Admin"
      ~options:[ kick ] ()
    |> ok "admin group"
  in
  check_int "builder subcommand type"
    (Application_command.Command_option.type_ search)
    1;
  check_int "builder subcommand group type"
    (Application_command.Command_option.type_ admin)
    2;
  check_int "builder nested count"
    (List.length (Application_command.Command_option.options search))
    1;
  let command =
    Command_builder.slash_command ~name:"tool" ~description:"Tool" ()
    |> Command_builder.add_option search
    |> Command_builder.add_option admin
    |> Command_builder.build |> ok "nested command"
  in
  let encoded = Command_builder.to_yojson command |> ok "nested json" in
  check_int "builder nested top-level options"
    Yojson.Safe.Util.(encoded |> member "options" |> to_list |> List.length)
    2;
  let decoded = decode_built_command encoded in
  check "builder nested roundtrip"
    (Application_command.equal (with_response_fields command) decoded);
  let plain =
    Command_builder.Option.string ~name:"value" ~description:"Value" ()
    |> ok "value"
  in
  is_error "builder subcommand nested subcommand"
    (Command_builder.Option.sub_command ~name:"outer" ~description:"Outer"
       ~options:[ search ] ())
  |> ignore;
  is_error "builder subcommand group nested plain option"
    (Command_builder.Option.sub_command_group ~name:"outer" ~description:"Outer"
       ~options:[ plain ] ())
  |> ignore;
  is_error "builder subcommand group empty"
    (Command_builder.Option.sub_command_group ~name:"empty" ~description:"Empty"
       ())
  |> ignore;
  is_error "builder mixed subcommands and options"
    (Command_builder.slash_command ~name:"mixed" ~description:"Mixed" ()
    |> Command_builder.add_option search
    |> Command_builder.add_option reason
    |> Command_builder.build)
  |> ignore

let test_command_builder_context_menu () =
  let user =
    Command_builder.user_command ~name:"User Info" ()
    |> Command_builder.default_member_permissions Permission.manage_guild
    |> Command_builder.guild "guild-1"
    |> Command_builder.build |> ok "user context menu"
  in
  let message =
    Command_builder.message_command ~name:"Report" ()
    |> Command_builder.dm_permission false
    |> Command_builder.build |> ok "message context menu"
  in
  check_that (Application_command.type_ user = Application_command.User);
  check_that (Application_command.type_ message = Application_command.Message);
  check_string "builder user context name"
    (Application_command.name user)
    "User Info";
  check_string "builder user context description"
    (Application_command.description user)
    "";
  check_string "builder user context permission"
    (Permission.to_string
       (Option.get (Application_command.default_member_permissions user)))
    (Permission.to_string Permission.manage_guild);
  check_string_opt "builder user context guild"
    (Application_command.guild_id user)
    (Some "guild-1");
  check_bool_opt "builder message context dm"
    (Application_command.dm_permission message)
    (Some false);
  let user_json = Command_builder.to_yojson user |> ok "user json" in
  check_int "builder user context type json"
    Yojson.Safe.Util.(user_json |> member "type" |> to_int)
    2;
  let decoded = decode_built_command user_json in
  check "builder user context roundtrip"
    (Application_command.equal (with_response_fields user) decoded);
  let message_json = Command_builder.to_yojson message |> ok "message json" in
  check_int "builder message context type json"
    Yojson.Safe.Util.(message_json |> member "type" |> to_int)
    3;
  let decoded_message = decode_built_command message_json in
  check "builder message context roundtrip"
    (Application_command.equal (with_response_fields message) decoded_message)

let test_command_builder_validation () =
  is_error "builder empty command name"
    (Command_builder.slash_command ~name:"" ~description:"D" ()
    |> Command_builder.build)
  |> ignore;
  is_error "builder empty command description"
    (Command_builder.slash_command ~name:"n" ~description:"" ()
    |> Command_builder.build)
  |> ignore;
  is_error "builder long command name"
    (Command_builder.slash_command ~name:(String.make 33 'a') ~description:"D"
       ()
    |> Command_builder.build)
  |> ignore;
  is_error "builder long command description"
    (Command_builder.slash_command ~name:"n" ~description:(String.make 101 'a')
       ()
    |> Command_builder.build)
  |> ignore;
  is_error "builder empty guild id"
    (Command_builder.slash_command ~name:"n" ~description:"D" ()
    |> Command_builder.guild "" |> Command_builder.build)
  |> ignore;
  is_error "builder empty context name"
    (Command_builder.user_command ~name:"" () |> Command_builder.build)
  |> ignore;
  is_error "builder context description"
    (Command_builder.user_command ~name:"U" ()
    |> Command_builder.description "User command"
    |> Command_builder.build)
  |> ignore;
  is_error "builder message context description"
    (Command_builder.message_command ~name:"M" ()
    |> Command_builder.description "Message command"
    |> Command_builder.build)
  |> ignore;
  let unicode_description = multibyte_string 100 in
  let unicode_command =
    Command_builder.slash_command ~name:"unicode"
      ~description:unicode_description ()
    |> Command_builder.build |> ok "unicode description"
  in
  check_string "builder unicode description"
    (Application_command.description unicode_command)
    unicode_description;
  is_error "builder too long unicode description"
    (Command_builder.slash_command ~name:"unicode"
       ~description:(multibyte_string 101) ()
    |> Command_builder.build)
  |> ignore;
  let unicode_choice =
    Command_builder.Choice.string ~name:(multibyte_string 100)
      ~value:(multibyte_string 100) ()
    |> ok "unicode choice"
  in
  check_string "builder unicode choice value"
    (match Application_command.Choice.value unicode_choice with
    | Application_command.Choice.String value -> value
    | _ -> "")
    (multibyte_string 100);
  is_error "builder long unicode choice value"
    (Command_builder.Choice.string ~name:"unicode" ~value:(multibyte_string 101)
       ())
  |> ignore;
  let string_option =
    Command_builder.Option.string ~name:"s" ~description:"S" ()
    |> ok "string option"
  in
  is_error "builder context with options"
    (Command_builder.user_command ~name:"U" ()
    |> Command_builder.add_option string_option
    |> Command_builder.build)
  |> ignore;
  is_error "builder option empty name"
    (Command_builder.Option.string ~name:"" ~description:"S" ())
  |> ignore;
  is_error "builder option empty description"
    (Command_builder.Option.string ~name:"s" ~description:"" ())
  |> ignore;
  is_error "builder option long name"
    (Command_builder.Option.string ~name:(String.make 33 'a') ~description:"S"
       ())
  |> ignore;
  is_error "builder option long description"
    (Command_builder.Option.string ~name:"s" ~description:(String.make 101 'a')
       ())
  |> ignore;
  let choice =
    Command_builder.Choice.string ~name:"A" ~value:"a" () |> ok "choice"
  in
  let raw_boolean_choices =
    Application_command.Command_option.make ~type_:5 ~name:"b" ~description:"B"
      ~choices:[ choice ] ()
  in
  is_error "builder choices on boolean"
    (Command_builder.Option.validate raw_boolean_choices)
  |> ignore;
  is_error "builder invalid raw option in command"
    (Command_builder.slash_command ~name:"c" ~description:"C" ()
    |> Command_builder.add_option raw_boolean_choices
    |> Command_builder.build)
  |> ignore;
  let raw_string_nested =
    Application_command.Command_option.make ~type_:3 ~name:"s" ~description:"S"
      ~options:[ string_option ] ()
  in
  is_error "builder nested options on string"
    (Command_builder.Option.validate raw_string_nested)
  |> ignore;
  let raw_unknown =
    Application_command.Command_option.make ~type_:99 ~name:"u" ~description:"U"
      ()
  in
  is_error "builder unknown option type"
    (Command_builder.Option.validate raw_unknown)
  |> ignore;
  let raw_autocomplete_boolean =
    Application_command.Command_option.make ~type_:5 ~name:"b" ~description:"B"
      ~autocomplete:true ()
  in
  is_error "builder autocomplete on boolean"
    (Command_builder.Option.validate raw_autocomplete_boolean)
  |> ignore;
  let raw_channel_types =
    Application_command.Command_option.make ~type_:3 ~name:"s" ~description:"S"
      ~channel_types:[ 0 ] ()
  in
  is_error "builder channel_types on string"
    (Command_builder.Option.validate raw_channel_types)
  |> ignore;
  let raw_length_on_integer =
    Application_command.Command_option.make ~type_:4 ~name:"i" ~description:"I"
      ~min_length:1 ()
  in
  is_error "builder min_length on integer"
    (Command_builder.Option.validate raw_length_on_integer)
  |> ignore;
  let raw_value_on_string =
    Application_command.Command_option.make ~type_:3 ~name:"s" ~description:"S"
      ~min_value:1. ()
  in
  is_error "builder min_value on string"
    (Command_builder.Option.validate raw_value_on_string)
  |> ignore;
  let too_many_choices =
    List.init 26 (fun index ->
        Command_builder.Choice.integer ~name:(string_of_int index) ~value:index
          ()
        |> ok "choice")
  in
  is_error "builder too many choices"
    (Command_builder.Option.integer ~name:"i" ~description:"I"
       ~choices:too_many_choices ())
  |> ignore;
  let too_many_options =
    List.init 26 (fun index ->
        Application_command.Command_option.make ~type_:5
          ~name:(Printf.sprintf "o%d" index)
          ~description:"Option" ()
        |> Command_builder.Option.validate |> ok "option")
  in
  is_error "builder too many command options"
    (Command_builder.slash_command ~name:"many" ~description:"Many" ()
    |> Command_builder.add_options too_many_options
    |> Command_builder.build)
  |> ignore

let () =
  test_command_make_defaults ();
  test_command_serialization ();
  test_command_types ();
  test_choices ();
  test_command_options ();
  test_option_values ();
  test_command_permissions ();
  test_command_builder_slash ();
  test_command_builder_option_types ();
  test_command_builder_choices_autocomplete ();
  test_command_builder_nested ();
  test_command_builder_context_menu ();
  test_command_builder_validation ();
  finish ()
