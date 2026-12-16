open Discord
open Test_util

let component_roundtrip name component =
  let encoded = Component.to_yojson component in
  let decoded = Component.of_yojson encoded |> ok name in
  check_bool name (Component.equal component decoded) true

let test_embed_builder () =
  let embed =
    Embed_builder.create ()
    |> Embed_builder.title "Title"
    |> Embed_builder.description "Description"
    |> Embed_builder.url "https://example.com"
    |> Embed_builder.timestamp "2026-01-01T00:00:00Z"
    |> Embed_builder.color 0x336699
    |> Embed_builder.footer ~icon_url:"https://example.com/f.png" "Footer"
    |> Embed_builder.image "https://example.com/i.png"
    |> Embed_builder.thumbnail "https://example.com/t.png"
    |> Embed_builder.author ~url:"https://example.com/a"
         ~icon_url:"https://example.com/a.png" "Author"
    |> Embed_builder.add_field ~inline:true "First" "One"
    |> Embed_builder.add_field "Second" "Two"
    |> Embed_builder.provider ~name:"Provider" ~url:"https://provider.example"
    |> Embed_builder.video ~url:"https://example.com/v.mp4" ~height:720
         ~width:1280
    |> Embed_builder.build |> ok "embed"
  in
  check_string_opt "embed title" (Embed.title embed) (Some "Title");
  check_string_opt "embed description" (Embed.description embed)
    (Some "Description");
  check_string_opt "embed url" (Embed.url embed) (Some "https://example.com");
  check_string_opt "embed timestamp" (Embed.timestamp embed)
    (Some "2026-01-01T00:00:00Z");
  check_int_opt "embed color" (Embed.color embed) (Some 0x336699);
  check_string "embed footer text"
    (Option.get (Embed.footer embed)).Embed.Footer.text "Footer";
  check_string_opt "embed footer icon"
    (Option.get (Embed.footer embed)).Embed.Footer.icon_url
    (Some "https://example.com/f.png");
  check_string "embed image url"
    (Option.get (Embed.image embed)).Embed.Image.url "https://example.com/i.png";
  check_string "embed thumbnail url"
    (Option.get (Embed.thumbnail embed)).Embed.Image.url
    "https://example.com/t.png";
  check_string "embed author name"
    (Option.get (Embed.author embed)).Embed.Author.name "Author";
  check_string_opt "embed author url"
    (Option.get (Embed.author embed)).Embed.Author.url
    (Some "https://example.com/a");
  check_string_opt "embed author icon"
    (Option.get (Embed.author embed)).Embed.Author.icon_url
    (Some "https://example.com/a.png");
  let fields = Embed.fields embed in
  check_int "embed fields count" (List.length fields) 2;
  let first = List.nth fields 0 in
  let second = List.nth fields 1 in
  check_string "embed first field name" first.Embed.Field.name "First";
  check_string "embed first field value" first.Embed.Field.value "One";
  check_bool "embed first field inline" first.Embed.Field.inline true;
  check_string "embed second field name" second.Embed.Field.name "Second";
  check_bool "embed second field inline" second.Embed.Field.inline false;
  check_string_opt "embed provider name"
    (Option.bind (Embed.provider embed) (fun provider ->
         provider.Embed.Provider.name))
    (Some "Provider");
  check_int_opt "embed video height"
    (Option.bind (Embed.video embed) (fun video -> video.Embed.Video.height))
    (Some 720);
  let encoded = Embed_builder.to_yojson embed in
  let open Yojson.Safe.Util in
  check_string "embed payload title"
    (encoded |> member "title" |> to_string)
    "Title";
  check_int "embed payload color" (encoded |> member "color" |> to_int) 0x336699;
  check_int "embed payload fields"
    (encoded |> member "fields" |> to_list |> List.length)
    2;
  check_string "embed payload first field"
    (encoded |> member "fields" |> to_list |> List.hd |> member "name"
   |> to_string)
    "First";
  let decoded = Embed.of_yojson encoded |> ok "embed roundtrip" in
  check_bool "embed roundtrip" (Embed.equal embed decoded) true

let single_field_embed count =
  List.init count (fun index ->
      Embed_builder.add_field
        (Printf.sprintf "Name %d" index)
        (Printf.sprintf "Value %d" index))
  |> List.fold_left (fun embed field -> field embed) (Embed_builder.create ())

let test_embed_validation () =
  is_error "embed long title"
    (Embed_builder.create ()
    |> Embed_builder.title (String.make 257 'a')
    |> Embed_builder.build)
  |> ignore;
  is_error "embed long description"
    (Embed_builder.create ()
    |> Embed_builder.description (String.make 4097 'a')
    |> Embed_builder.build)
  |> ignore;
  is_error "embed invalid color"
    (Embed_builder.create ()
    |> Embed_builder.color 0x1000000
    |> Embed_builder.build)
  |> ignore;
  is_error "embed negative color"
    (Embed_builder.create () |> Embed_builder.color (-1) |> Embed_builder.build)
  |> ignore;
  is_error "embed too many fields" (single_field_embed 26 |> Embed_builder.build)
  |> ignore;
  check_that
    (match single_field_embed 25 |> Embed_builder.build with
    | Ok _ -> true
    | Error _ -> false);
  is_error "embed long field name"
    (Embed_builder.create ()
    |> Embed_builder.add_field (String.make 257 'a') "value"
    |> Embed_builder.build)
  |> ignore;
  is_error "embed long field value"
    (Embed_builder.create ()
    |> Embed_builder.add_field "name" (String.make 1025 'a')
    |> Embed_builder.build)
  |> ignore;
  is_error "embed empty field name"
    (Embed_builder.create ()
    |> Embed_builder.add_field "" "value"
    |> Embed_builder.build)
  |> ignore;
  is_error "embed empty field value"
    (Embed_builder.create ()
    |> Embed_builder.add_field "name" ""
    |> Embed_builder.build)
  |> ignore;
  is_error "embed long footer"
    (Embed_builder.create ()
    |> Embed_builder.footer (String.make 2049 'a')
    |> Embed_builder.build)
  |> ignore;
  is_error "embed long author"
    (Embed_builder.create ()
    |> Embed_builder.author (String.make 257 'a')
    |> Embed_builder.build)
  |> ignore;
  is_error "embed total length"
    (Embed_builder.create ()
    |> Embed_builder.description (String.make 4000 'a')
    |> Embed_builder.add_field "name1" (String.make 1024 'b')
    |> Embed_builder.add_field "name2" (String.make 1024 'c')
    |> Embed_builder.build)
  |> ignore

let emoji () =
  Emoji.of_yojson (json {|{"id":"1","name":"ok","animated":true}|})
  |> ok "emoji"

let test_button_builders () =
  let primary =
    Component_builder.primary ~custom_id:"btn-primary" ~label:"Primary"
      ~disabled:true ()
    |> ok "primary"
  in
  let secondary =
    Component_builder.button ~style:Component.Secondary
      ~custom_id:"btn-secondary" ~label:"Secondary" ()
    |> ok "secondary"
  in
  let success =
    Component_builder.success ~custom_id:"btn-success" ~label:"Success" ()
    |> ok "success"
  in
  let danger =
    Component_builder.danger ~custom_id:"btn-danger" ~label:"Danger" ()
    |> ok "danger"
  in
  let link =
    Component_builder.link ~url:"https://example.com" ~label:"Open" ()
    |> ok "link"
  in
  let premium =
    Component_builder.premium ~sku_id:"sku-1" ~label:"Buy" () |> ok "premium"
  in
  List.iter
    (fun (name, component) -> component_roundtrip name component)
    [
      ("primary roundtrip", primary);
      ("secondary roundtrip", secondary);
      ("success roundtrip", success);
      ("danger roundtrip", danger);
      ("link roundtrip", link);
      ("premium roundtrip", premium);
    ];
  check_that
    (match primary with
    | Component.Button button ->
        button.Component.Button.style = Component.Primary
    | _ -> false);
  check_bool "primary disabled"
    (match primary with
    | Component.Button button -> button.Component.Button.disabled
    | _ -> false)
    true;
  let link_json = Component.to_yojson link in
  let open Yojson.Safe.Util in
  check_int "link payload type" (link_json |> member "type" |> to_int) 2;
  check_int "link payload style" (link_json |> member "style" |> to_int) 5;
  check_string "link payload url"
    (link_json |> member "url" |> to_string)
    "https://example.com";
  check_none "link payload custom_id"
    (link_json |> member "custom_id" |> to_string_option);
  let premium_json = Component.to_yojson premium in
  check_string "premium payload sku"
    (premium_json |> member "sku_id" |> to_string)
    "sku-1";
  check_string "primary payload label"
    (Component.to_yojson primary |> member "label" |> to_string)
    "Primary"

let test_button_validation () =
  is_error "button unknown style"
    (Component_builder.button ~style:(Component.Unknown 99) ~label:"Unknown"
       ~custom_id:"id" ())
  |> ignore;
  is_error "button missing label or emoji"
    (Component_builder.primary ~custom_id:"id" ())
  |> ignore;
  is_error "button missing custom_id"
    (Component_builder.button ~style:Component.Primary ~label:"Missing" ())
  |> ignore;
  is_error "button with url on primary"
    (Component_builder.button ~style:Component.Primary ~label:"Bad"
       ~custom_id:"id" ~url:"https://example.com" ())
  |> ignore;
  is_error "link missing url"
    (Component_builder.button ~style:Component.Link ~label:"Missing" ())
  |> ignore;
  is_error "link empty url" (Component_builder.link ~url:"" ~label:"Empty" ())
  |> ignore;
  is_error "link with custom_id"
    (Component_builder.button ~style:Component.Link ~label:"Bad"
       ~url:"https://example.com" ~custom_id:"id" ())
  |> ignore;
  is_error "premium missing sku"
    (Component_builder.button ~style:Component.Premium ~label:"Missing" ())
  |> ignore;
  is_error "premium with custom_id"
    (Component_builder.button ~style:Component.Premium ~label:"Bad"
       ~sku_id:"sku" ~custom_id:"id" ())
  |> ignore;
  is_error "button long label"
    (Component_builder.primary ~custom_id:"id" ~label:(String.make 81 'a') ())
  |> ignore;
  is_error "button long custom_id"
    (Component_builder.primary ~custom_id:(String.make 101 'a') ~label:"Bad" ())
  |> ignore

let select_components () =
  let emoji = emoji () in
  let option =
    Component_builder.select_option ~label:"One" ~value:"one"
      ~description:"The first" ~emoji ~default:true ()
    |> ok "select option"
  in
  check_string "select option label" option.Component.Select_option.label "One";
  check_string "select option value" option.Component.Select_option.value "one";
  check_string_opt "select option description"
    option.Component.Select_option.description (Some "The first");
  check_bool "select option default" option.Component.Select_option.default true;
  check_some "select option emoji" option.Component.Select_option.emoji;
  let user_default =
    Component_builder.user_default "user-1" |> ok "user default"
  in
  let role_default =
    Component_builder.role_default "role-1" |> ok "role default"
  in
  let channel_default =
    Component_builder.channel_default "channel-1" |> ok "channel default"
  in
  check_string "user default id"
    (Component.Default_value.id user_default)
    "user-1";
  check_that (Component.Default_value.type_ user_default = Component.User);
  check_that (Component.Default_value.type_ role_default = Component.Role);
  check_that (Component.Default_value.type_ channel_default = Component.Channel);
  let string_select =
    Component_builder.string_select ~custom_id:"string-select"
      ~options:[ option ] ~placeholder:"Pick one" ~min_values:0 ~max_values:1
      ~required:false ()
    |> ok "string select"
  in
  let user_select =
    Component_builder.user_select ~custom_id:"user-select"
      ~default_values:[ user_default ] ~min_values:1 ~max_values:2 ()
    |> ok "user select"
  in
  let role_select =
    Component_builder.role_select ~custom_id:"role-select"
      ~default_values:[ role_default ] ()
    |> ok "role select"
  in
  let mentionable_select =
    Component_builder.mentionable_select ~custom_id:"mentionable-select"
      ~default_values:[ user_default; role_default ]
      ()
    |> ok "mentionable select"
  in
  let channel_select =
    Component_builder.channel_select ~custom_id:"channel-select"
      ~default_values:[ channel_default ] ~channel_types:[ 0; 2 ] ()
    |> ok "channel select"
  in
  List.iter
    (fun (name, component) -> component_roundtrip name component)
    [
      ("string select roundtrip", string_select);
      ("user select roundtrip", user_select);
      ("role select roundtrip", role_select);
      ("mentionable select roundtrip", mentionable_select);
      ("channel select roundtrip", channel_select);
    ];
  let open Yojson.Safe.Util in
  let string_json = Component.to_yojson string_select in
  check_int "string select payload type"
    (string_json |> member "type" |> to_int)
    3;
  check_string "string select payload custom_id"
    (string_json |> member "custom_id" |> to_string)
    "string-select";
  check_int "string select payload options"
    (string_json |> member "options" |> to_list |> List.length)
    1;
  check_string "string select payload placeholder"
    (string_json |> member "placeholder" |> to_string)
    "Pick one";
  check_int "user select payload type"
    (Component.to_yojson user_select |> member "type" |> to_int)
    5;
  check_int "role select payload type"
    (Component.to_yojson role_select |> member "type" |> to_int)
    6;
  check_int "mentionable select payload type"
    (Component.to_yojson mentionable_select |> member "type" |> to_int)
    7;
  let channel_json = Component.to_yojson channel_select in
  check_int "channel select payload type"
    (channel_json |> member "type" |> to_int)
    8;
  check_int "channel select payload channel_types"
    (channel_json |> member "channel_types" |> to_list |> List.length)
    2

let test_select_validation () =
  is_error "select option empty label"
    (Component_builder.select_option ~label:"" ~value:"v" ())
  |> ignore;
  is_error "select option empty value"
    (Component_builder.select_option ~label:"l" ~value:"" ())
  |> ignore;
  is_error "select option long label"
    (Component_builder.select_option ~label:(String.make 101 'a') ~value:"v" ())
  |> ignore;
  is_error "select option long value"
    (Component_builder.select_option ~label:"l" ~value:(String.make 101 'a') ())
  |> ignore;
  is_error "select option long description"
    (Component_builder.select_option ~label:"l" ~value:"v"
       ~description:(String.make 101 'a') ())
  |> ignore;
  is_error "default value empty id"
    (Component_builder.default_value ~id:"" ~type_:Component.User ())
  |> ignore;
  is_error "default value unknown type"
    (Component_builder.default_value ~id:"id" ~type_:(Component.Unknown "thing")
       ())
  |> ignore;
  let option =
    Component_builder.select_option ~label:"One" ~value:"one" () |> ok "option"
  in
  is_error "string select no options"
    (Component_builder.string_select ~custom_id:"menu" ())
  |> ignore;
  is_error "string select too many options"
    (Component_builder.string_select ~custom_id:"menu"
       ~options:(List.init 26 (fun _ -> option))
       ())
  |> ignore;
  is_error "string select min exceeds max"
    (Component_builder.string_select ~custom_id:"menu" ~options:[ option ]
       ~min_values:2 ~max_values:1 ())
  |> ignore;
  is_error "string select max exceeds options"
    (Component_builder.string_select ~custom_id:"menu" ~options:[ option ]
       ~min_values:1 ~max_values:2 ())
  |> ignore;
  is_error "string select empty custom_id"
    (Component_builder.string_select ~custom_id:"" ~options:[ option ] ())
  |> ignore;
  is_error "string select long placeholder"
    (Component_builder.string_select ~custom_id:"menu" ~options:[ option ]
       ~placeholder:(String.make 151 'a') ())
  |> ignore;
  is_error "string select invalid raw option"
    (Component_builder.string_select ~custom_id:"menu"
       ~options:
         [
           {
             Component.Select_option.label = "";
             value = "v";
             description = None;
             emoji = None;
             default = false;
           };
         ]
       ())
  |> ignore;
  let role_default =
    Component_builder.role_default "role" |> ok "role default"
  in
  let user_default =
    Component_builder.user_default "user" |> ok "user default"
  in
  is_error "user select wrong default type"
    (Component_builder.user_select ~custom_id:"users"
       ~default_values:[ role_default ] ())
  |> ignore;
  is_error "channel select wrong default type"
    (Component_builder.channel_select ~custom_id:"channels"
       ~default_values:[ user_default ] ())
  |> ignore;
  is_error "user select too many defaults"
    (Component_builder.user_select ~custom_id:"users"
       ~default_values:
         (List.init 26 (fun index ->
              Component_builder.user_default (string_of_int index)
              |> ok "default"))
       ())
  |> ignore

let test_text_input () =
  let short =
    Component_builder.text_input ~custom_id:"name" ~label:"Name"
      ~style:Component.Short ~min_length:1 ~max_length:20 ~required:true
      ~value:"Alice" ~placeholder:"Your name" ()
    |> ok "short text input"
  in
  let paragraph =
    Component_builder.text_input ~custom_id:"bio" ~label:"Bio"
      ~style:Component.Paragraph ()
    |> ok "paragraph text input"
  in
  component_roundtrip "short text input roundtrip" short;
  component_roundtrip "paragraph text input roundtrip" paragraph;
  let open Yojson.Safe.Util in
  let short_json = Component.to_yojson short in
  check_int "text input payload type" (short_json |> member "type" |> to_int) 4;
  check_int "text input payload style"
    (short_json |> member "style" |> to_int)
    1;
  check_string "text input payload custom_id"
    (short_json |> member "custom_id" |> to_string)
    "name";
  check_string "text input payload label"
    (short_json |> member "label" |> to_string)
    "Name";
  check_int "text input payload min_length"
    (short_json |> member "min_length" |> to_int)
    1;
  check_int "paragraph style"
    (Component.to_yojson paragraph |> member "style" |> to_int)
    2

let test_text_input_validation () =
  is_error "text input unknown style"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:(Component.Unknown 9) ())
  |> ignore;
  is_error "text input empty custom_id"
    (Component_builder.text_input ~custom_id:"" ~label:"Label"
       ~style:Component.Short ())
  |> ignore;
  is_error "text input empty label"
    (Component_builder.text_input ~custom_id:"id" ~label:""
       ~style:Component.Short ())
  |> ignore;
  is_error "text input long label"
    (Component_builder.text_input ~custom_id:"id" ~label:(String.make 46 'a')
       ~style:Component.Short ())
  |> ignore;
  is_error "text input min exceeds max"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:Component.Short ~min_length:5 ~max_length:2 ())
  |> ignore;
  is_error "text input negative min"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:Component.Short ~min_length:(-1) ())
  |> ignore;
  is_error "text input max too large"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:Component.Short ~max_length:4001 ())
  |> ignore;
  is_error "text input value too long"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:Component.Short ~value:(String.make 4001 'a') ())
  |> ignore;
  is_error "text input placeholder too long"
    (Component_builder.text_input ~custom_id:"id" ~label:"Label"
       ~style:Component.Short ~placeholder:(String.make 101 'a') ())
  |> ignore

let button label id =
  Component_builder.primary ~custom_id:id ~label () |> ok "button"

let test_action_row () =
  let buttons =
    List.init 5 (fun index ->
        button (Printf.sprintf "B%d" index) (Printf.sprintf "id%d" index))
  in
  let row = Component_builder.action_row buttons |> ok "action row buttons" in
  component_roundtrip "action row buttons roundtrip" row;
  let open Yojson.Safe.Util in
  let row_json = Component.to_yojson row in
  check_int "action row payload type" (row_json |> member "type" |> to_int) 1;
  check_int "action row payload children"
    (row_json |> member "components" |> to_list |> List.length)
    5;
  let option =
    Component_builder.select_option ~label:"One" ~value:"one" () |> ok "option"
  in
  let select =
    Component_builder.string_select ~custom_id:"menu" ~options:[ option ] ()
    |> ok "select"
  in
  let select_row = Component_builder.action_row [ select ] |> ok "select row" in
  component_roundtrip "select action row roundtrip" select_row;
  let input =
    Component_builder.text_input ~custom_id:"name" ~label:"Name"
      ~style:Component.Short ()
    |> ok "text input"
  in
  let input_row =
    Component_builder.action_row [ input ] |> ok "text input row"
  in
  component_roundtrip "text input action row roundtrip" input_row

let test_action_row_validation () =
  is_error "action row empty" (Component_builder.action_row []) |> ignore;
  is_error "action row too many children"
    (Component_builder.action_row
       (List.init 6 (fun index -> button "B" (string_of_int index))))
  |> ignore;
  let option =
    Component_builder.select_option ~label:"One" ~value:"one" () |> ok "option"
  in
  let select =
    Component_builder.string_select ~custom_id:"menu" ~options:[ option ] ()
    |> ok "select"
  in
  let select_two =
    Component_builder.string_select ~custom_id:"menu-2" ~options:[ option ] ()
    |> ok "select two"
  in
  let input =
    Component_builder.text_input ~custom_id:"name" ~label:"Name"
      ~style:Component.Short ()
    |> ok "text input"
  in
  let inner_row =
    Component_builder.action_row [ button "B" "id" ] |> ok "inner row"
  in
  is_error "action row select with button"
    (Component_builder.action_row [ select; button "B" "id" ])
  |> ignore;
  is_error "action row two selects"
    (Component_builder.action_row [ select; select_two ])
  |> ignore;
  is_error "action row text input with button"
    (Component_builder.action_row [ input; button "B" "id" ])
  |> ignore;
  is_error "action row nested row" (Component_builder.action_row [ inner_row ])
  |> ignore

let modal_input custom_id label =
  Component_builder.text_input ~custom_id ~label ~style:Component.Short ()
  |> ok "modal text input"

let modal_row custom_id label =
  Component_builder.action_row [ modal_input custom_id label ]
  |> ok "modal action row"

let test_modal_builder () =
  let row_one = modal_row "name" "Name" in
  let row_two =
    Component_builder.text_input ~custom_id:"bio" ~label:"Bio"
      ~style:Component.Paragraph ()
    |> ok "bio input"
    |> fun input -> Component_builder.action_row [ input ] |> ok "bio row"
  in
  let modal =
    Component_builder.Modal.make ~custom_id:"profile-modal" ~title:"Profile"
      ~components:[ row_one; row_two ] ()
    |> ok "modal"
  in
  check_string "modal custom_id"
    (Component_builder.Modal.custom_id modal)
    "profile-modal";
  check_string "modal title" (Component_builder.Modal.title modal) "Profile";
  check_int "modal components"
    (List.length (Component_builder.Modal.components modal))
    2;
  let payload = Component_builder.Modal.to_yojson modal in
  let open Yojson.Safe.Util in
  check_string "modal payload custom_id"
    (payload |> member "custom_id" |> to_string)
    "profile-modal";
  check_string "modal payload title"
    (payload |> member "title" |> to_string)
    "Profile";
  check_int "modal payload components"
    (payload |> member "components" |> to_list |> List.length)
    2;
  let data = Interaction.Modal_data.of_yojson payload |> ok "modal data" in
  check_string "modal data custom_id"
    (Interaction.Modal_data.custom_id data)
    "profile-modal";
  check_bool "modal data components"
    (List.for_all2 Component.equal
       (Component_builder.Modal.components modal)
       (Interaction.Modal_data.components data))
    true

let test_modal_validation () =
  let row = modal_row "name" "Name" in
  is_error "modal no components"
    (Component_builder.Modal.make ~custom_id:"modal" ~title:"Title"
       ~components:[] ())
  |> ignore;
  is_error "modal too many components"
    (Component_builder.Modal.make ~custom_id:"modal" ~title:"Title"
       ~components:(List.init 6 (fun _ -> row))
       ())
  |> ignore;
  is_error "modal non-row component"
    (Component_builder.Modal.make ~custom_id:"modal" ~title:"Title"
       ~components:[ button "B" "id" ]
       ())
  |> ignore;
  is_error "modal row with button"
    (let action_row =
       Component_builder.action_row [ button "B" "id" ] |> ok "button row"
     in
     Component_builder.Modal.make ~custom_id:"modal" ~title:"Title"
       ~components:[ action_row ] ())
  |> ignore;
  is_error "modal row with two raw text inputs"
    (let first = modal_input "first" "First" in
     let second = modal_input "second" "Second" in
     Component_builder.Modal.make ~custom_id:"modal" ~title:"Title"
       ~components:[ Component.Action_row [ first; second ] ]
       ())
  |> ignore;
  is_error "modal empty custom_id"
    (Component_builder.Modal.make ~custom_id:"" ~title:"Title"
       ~components:[ row ] ())
  |> ignore;
  is_error "modal empty title"
    (Component_builder.Modal.make ~custom_id:"modal" ~title:""
       ~components:[ row ] ())
  |> ignore;
  is_error "modal long title"
    (Component_builder.Modal.make ~custom_id:"modal" ~title:(String.make 46 'a')
       ~components:[ row ] ())
  |> ignore

let () =
  test_embed_builder ();
  test_embed_validation ();
  test_button_builders ();
  test_button_validation ();
  select_components ();
  test_select_validation ();
  test_text_input ();
  test_text_input_validation ();
  test_action_row ();
  test_action_row_validation ();
  test_modal_builder ();
  test_modal_validation ();
  finish ()
