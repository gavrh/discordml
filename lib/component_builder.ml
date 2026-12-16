module type Component_builder = sig
  val select_option :
    ?description:string ->
    ?emoji:Emoji.t ->
    ?default:bool ->
    label:string ->
    value:string ->
    unit ->
    (Component.Select_option.t, string) result

  val default_value :
    id:string ->
    type_:Component.default_value_type ->
    unit ->
    (Component.Default_value.t, string) result

  val user_default : string -> (Component.Default_value.t, string) result
  val role_default : string -> (Component.Default_value.t, string) result
  val channel_default : string -> (Component.Default_value.t, string) result

  val button :
    style:Component.button_style ->
    ?label:string ->
    ?emoji:Emoji.t ->
    ?custom_id:string ->
    ?url:string ->
    ?disabled:bool ->
    ?sku_id:string ->
    unit ->
    (Component.t, string) result

  val primary :
    ?label:string ->
    ?emoji:Emoji.t ->
    custom_id:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val secondary :
    ?label:string ->
    ?emoji:Emoji.t ->
    custom_id:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val success :
    ?label:string ->
    ?emoji:Emoji.t ->
    custom_id:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val danger :
    ?label:string ->
    ?emoji:Emoji.t ->
    custom_id:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val link :
    ?label:string ->
    ?emoji:Emoji.t ->
    url:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val premium :
    ?label:string ->
    ?emoji:Emoji.t ->
    sku_id:string ->
    ?disabled:bool ->
    unit ->
    (Component.t, string) result

  val string_select :
    custom_id:string ->
    ?options:Component.Select_option.t list ->
    ?placeholder:string ->
    ?min_values:int ->
    ?max_values:int ->
    ?disabled:bool ->
    ?required:bool ->
    unit ->
    (Component.t, string) result

  val user_select :
    custom_id:string ->
    ?default_values:Component.Default_value.t list ->
    ?placeholder:string ->
    ?min_values:int ->
    ?max_values:int ->
    ?disabled:bool ->
    ?required:bool ->
    unit ->
    (Component.t, string) result

  val role_select :
    custom_id:string ->
    ?default_values:Component.Default_value.t list ->
    ?placeholder:string ->
    ?min_values:int ->
    ?max_values:int ->
    ?disabled:bool ->
    ?required:bool ->
    unit ->
    (Component.t, string) result

  val mentionable_select :
    custom_id:string ->
    ?default_values:Component.Default_value.t list ->
    ?placeholder:string ->
    ?min_values:int ->
    ?max_values:int ->
    ?disabled:bool ->
    ?required:bool ->
    unit ->
    (Component.t, string) result

  val channel_select :
    custom_id:string ->
    ?default_values:Component.Default_value.t list ->
    ?channel_types:int list ->
    ?placeholder:string ->
    ?min_values:int ->
    ?max_values:int ->
    ?disabled:bool ->
    ?required:bool ->
    unit ->
    (Component.t, string) result

  val text_input :
    custom_id:string ->
    label:string ->
    style:Component.text_input_style ->
    ?min_length:int ->
    ?max_length:int ->
    ?required:bool ->
    ?value:string ->
    ?placeholder:string ->
    unit ->
    (Component.t, string) result

  val action_row : Component.t list -> (Component.t, string) result

  module Modal : sig
    type t = {
      custom_id : string;
      title : string;
      components : Component.t list;
    }

    val make :
      custom_id:string ->
      title:string ->
      components:Component.t list ->
      unit ->
      (t, string) result

    val custom_id : t -> string
    val title : t -> string
    val components : t -> Component.t list
    val to_yojson : t -> Yojson.Safe.t
  end
end

include (
  struct
    let ( let* ) = Result.bind

    let check_required (name : string) (limit : int) (value : string) :
        (unit, string) result =
      if String.length value = 0 then Error (name ^ " must not be empty")
      else if String.length value > limit then
        Error (Printf.sprintf "%s must be at most %d characters" name limit)
      else Ok ()

    let check_optional (name : string) (limit : int) (value : string option) :
        (unit, string) result =
      match value with
      | Some value when String.length value > limit ->
          Error (Printf.sprintf "%s must be at most %d characters" name limit)
      | _ -> Ok ()

    let check_all (check : 'a -> (unit, string) result) (values : 'a list) :
        (unit, string) result =
      List.fold_left
        (fun result value ->
          let* () = result in
          check value)
        (Ok ()) values

    let select_option ?description ?emoji ?(default = false) ~(label : string)
        ~(value : string) () : (Component.Select_option.t, string) result =
      let* () = check_required "select option label" 100 label in
      let* () = check_required "select option value" 100 value in
      let* () = check_optional "select option description" 100 description in
      Ok { Component.Select_option.label; value; description; emoji; default }

    let default_value ~(id : string) ~(type_ : Component.default_value_type) ()
        : (Component.Default_value.t, string) result =
      let* () = check_required "default value id" 100 id in
      match type_ with
      | Component.Unknown _ -> Error "default value type must be a known type"
      | Component.User | Component.Role | Component.Channel ->
          Ok { Component.Default_value.id; type_ }

    let user_default (id : string) : (Component.Default_value.t, string) result
        =
      default_value ~id ~type_:Component.User ()

    let role_default (id : string) : (Component.Default_value.t, string) result
        =
      default_value ~id ~type_:Component.Role ()

    let channel_default (id : string) :
        (Component.Default_value.t, string) result =
      default_value ~id ~type_:Component.Channel ()

    let check_known_button_style (style : Component.button_style) :
        (unit, string) result =
      match style with
      | Component.Primary | Component.Secondary | Component.Success
      | Component.Danger | Component.Link | Component.Premium ->
          Ok ()
      | Component.Unknown _ -> Error "button style must be a known style"

    let check_button_url (url : string option) : (unit, string) result =
      match url with
      | None -> Error "link button url is required"
      | Some url when String.length url = 0 ->
          Error "link button url must not be empty"
      | Some url when String.length url > 2048 ->
          Error "link button url must be at most 2048 characters"
      | Some _ -> Ok ()

    let check_button_id (name : string) (value : string option) :
        (unit, string) result =
      match value with
      | None -> Error (name ^ " is required")
      | Some value -> check_required name 100 value

    let button ~(style : Component.button_style) ?label ?emoji ?custom_id ?url
        ?(disabled = false) ?sku_id () : (Component.t, string) result =
      let* () = check_known_button_style style in
      let* () =
        match label with
        | None -> Ok ()
        | Some label -> check_required "button label" 80 label
      in
      let* () =
        match (label, emoji) with
        | None, None -> Error "button must have a label or emoji"
        | _ -> Ok ()
      in
      let* () =
        match style with
        | Component.Link ->
            let* () = check_button_url url in
            let* () =
              if Option.is_some custom_id then
                Error "link button must not have custom_id"
              else Ok ()
            in
            if Option.is_some sku_id then
              Error "link button must not have sku_id"
            else Ok ()
        | Component.Premium ->
            let* () = check_button_id "button sku_id" sku_id in
            let* () =
              if Option.is_some custom_id then
                Error "premium button must not have custom_id"
              else Ok ()
            in
            if Option.is_some url then Error "premium button must not have url"
            else Ok ()
        | Component.Primary | Component.Secondary | Component.Success
        | Component.Danger ->
            let* () = check_button_id "button custom_id" custom_id in
            let* () =
              if Option.is_some url then
                Error "button with custom_id must not have url"
              else Ok ()
            in
            if Option.is_some sku_id then
              Error "button with custom_id must not have sku_id"
            else Ok ()
        | Component.Unknown _ -> Error "button style must be a known style"
      in
      Ok
        (Component.Button
           { style; label; emoji; custom_id; url; disabled; sku_id })

    let primary ?label ?emoji ~custom_id ?disabled () =
      button ~style:Component.Primary ?label ?emoji ~custom_id ?disabled ()

    let secondary ?label ?emoji ~custom_id ?disabled () =
      button ~style:Component.Secondary ?label ?emoji ~custom_id ?disabled ()

    let success ?label ?emoji ~custom_id ?disabled () =
      button ~style:Component.Success ?label ?emoji ~custom_id ?disabled ()

    let danger ?label ?emoji ~custom_id ?disabled () =
      button ~style:Component.Danger ?label ?emoji ~custom_id ?disabled ()

    let link ?label ?emoji ~url ?disabled () =
      button ~style:Component.Link ?label ?emoji ~url ?disabled ()

    let premium ?label ?emoji ~sku_id ?disabled () =
      button ~style:Component.Premium ?label ?emoji ~sku_id ?disabled ()

    let validate_select_option (option : Component.Select_option.t) :
        (unit, string) result =
      let* () = check_required "select option label" 100 option.label in
      let* () = check_required "select option value" 100 option.value in
      check_optional "select option description" 100 option.description

    let validate_default_value (value : Component.Default_value.t) :
        (unit, string) result =
      let* () = check_required "default value id" 100 value.id in
      match value.type_ with
      | Component.Unknown _ -> Error "default value type must be a known type"
      | Component.User | Component.Role | Component.Channel -> Ok ()

    let default_type_supported (select_type : int)
        (value_type : Component.default_value_type) : bool =
      match (select_type, value_type) with
      | 5, Component.User -> true
      | 6, Component.Role -> true
      | 7, Component.User | 7, Component.Role -> true
      | 8, Component.Channel -> true
      | _ -> false

    let build_select ~(select_type : int)
        ~(wrap : Component.Select.t -> Component.t) ~(custom_id : string)
        ?(options = []) ?placeholder ?(min_values = 1) ?(max_values = 1)
        ?(disabled = false) ?required ?(channel_types = [])
        ?(default_values = []) () : (Component.t, string) result =
      let* () = check_required "select custom_id" 100 custom_id in
      let* () = check_optional "select placeholder" 150 placeholder in
      let* () =
        if select_type = 3 then
          if options = [] then
            Error "string select must have at least one option"
          else if List.length options > 25 then
            Error "string select must have at most 25 options"
          else Ok ()
        else if options <> [] then
          Error "options are only supported for string selects"
        else Ok ()
      in
      let* () = check_all validate_select_option options in
      let* () =
        if min_values < 0 || min_values > 25 then
          Error "select min_values must be between 0 and 25"
        else Ok ()
      in
      let* () =
        if max_values < 1 || max_values > 25 then
          Error "select max_values must be between 1 and 25"
        else Ok ()
      in
      let* () =
        if min_values > max_values then
          Error "select min_values must not exceed max_values"
        else Ok ()
      in
      let* () =
        if List.length default_values > 25 then
          Error "select default_values must be at most 25"
        else Ok ()
      in
      let* () =
        if select_type = 3 && default_values <> [] then
          Error "default_values are not supported for string selects"
        else Ok ()
      in
      let* () = check_all validate_default_value default_values in
      let* () =
        check_all
          (fun (value : Component.Default_value.t) ->
            if default_type_supported select_type value.type_ then Ok ()
            else
              Error "default value type is not supported for this select type")
          default_values
      in
      let* () =
        if select_type = 3 then
          let option_count = List.length options in
          if max_values > option_count then
            Error "select max_values must not exceed the number of options"
          else if min_values > option_count then
            Error "select min_values must not exceed the number of options"
          else Ok ()
        else Ok ()
      in
      let* () =
        if select_type <> 8 && channel_types <> [] then
          Error "channel_types are only supported for channel selects"
        else Ok ()
      in
      Ok
        (wrap
           {
             Component.Select.custom_id;
             options;
             placeholder;
             min_values;
             max_values;
             disabled;
             required;
             channel_types;
             default_values;
           })

    let string_select ~custom_id ?options ?placeholder ?min_values ?max_values
        ?disabled ?required () =
      build_select ~select_type:3
        ~wrap:(fun select -> Component.String_select select)
        ~custom_id ?options ?placeholder ?min_values ?max_values ?disabled
        ?required ()

    let user_select ~custom_id ?default_values ?placeholder ?min_values
        ?max_values ?disabled ?required () =
      build_select ~select_type:5
        ~wrap:(fun select -> Component.User_select select)
        ~custom_id ?default_values ?placeholder ?min_values ?max_values
        ?disabled ?required ()

    let role_select ~custom_id ?default_values ?placeholder ?min_values
        ?max_values ?disabled ?required () =
      build_select ~select_type:6
        ~wrap:(fun select -> Component.Role_select select)
        ~custom_id ?default_values ?placeholder ?min_values ?max_values
        ?disabled ?required ()

    let mentionable_select ~custom_id ?default_values ?placeholder ?min_values
        ?max_values ?disabled ?required () =
      build_select ~select_type:7
        ~wrap:(fun select -> Component.Mentionable_select select)
        ~custom_id ?default_values ?placeholder ?min_values ?max_values
        ?disabled ?required ()

    let channel_select ~custom_id ?default_values ?channel_types ?placeholder
        ?min_values ?max_values ?disabled ?required () =
      build_select ~select_type:8
        ~wrap:(fun select -> Component.Channel_select select)
        ~custom_id ?default_values ?channel_types ?placeholder ?min_values
        ?max_values ?disabled ?required ()

    let text_input ~(custom_id : string) ~(label : string)
        ~(style : Component.text_input_style) ?min_length ?max_length ?required
        ?value ?placeholder () : (Component.t, string) result =
      let* () = check_required "text input custom_id" 100 custom_id in
      let* () = check_required "text input label" 45 label in
      let* () =
        match style with
        | Component.Short | Component.Paragraph -> Ok ()
        | Component.Unknown _ ->
            Error "text input style must be Short or Paragraph"
      in
      let* () =
        match min_length with
        | Some length when length < 0 || length > 4000 ->
            Error "text input min_length must be between 0 and 4000"
        | _ -> Ok ()
      in
      let* () =
        match max_length with
        | Some length when length < 1 || length > 4000 ->
            Error "text input max_length must be between 1 and 4000"
        | _ -> Ok ()
      in
      let* () =
        match (min_length, max_length) with
        | Some minimum, Some maximum when minimum > maximum ->
            Error "text input min_length must not exceed max_length"
        | _ -> Ok ()
      in
      let* () =
        match value with
        | Some value when String.length value > 4000 ->
            Error "text input value must be at most 4000 characters"
        | _ -> Ok ()
      in
      let* () = check_optional "text input placeholder" 100 placeholder in
      Ok
        (Component.Text_input
           {
             custom_id;
             style;
             label;
             min_length;
             max_length;
             required;
             value;
             placeholder;
           })

    let is_select = function
      | Component.String_select _ | Component.User_select _
      | Component.Role_select _ | Component.Mentionable_select _
      | Component.Channel_select _ ->
          true
      | _ -> false

    let is_text_input = function Component.Text_input _ -> true | _ -> false

    let is_row_child = function
      | Component.Button _ | Component.String_select _ | Component.User_select _
      | Component.Role_select _ | Component.Mentionable_select _
      | Component.Channel_select _ | Component.Text_input _ ->
          true
      | _ -> false

    let action_row (components : Component.t list) :
        (Component.t, string) result =
      let count = List.length components in
      let* () =
        if count = 0 then Error "action row must contain at least one component"
        else if count > 5 then
          Error "action row must contain at most 5 components"
        else Ok ()
      in
      let* () =
        if
          List.exists (fun component -> not (is_row_child component)) components
        then Error "action row contains an unsupported component"
        else Ok ()
      in
      let* () =
        if List.exists is_select components && count > 1 then
          Error "action row with a select menu must contain only that component"
        else Ok ()
      in
      let* () =
        if List.exists is_text_input components && count > 1 then
          Error "action row with a text input must contain only that component"
        else Ok ()
      in
      Ok (Component.Action_row components)

    module Modal = struct
      type t = {
        custom_id : string;
        title : string;
        components : Component.t list;
      }

      let custom_id (modal : t) : string = modal.custom_id
      let title (modal : t) : string = modal.title
      let components (modal : t) : Component.t list = modal.components

      let validate_component = function
        | Component.Action_row [ Component.Text_input _ ] -> Ok ()
        | Component.Action_row _ ->
            Error "modal action row must contain exactly one text input"
        | _ -> Error "modal components must be action rows"

      let make ~(custom_id : string) ~(title : string)
          ~(components : Component.t list) () : (t, string) result =
        let* () = check_required "modal custom_id" 100 custom_id in
        let* () = check_required "modal title" 45 title in
        let* () =
          if components = [] then
            Error "modal must contain at least one component"
          else if List.length components > 5 then
            Error "modal must contain at most 5 components"
          else Ok ()
        in
        let* () = check_all validate_component components in
        Ok { custom_id; title; components }

      let to_yojson (modal : t) : Yojson.Safe.t =
        `Assoc
          [
            ("custom_id", `String modal.custom_id);
            ("title", `String modal.title);
            ("components", `List (List.map Component.to_yojson modal.components));
          ]
    end
  end :
    Component_builder)
