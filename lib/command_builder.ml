module type Command_builder = sig
  module Choice : sig
    type t = Application_command.Choice.t

    val string :
      ?name_localizations:(string * string) list ->
      name:string ->
      value:string ->
      unit ->
      (t, string) result

    val integer :
      ?name_localizations:(string * string) list ->
      name:string ->
      value:int ->
      unit ->
      (t, string) result

    val number :
      ?name_localizations:(string * string) list ->
      name:string ->
      value:float ->
      unit ->
      (t, string) result
  end

  module Option : sig
    type t = Application_command.Command_option.t

    val string :
      name:string ->
      description:string ->
      ?required:bool ->
      ?choices:Application_command.Choice.t list ->
      ?autocomplete:bool ->
      ?min_length:int ->
      ?max_length:int ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val integer :
      name:string ->
      description:string ->
      ?required:bool ->
      ?choices:Application_command.Choice.t list ->
      ?autocomplete:bool ->
      ?min_value:float ->
      ?max_value:float ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val number :
      name:string ->
      description:string ->
      ?required:bool ->
      ?choices:Application_command.Choice.t list ->
      ?autocomplete:bool ->
      ?min_value:float ->
      ?max_value:float ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val boolean :
      name:string ->
      description:string ->
      ?required:bool ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val user :
      name:string ->
      description:string ->
      ?required:bool ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val channel :
      name:string ->
      description:string ->
      ?required:bool ->
      ?channel_types:int list ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val role :
      name:string ->
      description:string ->
      ?required:bool ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val mentionable :
      name:string ->
      description:string ->
      ?required:bool ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val attachment :
      name:string ->
      description:string ->
      ?required:bool ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val sub_command :
      name:string ->
      description:string ->
      ?required:bool ->
      ?options:t list ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val sub_command_group :
      name:string ->
      description:string ->
      ?required:bool ->
      ?options:t list ->
      ?name_localizations:(string * string) list ->
      ?description_localizations:(string * string) list ->
      unit ->
      (t, string) result

    val validate : t -> (t, string) result
  end

  type t = Application_command.t

  val slash_command : name:string -> description:string -> unit -> t
  val user_command : name:string -> unit -> t
  val message_command : name:string -> unit -> t
  val name : string -> t -> t
  val description : string -> t -> t
  val guild : string -> t -> t
  val global : t -> t
  val default_member_permissions : Permission.t -> t -> t
  val dm_permission : bool -> t -> t
  val default_permission : bool -> t -> t
  val nsfw : bool -> t -> t
  val name_localizations : (string * string) list -> t -> t
  val description_localizations : (string * string) list -> t -> t
  val integration_types : int list -> t -> t
  val contexts : int list -> t -> t
  val add_option : Application_command.Command_option.t -> t -> t
  val add_options : Application_command.Command_option.t list -> t -> t
  val build : t -> (Application_command.t, string) result
  val to_yojson : t -> (Yojson.Safe.t, string) result
end

include (
  struct
    let ( let* ) = Result.bind

    let character_length (value : string) : int =
      let length = String.length value in
      let rec count index total =
        if index >= length then total
        else
          let byte = Char.code value.[index] in
          let width =
            if byte land 0x80 = 0 then 1
            else if byte land 0xE0 = 0xC0 then 2
            else if byte land 0xF0 = 0xE0 then 3
            else if byte land 0xF8 = 0xF0 then 4
            else 1
          in
          count (index + width) (total + 1)
      in
      count 0 0

    let check_required_length (field : string) (limit : int) (value : string) :
        (unit, string) result =
      let length = character_length value in
      if length = 0 then Error (field ^ " must not be empty")
      else if length > limit then
        Error (Printf.sprintf "%s must be at most %d characters" field limit)
      else Ok ()

    let check_max_length (field : string) (limit : int) (value : string) :
        (unit, string) result =
      if character_length value > limit then
        Error (Printf.sprintf "%s must be at most %d characters" field limit)
      else Ok ()

    let check_all (check : 'a -> ('b, string) result) (values : 'a list) :
        (unit, string) result =
      List.fold_left
        (fun result value ->
          let* () = result in
          let* _ = check value in
          Ok ())
        (Ok ()) values

    module Choice = struct
      type t = Application_command.Choice.t

      let string ?(name_localizations = []) ~(name : string) ~(value : string)
          () : (t, string) result =
        let* () = check_required_length "choice name" 100 name in
        let* () = check_max_length "string choice value" 100 value in
        Ok
          (Application_command.Choice.make ~name
             ~value:(Application_command.Choice.String value)
             ~name_localizations ())

      let integer ?(name_localizations = []) ~(name : string) ~(value : int) ()
          : (t, string) result =
        let* () = check_required_length "choice name" 100 name in
        Ok
          (Application_command.Choice.make ~name
             ~value:(Application_command.Choice.Integer value)
             ~name_localizations ())

      let number ?(name_localizations = []) ~(name : string) ~(value : float) ()
          : (t, string) result =
        let* () = check_required_length "choice name" 100 name in
        let* () =
          if Float.is_finite value then Ok ()
          else Error "number choice value must be finite"
        in
        Ok
          (Application_command.Choice.make ~name
             ~value:(Application_command.Choice.Number value)
             ~name_localizations ())
    end

    module Option = struct
      type t = Application_command.Command_option.t

      let validate_choice (option_type : int)
          (choice : Application_command.Choice.t) : (unit, string) result =
        let name = Application_command.Choice.name choice in
        let* () = check_required_length "choice name" 100 name in
        match (option_type, Application_command.Choice.value choice) with
        | 3, Application_command.Choice.String value ->
            check_max_length "string choice value" 100 value
        | 4, Application_command.Choice.Integer _ -> Ok ()
        | 10, Application_command.Choice.Integer _ -> Ok ()
        | 10, Application_command.Choice.Number value ->
            if Float.is_finite value then Ok ()
            else Error "number choice value must be finite"
        | 3, _ -> Error "string option choices must have string values"
        | 4, _ -> Error "integer option choices must have integer values"
        | 10, _ -> Error "number option choices must have numeric values"
        | _ ->
            Error
              "choices are only supported for string, integer, and number \
               options"

      let check_choices (option : t) : (unit, string) result =
        let* () =
          if
            option.choices <> [] && option.type_ <> 3 && option.type_ <> 4
            && option.type_ <> 10
          then
            Error
              "choices are only supported for string, integer, and number \
               options"
          else Ok ()
        in
        let* () =
          if List.length option.choices > 25 then
            Error "an option can have at most 25 choices"
          else Ok ()
        in
        check_all (validate_choice option.type_) option.choices

      let check_autocomplete (option : t) : (unit, string) result =
        match option.autocomplete with
        | Some true
          when option.type_ <> 3 && option.type_ <> 4 && option.type_ <> 10 ->
            Error
              "autocomplete is only supported for string, integer, and number \
               options"
        | Some true when option.choices <> [] ->
            Error "autocomplete cannot be combined with choices"
        | _ -> Ok ()

      let check_channel_types (option : t) : (unit, string) result =
        if option.channel_types <> [] && option.type_ <> 7 then
          Error "channel_types are only supported for channel options"
        else Ok ()

      let check_lengths (option : t) : (unit, string) result =
        let* () =
          if
            option.type_ <> 3
            && (option.min_length <> None || option.max_length <> None)
          then
            Error
              "min_length and max_length are only supported for string options"
          else Ok ()
        in
        let* () =
          match option.min_length with
          | Some value when value < 0 || value > 6000 ->
              Error "min_length must be between 0 and 6000"
          | _ -> Ok ()
        in
        let* () =
          match option.max_length with
          | Some value when value < 1 || value > 6000 ->
              Error "max_length must be between 1 and 6000"
          | _ -> Ok ()
        in
        match (option.min_length, option.max_length) with
        | Some minimum, Some maximum when minimum > maximum ->
            Error "min_length must not exceed max_length"
        | _ -> Ok ()

      let check_values (option : t) : (unit, string) result =
        let* () =
          if
            option.type_ <> 4 && option.type_ <> 10
            && (option.min_value <> None || option.max_value <> None)
          then
            Error
              "min_value and max_value are only supported for integer and \
               number options"
          else Ok ()
        in
        let* () =
          match option.min_value with
          | Some value when not (Float.is_finite value) ->
              Error "min_value must be finite"
          | _ -> Ok ()
        in
        let* () =
          match option.max_value with
          | Some value when not (Float.is_finite value) ->
              Error "max_value must be finite"
          | _ -> Ok ()
        in
        match (option.min_value, option.max_value) with
        | Some minimum, Some maximum when minimum > maximum ->
            Error "min_value must not exceed max_value"
        | _ -> Ok ()

      let rec validate (option : t) : (t, string) result =
        let* () = check_required_length "option name" 32 option.name in
        let* () =
          check_required_length "option description" 100 option.description
        in
        let* () =
          match option.type_ with
          | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 -> Ok ()
          | value -> Error (Printf.sprintf "unsupported option type %d" value)
        in
        let* () =
          if List.length option.options > 25 then
            Error "an option can have at most 25 nested options"
          else Ok ()
        in
        let* () =
          match option.type_ with
          | 1 ->
              if
                List.exists
                  (fun (nested : t) -> nested.type_ = 1 || nested.type_ = 2)
                  option.options
              then
                Error
                  "subcommand options cannot contain subcommands or subcommand \
                   groups"
              else Ok ()
          | 2 ->
              let* () =
                if option.options = [] then
                  Error "subcommand group must contain at least one subcommand"
                else Ok ()
              in
              if
                List.exists
                  (fun (nested : t) -> nested.type_ <> 1)
                  option.options
              then Error "subcommand group can only contain subcommands"
              else Ok ()
          | _ ->
              if option.options <> [] then
                Error
                  "nested options are only supported for subcommands and \
                   subcommand groups"
              else Ok ()
        in
        let* () = check_choices option in
        let* () = check_autocomplete option in
        let* () = check_channel_types option in
        let* () = check_lengths option in
        let* () = check_values option in
        let* () = check_all validate option.options in
        Ok option

      let make ~(type_ : int) ~(name : string) ~(description : string) ?required
          ?(choices = []) ?(options = []) ?(channel_types = []) ?min_value
          ?max_value ?min_length ?max_length ?autocomplete
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        let option =
          Application_command.Command_option.make ~type_ ~name ~description
            ?required ~choices ~options ~channel_types ?min_value ?max_value
            ?min_length ?max_length ?autocomplete ~name_localizations
            ~description_localizations ()
        in
        validate option

      let string ~(name : string) ~(description : string) ?required
          ?(choices = []) ?autocomplete ?min_length ?max_length
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:3 ~name ~description ?required ~choices ?autocomplete
          ?min_length ?max_length ~name_localizations ~description_localizations
          ()

      let integer ~(name : string) ~(description : string) ?required
          ?(choices = []) ?autocomplete ?min_value ?max_value
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:4 ~name ~description ?required ~choices ?autocomplete
          ?min_value ?max_value ~name_localizations ~description_localizations
          ()

      let number ~(name : string) ~(description : string) ?required
          ?(choices = []) ?autocomplete ?min_value ?max_value
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:10 ~name ~description ?required ~choices ?autocomplete
          ?min_value ?max_value ~name_localizations ~description_localizations
          ()

      let boolean ~(name : string) ~(description : string) ?required
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:5 ~name ~description ?required ~name_localizations
          ~description_localizations ()

      let user ~(name : string) ~(description : string) ?required
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:6 ~name ~description ?required ~name_localizations
          ~description_localizations ()

      let channel ~(name : string) ~(description : string) ?required
          ?(channel_types = []) ?(name_localizations = [])
          ?(description_localizations = []) () : (t, string) result =
        make ~type_:7 ~name ~description ?required ~channel_types
          ~name_localizations ~description_localizations ()

      let role ~(name : string) ~(description : string) ?required
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:8 ~name ~description ?required ~name_localizations
          ~description_localizations ()

      let mentionable ~(name : string) ~(description : string) ?required
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:9 ~name ~description ?required ~name_localizations
          ~description_localizations ()

      let attachment ~(name : string) ~(description : string) ?required
          ?(name_localizations = []) ?(description_localizations = []) () :
          (t, string) result =
        make ~type_:11 ~name ~description ?required ~name_localizations
          ~description_localizations ()

      let sub_command ~(name : string) ~(description : string) ?required
          ?(options = []) ?(name_localizations = [])
          ?(description_localizations = []) () : (t, string) result =
        make ~type_:1 ~name ~description ?required ~options ~name_localizations
          ~description_localizations ()

      let sub_command_group ~(name : string) ~(description : string) ?required
          ?(options = []) ?(name_localizations = [])
          ?(description_localizations = []) () : (t, string) result =
        make ~type_:2 ~name ~description ?required ~options ~name_localizations
          ~description_localizations ()
    end

    type t = Application_command.t

    let slash_command ~(name : string) ~(description : string) () : t =
      Application_command.make ~name ~description
        ~type_:Application_command.Chat_input ()

    let user_command ~(name : string) () : t =
      Application_command.make ~name ~description:""
        ~type_:Application_command.User ()

    let message_command ~(name : string) () : t =
      Application_command.make ~name ~description:""
        ~type_:Application_command.Message ()

    let name (value : string) (command : t) : t = { command with name = value }

    let description (value : string) (command : t) : t =
      { command with description = value }

    let guild (guild_id : string) (command : t) : t =
      { command with guild_id = Some guild_id }

    let global (command : t) : t = { command with guild_id = None }

    let default_member_permissions (permissions : Permission.t) (command : t) :
        t =
      { command with default_member_permissions = Some permissions }

    let dm_permission (value : bool) (command : t) : t =
      { command with dm_permission = Some value }

    let default_permission (value : bool) (command : t) : t =
      { command with default_permission = Some value }

    let nsfw (value : bool) (command : t) : t =
      { command with nsfw = Some value }

    let name_localizations (localizations : (string * string) list)
        (command : t) : t =
      { command with name_localizations = localizations }

    let description_localizations (localizations : (string * string) list)
        (command : t) : t =
      { command with description_localizations = localizations }

    let integration_types (types : int list) (command : t) : t =
      { command with integration_types = types }

    let contexts (values : int list) (command : t) : t =
      { command with contexts = values }

    let add_option (option : Application_command.Command_option.t) (command : t)
        : t =
      { command with options = command.options @ [ option ] }

    let add_options (options : Application_command.Command_option.t list)
        (command : t) : t =
      { command with options = command.options @ options }

    let is_subcommand_option (option : Application_command.Command_option.t) :
        bool =
      option.type_ = 1 || option.type_ = 2

    let validate_command (command : t) : (Application_command.t, string) result
        =
      let* () = check_required_length "command name" 32 command.name in
      let* () =
        match command.type_ with
        | Application_command.Chat_input ->
            check_required_length "command description" 100 command.description
        | Application_command.User | Application_command.Message ->
            if command.description = "" then Ok ()
            else Error "context menu commands must have an empty description"
        | Application_command.Unknown value ->
            Error (Printf.sprintf "unsupported command type %d" value)
      in
      let* () =
        match command.guild_id with
        | Some "" -> Error "guild_id must not be empty"
        | _ -> Ok ()
      in
      match command.type_ with
      | Application_command.Chat_input ->
          let* () =
            if List.length command.options > 25 then
              Error "a command can have at most 25 options"
            else Ok ()
          in
          let* () = check_all Option.validate command.options in
          let has_subcommands =
            List.exists is_subcommand_option command.options
          in
          let has_other_options =
            List.exists
              (fun option -> not (is_subcommand_option option))
              command.options
          in
          if has_subcommands && has_other_options then
            Error "subcommands cannot be mixed with other option types"
          else Ok command
      | Application_command.User | Application_command.Message ->
          if command.options <> [] then
            Error "context menu commands cannot have options"
          else Ok command
      | Application_command.Unknown value ->
          Error (Printf.sprintf "unsupported command type %d" value)

    let build (command : t) : (Application_command.t, string) result =
      validate_command command

    let to_yojson (command : t) : (Yojson.Safe.t, string) result =
      let* command = validate_command command in
      Ok (Application_command.to_yojson command)
  end :
    Command_builder)
