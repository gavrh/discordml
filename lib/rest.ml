module type Rest = sig
  type t
  type meth = Get | Post | Put | Patch | Delete

  type gateway_info = {
    url : string;
    shards : int;
    max_concurrency : int;
    sessions_remaining : int;
    sessions_reset_after : float;
  }

  type error =
    | Http of {
        status : int;
        method_ : string;
        path : string;
        headers : (string * string) list;
        body : string;
      }
    | Rate_limited of {
        retry_after : float;
        global : bool;
        scope : string option;
      }
    | Timeout of { method_ : string; path : string }
    | Network of { method_ : string; path : string; message : string }

  exception Error of error

  type response = {
    status : int;
    headers : (string * string) list;
    body : string;
    retry_after : float option;
  }

  type observation = {
    method_ : string;
    path : string;
    status : int option;
    rate_limit_headers : (string * string) list;
    duration : float;
  }

  type rate_limit_snapshot = {
    remaining : int option;
    reset : float option;
    wait : float;
    global : bool;
  }

  val create :
    ?endpoint:string ->
    ?timeout:float ->
    ?pooling:bool ->
    ?max_connections:int ->
    ?idle_timeout:float ->
    sw:Eio.Switch.t ->
    net:'a Eio.Net.t ->
    clock:'b Eio.Time.clock ->
    token:string ->
    unit ->
    t

  val endpoint : t -> string
  val set_timeout : t -> float -> unit
  val timeout : t -> float
  val pooling : t -> bool
  val max_connections : t -> int
  val idle_timeout : t -> float
  val set_observer : t -> (observation -> unit) option -> unit

  val request :
    t ->
    ?headers:(string * string) list ->
    ?body:string ->
    ?files:(string * string * string option) list ->
    ?file_field:string ->
    ?content_type:string ->
    ?authorization:string ->
    ?timeout:float ->
    meth ->
    string ->
    int * string

  val request_response :
    t ->
    ?headers:(string * string) list ->
    ?body:string ->
    ?files:(string * string * string option) list ->
    ?file_field:string ->
    ?content_type:string ->
    ?authorization:string ->
    ?timeout:float ->
    meth ->
    string ->
    response

  val request_result :
    t ->
    ?headers:(string * string) list ->
    ?body:string ->
    ?files:(string * string * string option) list ->
    ?file_field:string ->
    ?content_type:string ->
    ?authorization:string ->
    ?timeout:float ->
    meth ->
    string ->
    (response, error) result

  val catch : (unit -> 'a) -> ('a, error) result
  val route_key : meth -> string -> string
  val wait_time : t -> meth -> string -> float
  val rate_limit : t -> meth -> string -> rate_limit_snapshot
  val gateway_bot : t -> gateway_info
end

include (
  struct
    type meth = Get | Post | Put | Patch | Delete

    type gateway_info = {
      url : string;
      shards : int;
      max_concurrency : int;
      sessions_remaining : int;
      sessions_reset_after : float;
    }

    type error =
      | Http of {
          status : int;
          method_ : string;
          path : string;
          headers : (string * string) list;
          body : string;
        }
      | Rate_limited of {
          retry_after : float;
          global : bool;
          scope : string option;
        }
      | Timeout of { method_ : string; path : string }
      | Network of { method_ : string; path : string; message : string }

    exception Error of error

    type response = {
      status : int;
      headers : (string * string) list;
      body : string;
      retry_after : float option;
    }

    type observation = {
      method_ : string;
      path : string;
      status : int option;
      rate_limit_headers : (string * string) list;
      duration : float;
    }

    type rate_limit_snapshot = {
      remaining : int option;
      reset : float option;
      wait : float;
      global : bool;
    }

    type t = {
      http : P_http.t;
      rate_limit : P_rate_limit.t;
      mutable timeout : float;
      mutable observer : (observation -> unit) option;
    }

    let create ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
        ~(sw : Eio.Switch.t) ~(net : 'a Eio.Net.t) ~(clock : 'b Eio.Time.clock)
        ~(token : string) () : t =
      let http =
        P_http.create ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
          ~sw ~net ~clock ~token ()
      in
      let timeout = http.default_timeout in
      let rate_limit =
        P_rate_limit.create
          ~sleep:(fun d -> Eio.Time.sleep clock d)
          ~now:(fun () -> Eio.Time.now clock)
      in
      { http; rate_limit; timeout; observer = None }

    let endpoint (t : t) : string = t.http.endpoint
    let set_timeout (t : t) (timeout : float) : unit = t.timeout <- timeout
    let timeout (t : t) : float = t.timeout
    let pooling (t : t) : bool = t.http.pooling
    let max_connections (t : t) : int = t.http.max_connections
    let idle_timeout (t : t) : float = t.http.idle_timeout

    let set_observer (t : t) (observer : (observation -> unit) option) : unit =
      t.observer <- observer

    let meth_name = function
      | Get -> "GET"
      | Post -> "POST"
      | Put -> "PUT"
      | Patch -> "PATCH"
      | Delete -> "DELETE"

    let route_key (meth : meth) (path : string) : string =
      P_rate_limit.route_key ~meth:(meth_name meth) path

    let rate_limit_headers (headers : Http.Header.t) : (string * string) list =
      Http.Header.to_list headers
      |> List.filter (fun (name, _) ->
          let name = String.lowercase_ascii name in
          String.starts_with ~prefix:"x-ratelimit-" name || name = "retry-after")

    let float_header (headers : Http.Header.t) (name : string) : float option =
      match Http.Header.get headers name with
      | Some value -> float_of_string_opt value
      | None -> None

    let notify (t : t) ~(method_ : string) ~(path : string)
        ~(status : int option) (headers : Http.Header.t) ~(duration : float) :
        unit =
      match t.observer with
      | None -> ()
      | Some observer -> (
          let observation =
            {
              method_;
              path;
              status;
              rate_limit_headers = rate_limit_headers headers;
              duration;
            }
          in
          try observer observation with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | _ -> ())

    let request_response (t : t) ?headers ?body ?files ?file_field ?content_type
        ?authorization ?timeout (meth : meth) (path : string) : response =
      let method_name = meth_name meth in
      let route = route_key meth path in
      let request_timeout = Option.value timeout ~default:t.timeout in
      let rec attempt n =
        let wait = P_rate_limit.global_wait t.rate_limit in
        if wait > 0. then P_rate_limit.sleep t.rate_limit wait;
        let bucket = P_rate_limit.reserve t.rate_limit route in
        let started = P_http.now t.http in
        let result =
          try
            P_http.send t.http ?headers ?body ?files ?file_field ?content_type
              ?authorization ~timeout:request_timeout ~meth:method_name path
          with exn ->
            P_rate_limit.finish t.rate_limit route bucket
              (Http.Header.of_list []);
            raise exn
        in
        match result with
        | Error failure -> (
            P_rate_limit.finish t.rate_limit route bucket
              (Http.Header.of_list []);
            let duration = P_http.now t.http -. started in
            notify t ~method_:method_name ~path ~status:None
              (Http.Header.of_list []) ~duration;
            match failure with
            | P_http.Timeout ->
                raise (Error (Timeout { method_ = method_name; path }))
            | P_http.Network { message; _ } ->
                raise (Error (Network { method_ = method_name; path; message }))
            )
        | Ok (resp, body) ->
            let resp_headers = Http.Response.headers resp in
            P_rate_limit.finish t.rate_limit route bucket resp_headers;
            let status = Http.Status.to_int (Http.Response.status resp) in
            let duration = P_http.now t.http -. started in
            notify t ~method_:method_name ~path ~status:(Some status)
              resp_headers ~duration;
            if status = 429 && n < 3 then begin
              let delay = P_rate_limit.retry_after resp_headers in
              (match Http.Header.get resp_headers "x-ratelimit-scope" with
              | Some "global" -> P_rate_limit.set_global t.rate_limit delay
              | _ -> ());
              P_rate_limit.sleep t.rate_limit delay;
              attempt (n + 1)
            end
            else if status >= 200 && status < 300 then
              {
                status;
                headers = Http.Header.to_list resp_headers;
                body;
                retry_after = float_header resp_headers "retry-after";
              }
            else if status = 429 then
              raise
                (Error
                   (Rate_limited
                      {
                        retry_after = P_rate_limit.retry_after resp_headers;
                        global =
                          Http.Header.get resp_headers "x-ratelimit-scope"
                          = Some "global";
                        scope = Http.Header.get resp_headers "x-ratelimit-scope";
                      }))
            else
              raise
                (Error
                   (Http
                      {
                        status;
                        method_ = method_name;
                        path;
                        headers = Http.Header.to_list resp_headers;
                        body;
                      }))
      in
      attempt 0

    let request_result (t : t) ?headers ?body ?files ?file_field ?content_type
        ?authorization ?timeout (meth : meth) (path : string) :
        (response, error) result =
      try
        Ok
          (request_response t ?headers ?body ?files ?file_field ?content_type
             ?authorization ?timeout meth path)
      with Error error -> Error error

    let request (t : t) ?headers ?body ?files ?file_field ?content_type
        ?authorization ?timeout (meth : meth) (path : string) : int * string =
      let response =
        request_response t ?headers ?body ?files ?file_field ?content_type
          ?authorization ?timeout meth path
      in
      (response.status, response.body)

    let catch (f : unit -> 'a) : ('a, error) result =
      try Ok (f ()) with Error error -> Error error

    let wait_time (t : t) (meth : meth) (path : string) : float =
      P_rate_limit.wait_time t.rate_limit (route_key meth path)

    let rate_limit (t : t) (meth : meth) (path : string) : rate_limit_snapshot =
      let remaining, reset, wait, global =
        P_rate_limit.snapshot t.rate_limit (route_key meth path)
      in
      { remaining; reset; wait; global }

    let gateway_bot (t : t) : gateway_info =
      let _, body = request t Get "/gateway/bot" in
      let json = Yojson.Safe.from_string body in
      let open Yojson.Safe.Util in
      let session_start_limit = json |> member "session_start_limit" in
      {
        url = json |> member "url" |> to_string;
        shards = json |> member "shards" |> to_int;
        max_concurrency =
          session_start_limit |> member "max_concurrency" |> to_int;
        sessions_remaining = session_start_limit |> member "remaining" |> to_int;
        sessions_reset_after =
          float_of_int (session_start_limit |> member "reset_after" |> to_int)
          /. 1000.;
      }
  end :
    Rest)
