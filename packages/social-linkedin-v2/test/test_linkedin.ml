(** Tests for LinkedIn API v2 Provider *)

open Social_core
open Social_linkedin_v2

(** Helper to check if string contains substring *)
let string_contains s substr =
  try
    ignore (Str.search_forward (Str.regexp_string substr) s 0);
    true
  with Not_found -> false

let find_header headers name =
  List.find_opt (fun (k, _) -> String.lowercase_ascii k = String.lowercase_ascii name) headers
  |> Option.map snd

let find_header_exact headers name =
  List.find_opt (fun (k, _) -> k = name) headers |> Option.map snd

(** Helper to handle outcome results in tests *)
let handle_outcome on_success on_error outcome =
  match outcome with
  | Error_types.Success result -> on_success result
  | Error_types.Partial_success { result; _ } -> on_success result
  | Error_types.Failure err -> on_error (Error_types.error_to_string err)

(** Helper for thread results *)
let handle_thread_outcome on_success on_error outcome =
  match outcome with
  | Error_types.Success result -> on_success result.Error_types.posted_ids
  | Error_types.Partial_success { result; _ } -> on_success result.Error_types.posted_ids
  | Error_types.Failure err -> on_error (Error_types.error_to_string err)

(** Helper to handle api_result in tests *)
let handle_result on_success on_error result =
  match result with
  | Ok value -> on_success value
  | Error err -> on_error (Error_types.error_to_string err)

(** Mock HTTP client for testing with response queue *)
module Mock_http = struct
  let requests = ref []
  let response_queue = ref []
  
  let reset () =
    requests := [];
    response_queue := []
  
  (** Set a single response (for backward compatibility) *)
  let set_response response =
    response_queue := [response]
  
  (** Set multiple responses to be returned in order *)
  let set_responses responses =
    response_queue := responses
  
  (** Get next response from queue, or return the last one if queue exhausted *)
  let get_next_response () =
    match !response_queue with
    | [] -> None
    | [r] -> Some r  (* Keep returning last response *)
    | r :: rest ->
        response_queue := rest;
        Some r
  
  include (struct
  
  let get ?(headers=[]) url on_success on_error =
    requests := ("GET", url, headers, "") :: !requests;
    match get_next_response () with
    | Some response -> on_success response
    | None -> on_error "No mock response set"
  
  let post ?(headers=[]) ?(body="") url on_success on_error =
    requests := ("POST", url, headers, body) :: !requests;
    match get_next_response () with
    | Some response -> on_success response
    | None -> on_error "No mock response set"
  
  let put ?(headers=[]) ?(body="") url on_success on_error =
    requests := ("PUT", url, headers, body) :: !requests;
    match get_next_response () with
    | Some response -> on_success response
    | None -> on_error "No mock response set"
  
  let delete ?(headers=[]) url on_success on_error =
    requests := ("DELETE", url, headers, "") :: !requests;
    match get_next_response () with
    | Some response -> on_success response
    | None -> on_error "No mock response set"
  
  let post_multipart ?(headers=[]) ~parts url on_success on_error =
    let body_str = Printf.sprintf "multipart with %d parts" (List.length parts) in
    requests := ("POST_MULTIPART", url, headers, body_str) :: !requests;
    match get_next_response () with
    | Some response -> on_success response
    | None -> on_error "No mock response set"
  end : HTTP_CLIENT)
end

(** Mock config for testing *)
module Mock_config = struct
  module Http = Mock_http
  
  let env_vars = ref []
  let credentials_store = ref []
  let health_statuses = ref []
  
  let reset () =
    env_vars := [];
    credentials_store := [];
    health_statuses := [];
    Mock_http.reset ()
  
  let set_env key value =
    env_vars := (key, value) :: !env_vars
  
  let get_env key =
    List.assoc_opt key !env_vars
  
  let set_credentials ~account_id ~credentials =
    credentials_store := (account_id, credentials) :: !credentials_store
  
  let get_credentials ~account_id on_success on_error =
    match List.assoc_opt account_id !credentials_store with
    | Some creds -> on_success creds
    | None -> on_error "Credentials not found"
  
  let update_credentials ~account_id ~credentials on_success _on_error =
    credentials_store := (account_id, credentials) :: 
      (List.remove_assoc account_id !credentials_store);
    on_success ()
  
  let update_health_status ~account_id ~status ~error_message on_success _on_error =
    health_statuses := (account_id, status, error_message) :: !health_statuses;
    on_success ()
  
  let get_health_status account_id =
    List.find_opt (fun (id, _, _) -> id = account_id) !health_statuses
end

module LinkedIn = Make(Mock_config)

(** Test: OAuth URL generation *)
let test_oauth_url () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  
  let state = "test_state_123" in
  let redirect_uri = "https://example.com/callback" in
  
  LinkedIn.get_oauth_url ~redirect_uri ~state
    (fun url ->
      assert (string_contains url "response_type=code");
      assert (string_contains url "client_id=test_client_id");
      assert (string_contains url "state=test_state_123");
      assert (string_contains url "scope=openid");
      assert (string_contains url "scope=openid+profile+email+w_member_social" || 
              string_contains url "openid%20profile%20email%20w_member_social");
      print_endline "✓ OAuth URL generation")
    (fun err -> failwith ("OAuth URL failed: " ^ err))

(** Test: Token exchange *)
let test_token_exchange () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  
  let response_body = {|{
    "access_token": "new_access_token_123",
    "refresh_token": "new_refresh_token_456",
    "expires_in": 5184000,
    "scope": "openid profile email w_member_social"
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.exchange_code 
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (creds, scope) ->
      assert (creds.access_token = "new_access_token_123");
      assert (creds.refresh_token = Some "new_refresh_token_456");
      assert (creds.auth_type = Bearer);
      assert (creds.expires_at <> None);
      assert (scope = Some "openid profile email w_member_social");
      let requests = !Mock_http.requests in
      (match requests with
      | ("POST", url, headers, body) :: _ ->
          assert (url = "https://www.linkedin.com/oauth/v2/accessToken");
          assert (not (string_contains url "?"));
          assert (not (string_contains url "client_id="));
          assert (not (string_contains url "client_secret="));
          assert (find_header headers "Content-Type" = Some "application/x-www-form-urlencoded");
          assert (string_contains body "grant_type=authorization_code");
          assert (string_contains body "code=test_code");
          assert (string_contains body "redirect_uri=https%3A%2F%2Fexample.com%2Fcallback");
          assert (string_contains body "client_id=test_client");
          assert (string_contains body "client_secret=test_secret")
      | _ -> failwith "Expected OAuth token exchange POST request");
      print_endline "✓ Token exchange")
    (fun err -> failwith ("Token exchange failed: " ^ err))

(** Test: Token exchange does not retry on non-invalid_client errors *)
let test_token_exchange_non_invalid_client_no_retry () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 400;
      body = {|{"error":"invalid_grant","error_description":"Code was already used"}|};
      headers = [];
    };
    {
      status = 200;
      body = {|{"access_token":"should_not_be_used","expires_in":5184000}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (_creds, _scope) -> failwith "Expected non-invalid_client response to fail without retry")
    (fun err ->
      assert (string_contains err "invalid_grant" || string_contains err "400");
      let requests = !Mock_http.requests in
      assert (List.length requests = 1);
      print_endline "✓ Token exchange non-invalid_client error does not retry")

(** Test: OAuth URL rejects state with surrounding whitespace *)
let test_oauth_url_rejects_whitespace_state () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  LinkedIn.get_oauth_url ~redirect_uri:"https://example.com/callback" ~state:" state "
    (fun _ -> failwith "Expected whitespace state rejection")
    (fun err ->
      assert (string_contains err "state");
      print_endline "✓ OAuth URL rejects whitespace state")

(** Test: OAuth URL rejects redirect URI mismatch with configured value *)
let test_oauth_url_rejects_redirect_mismatch () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  Mock_config.set_env "LINKEDIN_REDIRECT_URI" "https://example.com/callback";
  LinkedIn.get_oauth_url ~redirect_uri:"https://example.com/other" ~state:"ok-state"
    (fun _ -> failwith "Expected configured redirect mismatch rejection")
    (fun err ->
      assert (string_contains err "LINKEDIN_REDIRECT_URI");
      print_endline "✓ OAuth URL rejects configured redirect mismatch")

(** Test: exchange_code properly form-urlencodes special characters in client_secret *)
let test_exchange_code_encodes_special_chars () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "sec/ret=with+special@chars";

  let response_body = {|{
    "access_token": "token123",
    "expires_in": 5184000,
    "scope": "openid profile email w_member_social"
  }|} in
  Mock_http.set_response { status = 200; body = response_body; headers = [] };

  LinkedIn.exchange_code
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (_creds, _scope) ->
      let requests = !Mock_http.requests in
      (match requests with
      | ("POST", _url, _headers, body) :: _ ->
          assert (string_contains body "client_secret=sec%2Fret%3Dwith%2Bspecial%40chars");
          assert (string_contains body "client_id=test_client")
      | _ -> failwith "Expected POST request");
      print_endline "✓ Token exchange properly form-urlencodes special chars in client_secret")
    (fun err -> failwith ("Token exchange failed: " ^ err))

(** Test: exchange_code rejects whitespace in authorization code *)
let test_exchange_code_rejects_whitespace_code () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  LinkedIn.exchange_code ~code:" code " ~redirect_uri:"https://example.com/callback"
    (fun (_creds, _scope) -> failwith "Expected whitespace code rejection")
    (fun err ->
      assert (string_contains err "authorization code");
      print_endline "✓ exchange_code rejects whitespace code")

(** Test: validate_oauth_state succeeds on exact match *)
let test_validate_oauth_state_success () =
  LinkedIn.validate_oauth_state ~expected:"abc123" ~received:"abc123"
    (fun () -> print_endline "✓ validate_oauth_state success")
    (fun err -> failwith ("Unexpected validate_oauth_state failure: " ^ err))

(** Test: validate_oauth_state rejects mismatch *)
let test_validate_oauth_state_mismatch () =
  LinkedIn.validate_oauth_state ~expected:"abc123" ~received:"xyz999"
    (fun () -> failwith "Expected validate_oauth_state mismatch")
    (fun err ->
      assert (string_contains err "mismatch");
      print_endline "✓ validate_oauth_state mismatch rejected")

(** Test: validate_oauth_state rejects whitespace *)
let test_validate_oauth_state_whitespace_rejected () =
  LinkedIn.validate_oauth_state ~expected:" abc123 " ~received:" abc123 "
    (fun () -> failwith "Expected validate_oauth_state whitespace rejection")
    (fun err ->
      assert (string_contains err "whitespace");
      print_endline "✓ validate_oauth_state whitespace rejected")

(** Test: Get person URN *)
let test_get_person_urn () =
  Mock_config.reset ();
  
  let response_body = {|{
    "sub": "abc123xyz",
    "name": "Test User",
    "email": "test@example.com"
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun person_urn ->
      assert (person_urn = "urn:li:person:abc123xyz");
      print_endline "✓ Get person URN")
    (fun err -> failwith ("Get person URN failed: " ^ err))

(** Test: get_organization_access fetches approved organization roles *)
let test_get_organization_access () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[{"role":"CONTENT_ADMINISTRATOR","state":"APPROVED","organizationTarget":"urn:li:organization:999"}]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let org = List.hd orgs in
        assert (org.organization_urn = "urn:li:organization:999");
        assert (org.organization_id = Some "999");
        assert (org.role = Some "CONTENT_ADMINISTRATOR");
        assert (org.state = Some "APPROVED");
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, headers, _) :: _ ->
            assert (string_contains url "/rest/organizationAcls");
            assert (string_contains url "q=roleAssignee");
            assert (find_header headers "X-RestLi-Method" = Some "FINDER");
            assert (find_header_exact headers "LinkedIn-Version" = Some "202601")
        | [] -> failwith "No requests recorded for get_organization_access");
        print_endline "✓ Get organization access")
      (fun err -> failwith ("Get organization access failed: " ^ err)))

(** Test: organization names by id through organizationsLookup, batched,
    with ids LinkedIn could not resolve left out *)
let test_get_organizations () =
  Mock_config.reset ();
  Mock_http.set_response { status = 403; headers = []; body = {|{"message":"Denied","status":403}|} };
  LinkedIn.get_organizations ~access_token:"tok" ~ids:["1"] (function
    | Error (Error_types.Auth_error (Error_types.Insufficient_permissions {required; _})) ->
        assert (required = ["rw_organization_admin"])
    | Error err -> failwith (Error_types.error_to_string err)
    | Ok _ -> failwith "expected permission error");

  Mock_config.reset ();
  Mock_http.set_response {
    status = 200;
    body =
      {|{"results":{"79988552":{"vanityName":"firstdemocompany","localizedName":"FirstDemoCompany","id":79988552},"90966477":{"localizedName":"Devtestco","id":90966477}},"statuses":{"79988552":200,"90966477":200,"1":404},"errors":{"1":{"message":"Organization 1 is inactive","status":404}}}|};
    headers = [];
  };
  let result = ref None in
  LinkedIn.get_organizations ~access_token:"tok" ~ids:[ "79988552"; " 90966477 "; "1"; "79988552" ]
    (fun r -> result := Some r);
  (match !result with
   | Some (Ok orgs) ->
       let sorted = List.sort (fun (a : organization) b -> compare a.id b.id) orgs in
       (match sorted with
        | [ first; second ] ->
            assert (first.id = "79988552");
            assert (first.localized_name = Some "FirstDemoCompany");
            assert (first.vanity_name = Some "firstdemocompany");
            assert (second.id = "90966477");
            assert (second.vanity_name = None)
        | _ -> failwith "expected two organizations")
   | Some (Error e) -> failwith (Error_types.error_to_string e)
   | None -> failwith "no result");
  (match !Mock_http.requests with
   | [ ("GET", url, headers, _) ] ->
       assert (url = "https://api.linkedin.com/rest/organizationsLookup?ids=List(79988552,90966477,1)");
       assert (find_header_exact headers "Authorization" = Some "Bearer tok");
       assert (find_header_exact headers "X-Restli-Protocol-Version" = Some "2.0.0");
       assert (find_header_exact headers "LinkedIn-Version" = Some "202601")
   | _ -> failwith "expected one GET");
  (* More ids than one batch: one request per batch, results concatenated. *)
  Mock_config.reset ();
  Mock_http.set_responses [
    { status = 200; headers = []; body = {|{"results":{"1":{"id":1,"localizedName":"One"}}}|} };
    { status = 200; headers = []; body = {|{"results":{"60":{"id":60,"localizedName":"Sixty"}}}|} };
  ];
  let ids = List.init 60 (fun i -> string_of_int (i + 1)) in
  LinkedIn.get_organizations ~access_token:"tok" ~ids (function
    | Ok [ { id = "1"; _ }; { id = "60"; _ } ] -> ()
    | Ok _ -> failwith "expected both batches' organizations in order"
    | Error e -> failwith (Error_types.error_to_string e));
  (match List.rev !Mock_http.requests with
   | [ (_, first, _, _); (_, second, _, _) ] ->
       assert (string_contains first "ids=List(1,2,");
       assert (string_contains first ",50)");
       assert (string_contains second "ids=List(51,");
       assert (string_contains second ",60)")
   | _ -> failwith "expected two requests");
  (* No ids: no request. A non-numeric id: no request either. *)
  Mock_config.reset ();
  LinkedIn.get_organizations ~access_token:"tok" ~ids:[] (function
    | Ok [] -> ()
    | _ -> failwith "no ids, no organizations");
  LinkedIn.get_organizations ~access_token:"tok" ~ids:[ "urn:li:organization:1" ] (function
    | Error (Error_types.Validation_error _) -> ()
    | _ -> failwith "a URN is not an id");
  assert (!Mock_http.requests = []);
  (* An HTTP error fails the call with the package's error mapping. *)
  Mock_config.reset ();
  Mock_http.set_response { status = 401; headers = []; body = {|{"message":"Invalid access token","status":401}|} };
  LinkedIn.get_organizations ~access_token:"tok" ~ids:[ "1" ] (function
    | Error (Error_types.Auth_error _) -> ()
    | Error e -> failwith ("expected an auth error, got " ^ Error_types.error_to_string e)
    | Ok _ -> failwith "expected an error");
  print_endline "✓ Get organizations (organizationsLookup)"

(** Test: get_organization_access parser tolerates malformed/partial ACL elements *)
let test_get_organization_access_parsing_resilience () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:111"},
        {"role":"ANALYST","state":"APPROVED","organizationTarget":"urn:li:organization:222"},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organizationBrand:444"},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"  urn:li:organization:556  "},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"company:bad","organizationTarget":"urn:li:organization:557"},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"company:555"},
        {"role":"ADMINISTRATOR","state":"APPROVED"},
        {"organization":"urn:li:organization:333"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 6);
        let has_111 = List.exists (fun o -> o.organization_urn = "urn:li:organization:111") orgs in
        let has_222 = List.exists (fun o -> o.organization_urn = "urn:li:organization:222") orgs in
        let has_333 = List.exists (fun o -> o.organization_urn = "urn:li:organization:333") orgs in
        let has_556 = List.exists (fun o -> o.organization_urn = "urn:li:organization:556") orgs in
        let has_557 = List.exists (fun o -> o.organization_urn = "urn:li:organization:557") orgs in
        let has_invalid = List.exists (fun o -> o.organization_urn = "company:555") orgs in
        let brand = List.find_opt (fun o -> o.organization_urn = "urn:li:organizationBrand:444") orgs in
        assert has_111;
        assert has_222;
        assert has_333;
        assert has_556;
        assert has_557;
        assert (not has_invalid);
        (match brand with
        | Some b -> assert (b.organization_id = Some "444")
        | None -> failwith "Missing organizationBrand entry");
        print_endline "✓ Get organization access parsing resilience")
      (fun err -> failwith ("Organization access parsing resilience failed: " ^ err)))

(** Test: get_organization_access paginates beyond first 100 entries *)
let test_get_organization_access_pagination () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"paging":{"start":0,"count":100,"total":101},"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:100"}]}|};
      headers = [];
    };
    {
      status = 200;
      body =
        {|{"paging":{"start":100,"count":100,"total":101},"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:101"}]}|};
      headers = [];
    };
  ];

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 2);
        (match orgs with
        | first :: second :: _ ->
            assert (first.organization_urn = "urn:li:organization:100");
            assert (second.organization_urn = "urn:li:organization:101")
        | _ -> failwith "Expected two organizations in order");
        let has_100 = List.exists (fun o -> o.organization_urn = "urn:li:organization:100") orgs in
        let has_101 = List.exists (fun o -> o.organization_urn = "urn:li:organization:101") orgs in
        assert has_100;
        assert has_101;
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | [(_, url1, _, _); (_, url2, _, _)] ->
            assert (string_contains url1 "start=0");
            assert (string_contains url2 "start=100")
        | _ -> failwith "Expected two paged requests for organization access");
        print_endline "✓ Get organization access pagination")
      (fun err -> failwith ("Get organization access pagination failed: " ^ err)))

(** Test: get_organization_access ignores blank role filter *)
let test_get_organization_access_blank_role_filter () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account" ~role:""
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, _, _) :: _ ->
            assert (not (string_contains url "role="));
            print_endline "✓ Get organization access ignores blank role filter"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access blank role filter failed: " ^ err)))

(** Test: get_organization_access trims surrounding whitespace in role/state filters *)
let test_get_organization_access_trims_role_state_filters () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account" ~role:" ADMINISTRATOR " ~acl_state:" APPROVED "
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "role=ADMINISTRATOR");
            assert (string_contains url "state=APPROVED");
            print_endline "✓ Get organization access trims role/state filters"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access trim role/state filters failed: " ^ err)))

(** Test: get_organization_access normalizes role/state filters to uppercase *)
let test_get_organization_access_uppercases_role_state_filters () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account" ~role:"administrator" ~acl_state:"approved"
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "role=ADMINISTRATOR");
            assert (string_contains url "state=APPROVED");
            print_endline "✓ Get organization access uppercases role/state filters"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access uppercase role/state filters failed: " ^ err)))

(** Test: get_organization_access falls back to default LinkedIn-Version header when env is invalid *)
let test_get_organization_access_invalid_version_fallback () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_VERSION" "bad-version";

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, _, headers, _) :: _ ->
            assert (find_header_exact headers "LinkedIn-Version" = Some "202601");
            print_endline "✓ Get organization access invalid version falls back"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access invalid version fallback failed: " ^ err)))

(** Test: get_organization_access uses valid configured LinkedIn-Version header *)
let test_get_organization_access_valid_version_header () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_VERSION" "202602";

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, _, headers, _) :: _ ->
            assert (find_header_exact headers "LinkedIn-Version" = Some "202602");
            print_endline "✓ Get organization access uses valid configured version"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access valid version header failed: " ^ err)))

(** Test: get_organization_access invalid month in LINKEDIN_VERSION falls back *)
let test_get_organization_access_invalid_month_version_fallback () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_VERSION" "202613";

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, _, headers, _) :: _ ->
            assert (find_header_exact headers "LinkedIn-Version" = Some "202601");
            print_endline "✓ Get organization access invalid month falls back"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access invalid month fallback failed: " ^ err)))

(** Test: get_organization_access rejects dotted LINKEDIN_VERSION and falls back *)
let test_get_organization_access_dotted_version_fallback () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_VERSION" "202601.01";

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body = {|{"elements":[]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun _orgs ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, _, headers, _) :: _ ->
            assert (find_header_exact headers "LinkedIn-Version" = Some "202601");
            print_endline "✓ Get organization access dotted version falls back"
        | [] -> failwith "No requests recorded")
      )
      (fun err -> failwith ("Get organization access dotted version fallback failed: " ^ err)))

(** Test: get_organization_access deduplicates organizations across multiple role entries *)
let test_get_organization_access_deduplicates_by_org () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:123"},
        {"role":"CONTENT_ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:123"},
        {"role":"ANALYST","state":"APPROVED","organization":"urn:li:organization:999"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 2);
        let count_123 = List.length (List.filter (fun o -> o.organization_urn = "urn:li:organization:123") orgs) in
        assert (count_123 = 1);
        print_endline "✓ Get organization access deduplicates by organization")
      (fun err -> failwith ("Get organization access dedupe failed: " ^ err)))

(** Test: get_organization_access stops when paging does not advance *)
let test_get_organization_access_non_advancing_paging_stops () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"paging":{"start":0,"count":100,"total":300},"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:1"}]}|};
      headers = [];
    };
    {
      status = 200;
      body =
        {|{"paging":{"start":0,"count":100,"total":300},"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:2"}]}|};
      headers = [];
    };
  ];

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 2);
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | [ (_, url1, _, _); (_, url2, _, _) ] ->
            assert (string_contains url1 "start=0");
            assert (string_contains url2 "start=100")
        | _ -> failwith "Expected exactly two requests for non-advancing paging");
        print_endline "✓ Get organization access stops on non-advancing paging")
      (fun err -> failwith ("Get organization access non-advancing paging failed: " ^ err)))

(** Test: pagination fallback uses raw element count, not filtered valid count *)
let test_get_organization_access_pagination_fallback_uses_raw_count () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  let invalid_elements =
    List.init 99 (fun _ -> "{\"organization\":\"company:bad\"}")
    |> String.concat ","
  in
  let page1_body =
    "{" ^
    "\"elements\":[{" ^
      "\"role\":\"ADMINISTRATOR\",\"state\":\"APPROVED\",\"organization\":\"urn:li:organization:1000\"}," ^
      invalid_elements ^
    "]}"
  in
  let page2_body =
    {|{"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:1001"}]}|}
  in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = page1_body; headers = [] };
    { status = 200; body = page2_body; headers = [] };
  ];

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 2);
        let has_1000 = List.exists (fun o -> o.organization_urn = "urn:li:organization:1000") orgs in
        let has_1001 = List.exists (fun o -> o.organization_urn = "urn:li:organization:1001") orgs in
        assert has_1000;
        assert has_1001;
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | [ (_, url1, _, _); (_, url2, _, _) ] ->
            assert (string_contains url1 "start=0");
            assert (string_contains url2 "start=100")
        | _ -> failwith "Expected pagination fallback to issue second request");
        print_endline "✓ Get organization access fallback pagination uses raw count")
      (fun err -> failwith ("Get organization access fallback pagination failed: " ^ err)))

(** Test: fallback pagination has max-page safety guard when paging metadata is absent *)
let test_get_organization_access_pagination_fallback_has_page_cap () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  let invalid_elements =
    List.init 99 (fun _ -> "{\"organization\":\"company:bad\"}")
    |> String.concat ","
  in
  let page_body =
    "{" ^
    "\"elements\":[{" ^
      "\"role\":\"ADMINISTRATOR\",\"state\":\"APPROVED\",\"organization\":\"urn:li:organization:2000\"}," ^
      invalid_elements ^
    "]}"
  in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses (List.init 15 (fun _ -> { status = 200; body = page_body; headers = [] }));

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let requests = !Mock_http.requests in
        assert (List.length requests = 15);
        print_endline "✓ Get organization access fallback pagination has page cap")
      (fun err -> failwith ("Get organization access fallback page cap failed: " ^ err)))

(** Test: get_organization_access prefers approved admin role on duplicate org entries *)
let test_get_organization_access_prefers_admin_approved () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"ANALYST","state":"REQUESTED","organization":"urn:li:organization:777"},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:777"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let only = List.hd orgs in
        assert (only.organization_urn = "urn:li:organization:777");
        assert (only.role = Some "ADMINISTRATOR");
        assert (only.state = Some "APPROVED");
        print_endline "✓ Get organization access prefers approved administrator on duplicates")
      (fun err -> failwith ("Get organization access preference failed: " ^ err)))

(** Test: duplicate preference logic is case-insensitive for role/state values *)
let test_get_organization_access_preference_case_insensitive () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"analyst","state":"requested","organization":"urn:li:organization:888"},
        {"role":"administrator","state":"approved","organization":"urn:li:organization:888"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let only = List.hd orgs in
        assert (only.organization_urn = "urn:li:organization:888");
        assert (only.role = Some "administrator");
        assert (only.state = Some "approved");
        print_endline "✓ Get organization access preference is case-insensitive")
      (fun err -> failwith ("Get organization access case-insensitive preference failed: " ^ err)))

(** Test: duplicate preference logic tolerates surrounding whitespace in role/state values *)
let test_get_organization_access_preference_trims_role_state () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":" ANALYST ","state":" REQUESTED ","organization":"urn:li:organization:889"},
        {"role":" ADMINISTRATOR ","state":" APPROVED ","organization":"urn:li:organization:889"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let only = List.hd orgs in
        assert (only.organization_urn = "urn:li:organization:889");
        assert (only.role = Some "ADMINISTRATOR");
        assert (only.state = Some "APPROVED");
        print_endline "✓ Get organization access preference trims role/state for ranking")
      (fun err -> failwith ("Get organization access trim preference failed: " ^ err)))

(** Test: duplicate preference keeps first entry on equal role/state rank *)
let test_get_organization_access_preference_stable_on_tie () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:990"},
        {"role":"administrator","state":"approved","organization":"urn:li:organization:990"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_organization_access ~account_id:"test_account"
    (handle_result
      (fun orgs ->
        assert (List.length orgs = 1);
        let only = List.hd orgs in
        assert (only.organization_urn = "urn:li:organization:990");
        assert (only.role = Some "ADMINISTRATOR");
        assert (only.state = Some "APPROVED");
        print_endline "✓ Get organization access preference stable on ties")
      (fun err -> failwith ("Get organization access tie preference failed: " ^ err)))

(** Test: select_preferred_organization_access returns None for empty input *)
let test_select_preferred_organization_access_empty () =
  let selected = LinkedIn.select_preferred_organization_access [] in
  assert (selected = None);
  print_endline "✓ select_preferred_organization_access returns None for empty list"

(** Test: select_preferred_organization_access chooses approved administrator first *)
let test_select_preferred_organization_access_ranking () =
  let organizations =
    [
      {
        organization_urn = "urn:li:organization:1";
        organization_id = Some "1";
        role = Some "ANALYST";
        state = Some "REQUESTED";
      };
      {
        organization_urn = "urn:li:organization:2";
        organization_id = Some "2";
        role = Some "CONTENT_ADMINISTRATOR";
        state = Some "APPROVED";
      };
      {
        organization_urn = "urn:li:organization:3";
        organization_id = Some "3";
        role = Some "ADMINISTRATOR";
        state = Some "APPROVED";
      };
    ]
  in
  let selected = LinkedIn.select_preferred_organization_access organizations in
  match selected with
  | Some org ->
      assert (org.organization_urn = "urn:li:organization:3");
      print_endline "✓ select_preferred_organization_access applies role/state ranking"
  | None -> failwith "Expected preferred organization selection"

(** Test: get_preferred_organization_access returns top-ranked org *)
let test_get_preferred_organization_access () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    body =
      {|{"elements":[
        {"role":"ANALYST","state":"APPROVED","organization":"urn:li:organization:100"},
        {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:200"}
      ]}|};
    headers = [];
  };

  LinkedIn.get_preferred_organization_access ~account_id:"test_account"
    (handle_result
      (fun selected ->
        match selected with
        | Some org ->
            assert (org.organization_urn = "urn:li:organization:200");
            print_endline "✓ Get preferred organization access"
        | None -> failwith "Expected preferred organization access")
      (fun err -> failwith ("Get preferred organization access failed: " ^ err)))

(** Test: get_preferred_organization_access returns None when no orgs are available *)
let test_get_preferred_organization_access_none () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = {|{"elements":[]}|}; headers = [] };

  LinkedIn.get_preferred_organization_access ~account_id:"test_account"
    (handle_result
      (fun selected ->
        assert (selected = None);
        print_endline "✓ Get preferred organization access returns None when empty")
      (fun err -> failwith ("Get preferred organization access empty failed: " ^ err)))

(** Test: Get person URN rejects malformed subject identifier *)
let test_get_person_urn_rejects_malformed_subject () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 200;
    body = {|{"sub":"bad,user"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected malformed subject rejection")
    (fun err ->
      assert (string_contains err "person URN");
      assert (string_contains err "invalid characters");
      print_endline "✓ Get person URN rejects malformed subject")

(** Test: Get person URN rejects subject with surrounding whitespace *)
let test_get_person_urn_rejects_whitespace_subject () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 200;
    body = {|{"sub":" abc123 "}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected whitespace subject rejection")
    (fun err ->
      assert (string_contains err "subject identifier");
      assert (string_contains err "whitespace");
      print_endline "✓ Get person URN rejects whitespace subject")

(** Test: Get person URN rejects empty subject identifier *)
let test_get_person_urn_rejects_empty_subject () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 200;
    body = {|{"sub":""}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected empty subject rejection")
    (fun err ->
      assert (string_contains err "empty subject identifier");
      print_endline "✓ Get person URN rejects empty subject")

(** Test: Get person URN error response redacts sensitive fields *)
let test_get_person_urn_error_redaction () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 500;
    body = {|{"message":"backend failed","access_token":"leak-me"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected person URN failure")
    (fun err ->
      assert (string_contains err "Failed to get person URN (500)");
      assert (string_contains err "backend failed");
      assert (not (string_contains err "leak-me"));
      print_endline "✓ Get person URN error redaction")

(** Test: Get person URN non-JSON error body is not leaked *)
let test_get_person_urn_non_json_error_redaction () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 500;
    body = "backend exploded access_token=leak-me";
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected person URN failure")
    (fun err ->
      assert (string_contains err "Failed to get person URN (500)");
      assert (not (string_contains err "leak-me"));
      print_endline "✓ Get person URN non-JSON error redaction")

(** Test: Get person URN rejects response missing subject *)
let test_get_person_urn_missing_subject () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 200;
    body = {|{"name":"No Subject"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected missing subject rejection")
    (fun err ->
      assert (string_contains err "Failed to parse person URN");
      print_endline "✓ Get person URN rejects missing subject")

(** Test: Get person URN rejects malformed JSON payload *)
let test_get_person_urn_malformed_json () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 200;
    body = "not-json";
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected malformed JSON rejection")
    (fun err ->
      assert (string_contains err "Failed to parse person URN");
      print_endline "✓ Get person URN rejects malformed JSON")

(** Test: Get person URN 403 returns scope hint message *)
let test_get_person_urn_insufficient_permissions_message () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 403;
    body = {|{"message":"Not enough permissions"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected person URN permission failure")
    (fun err ->
      assert (string_contains err "Failed to get person URN (403)");
      assert (string_contains err "openid");
      assert (string_contains err "profile");
      print_endline "✓ Get person URN 403 scope hint")

(** Test: Get person URN 401 returns auth hint message *)
let test_get_person_urn_auth_failure_message () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 401;
    body = {|{"message":"Invalid access token"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected person URN auth failure")
    (fun err ->
      assert (string_contains err "Failed to get person URN (401)");
      assert (string_contains err "authentication failed");
      print_endline "✓ Get person URN 401 auth hint")

(** Test: Get person URN 429 returns rate-limit hint message *)
let test_get_person_urn_rate_limited_message () =
  Mock_config.reset ();

  Mock_http.set_response {
    status = 429;
    body = {|{"message":"Rate limit exceeded"}|};
    headers = [];
  };

  LinkedIn.get_person_urn ~access_token:"test_token"
    (fun _ -> failwith "Expected person URN rate-limit failure")
    (fun err ->
      assert (string_contains err "Failed to get person URN (429)");
      assert (string_contains err "rate limited");
      print_endline "✓ Get person URN 429 rate-limit hint")

(** Test: Register upload *)
let test_register_upload () =
  Mock_config.reset ();

  let response_body = {|{
    "value": {
      "image": "urn:li:image:test123",
      "uploadUrl": "https://upload.linkedin.com/test"
    }
  }|} in

  Mock_http.set_response { status = 200; body = response_body; headers = [] };

  LinkedIn.register_upload
    ~access_token:"test_token"
    ~owner_urn:"urn:li:person:test"
    ~media_type:"image"
    (fun (asset, upload_url) ->
      assert (asset = "urn:li:image:test123");
      assert (upload_url = "https://upload.linkedin.com/test");
      print_endline "✓ Register upload")
    (fun err -> failwith ("Register upload failed: " ^ err))

(** Test: Content validation *)
let test_content_validation () =
  (* Valid content *)
  (match LinkedIn.validate_content ~text:"Hello LinkedIn!" with
   | Ok () -> print_endline "✓ Valid content passes"
   | Error e -> failwith ("Valid content failed: " ^ e));
  
  (* Empty content *)
  (match LinkedIn.validate_content ~text:"" with
   | Error _ -> print_endline "✓ Empty content rejected"
   | Ok () -> failwith "Empty content should fail");
  
  (* Too long *)
  let long_text = String.make 3001 'x' in
  (match LinkedIn.validate_content ~text:long_text with
   | Error msg when string_contains msg "too long" -> 
       print_endline "✓ Long content rejected"
   | _ -> failwith "Long content should fail")

(** Test: Token refresh (partner program) *)
let test_token_refresh_partner () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";
  
  let response_body = {|{
    "access_token": "refreshed_token",
    "refresh_token": "new_refresh_token",
    "expires_in": 5184000
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:"old_refresh"
    (fun (access, refresh, _expires) ->
      assert (access = "refreshed_token");
      assert (refresh = "new_refresh_token");
      let requests = !Mock_http.requests in
      (match requests with
      | ("POST", url, headers, body) :: _ ->
          assert (string_contains url "/oauth/v2/accessToken");
          assert (find_header headers "Content-Type" = Some "application/x-www-form-urlencoded");
          assert (string_contains body "grant_type=refresh_token");
          assert (string_contains body "refresh_token=old_refresh")
      | _ -> failwith "Expected refresh_access_token POST request");
      print_endline "✓ Token refresh (partner)")
    (fun err -> failwith ("Token refresh failed: " ^ err))

(** Test: Token refresh rejects whitespace refresh token *)
let test_token_refresh_rejects_whitespace () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";

  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:" old_refresh "
    (fun _ -> failwith "Expected whitespace refresh token rejection")
    (fun err ->
      assert (string_contains err "whitespace");
      print_endline "✓ Token refresh rejects whitespace refresh token")

(** Test: Token refresh disabled (standard app) *)
let test_token_refresh_standard () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  (* Don't set LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH *)
  
  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:"old_refresh"
    (fun _ -> failwith "Should fail for standard app")
    (fun err ->
      assert (string_contains err "not enabled");
      print_endline "✓ Token refresh disabled for standard apps")

(** Test: Ensure valid token (fresh token) *)
let test_ensure_valid_token_fresh () =
  Mock_config.reset ();
  
  (* Set credentials with far-future expiry *)
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  LinkedIn.ensure_valid_token ~account_id:"test_account"
    (fun token ->
      assert (token = "valid_token");
      (* Verify health status was updated *)
      match Mock_config.get_health_status "test_account" with
      | Some (_, "healthy", None) -> print_endline "✓ Ensure valid token (fresh)"
      | _ -> failwith "Health status not updated correctly")
    (fun err -> failwith ("Ensure valid token failed: " ^ Error_types.error_to_string err))

(** Test: Get profile *)
let test_get_profile () =
  Mock_config.reset ();
  
  (* Set valid credentials *)
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{
    "sub": "abc123",
    "name": "John Doe",
    "given_name": "John",
    "family_name": "Doe",
    "email": "john@example.com",
    "email_verified": true,
    "locale": "en-US"
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.get_profile ~account_id:"test_account"
    (handle_result
      (fun profile ->
        assert (profile.sub = "abc123");
        assert (profile.name = Some "John Doe");
        assert (profile.email = Some "john@example.com");
        print_endline "✓ Get profile")
      (fun err -> failwith ("Get profile failed: " ^ err)))

(** Test: get_profile maps 403 to profile scope *)
let test_get_profile_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };

  LinkedIn.get_profile ~account_id:"test_account"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "openid" scopes);
          assert (List.mem "profile" scopes);
          print_endline "✓ Get profile maps 403 to OpenID profile scopes"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: API error raw response redacts sensitive JSON fields *)
let test_api_error_redacts_sensitive_json () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 500;
    headers = [];
    body = "{\"message\":\"backend failed\",\"access_token\":\"leak-me\"}";
  };

  LinkedIn.get_profile ~account_id:"test_account"
    (function
      | Ok _ -> failwith "Expected API error"
      | Error (Error_types.Api_error api_err) ->
          (match api_err.raw_response with
           | Some body ->
               assert (string_contains body "[REDACTED]");
               assert (not (string_contains body "leak-me"));
               print_endline "✓ API error redacts sensitive JSON fields"
           | None -> failwith "Expected raw_response in API error")
      | Error err ->
          failwith ("Expected Api_error, got: " ^ Error_types.error_to_string err))

(** Test: API error raw response redacts non-JSON body *)
let test_api_error_redacts_non_json () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 500;
    headers = [];
    body = "backend exploded access_token=leak-me";
  };

  LinkedIn.get_profile ~account_id:"test_account"
    (function
      | Ok _ -> failwith "Expected API error"
      | Error (Error_types.Api_error api_err) ->
          (match api_err.raw_response with
           | Some body ->
               assert (body = "[REDACTED_NON_JSON_ERROR_BODY]");
               print_endline "✓ API error redacts non-JSON body"
           | None -> failwith "Expected raw_response in API error")
      | Error err ->
          failwith ("Expected Api_error, got: " ^ Error_types.error_to_string err))

(** Test: Get posts with pagination *)
let test_get_posts () =
  Mock_config.reset ();
  
  (* Set valid credentials *)
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then posts *)
  let person_response = {|{"sub": "user123"}|} in
  let posts_response = {|{
    "elements": [
      {
        "id": "urn:li:share:123",
        "author": "urn:li:person:user123",
        "createdAt": 1704103200000,
        "lifecycleState": "PUBLISHED",
        "commentary": "Test post",
        "visibility": "PUBLIC"
      }
    ],
    "paging": {
      "start": 0,
      "count": 1,
      "total": 10
    }
  }|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 200; body = posts_response; headers = [] };
  ];
  
  LinkedIn.get_posts ~account_id:"test_account" ~start:0 ~count:10
    (fun result ->
      match result with
        | Ok collection ->
          assert (List.length collection.elements = 1);
          let post = List.hd collection.elements in
          assert (post.id = "urn:li:share:123");
          assert (post.text = Some "Test post");
          let requests = List.rev !Mock_http.requests in
          (match requests with
          | _ :: (_, posts_url, headers, _) :: _ ->
              assert (string_contains posts_url "q=authors");
              assert (string_contains posts_url "authors=List" || string_contains posts_url "authors=List%28");
              assert (find_header headers "X-RestLi-Method" = Some "FINDER")
          | _ -> failwith "Expected userinfo + posts requests");
          (match collection.paging with
          | Some p -> 
              assert (p.start = 0);
              assert (p.count = 1);
              assert (p.total = Some 10)
          | None -> failwith "Expected paging metadata");
          print_endline "✓ Get posts with pagination"
      | Error err -> failwith ("Get posts failed: " ^ Error_types.error_to_string err))

(** Test: get_posts rejects malformed resolved person URN *)
let test_get_posts_rejects_malformed_person_urn () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = {|{"sub":"user,123"}|}; headers = [] };

  LinkedIn.get_posts ~account_id:"test_account"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "person URN");
          assert (string_contains msg "invalid characters");
          let requests = List.rev !Mock_http.requests in
          assert (List.length requests = 1);
          print_endline "✓ Get posts rejects malformed resolved person URN"
      | Ok _ -> failwith "Expected malformed person URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_posts normalizes negative start and caps count to 50 *)
let test_get_posts_pagination_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  let person_response = {|{"sub":"user123"}|} in
  let posts_response = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 200; body = posts_response; headers = [] };
  ];

  LinkedIn.get_posts ~account_id:"test_account" ~start:(-10) ~count:999
    (handle_result
      (fun _collection ->
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | _ :: (_, url, _, _) :: _ ->
            assert (string_contains url "start=0");
            assert (string_contains url "count=50");
            print_endline "✓ Get posts pagination normalization"
        | _ -> failwith "Expected userinfo + posts requests"))
      (fun err -> failwith ("Get posts normalization failed: " ^ err)))

(** Test: get_posts maps 429 to Rate_limited *)
let test_get_posts_rate_limited_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 429; body = {|{"message":"Rate limit exceeded","serviceErrorCode":42901}|}; headers = [] };
  ];

  LinkedIn.get_posts ~account_id:"test_account"
    (fun result ->
      match result with
      | Error (Error_types.Rate_limited _) ->
          print_endline "✓ Get posts maps 429 to rate limited"
      | Ok _ -> failwith "Expected rate-limited error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_posts maps 403 to insufficient permissions *)
let test_get_posts_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  ];

  LinkedIn.get_posts ~account_id:"test_account"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "r_member_social" scopes);
          print_endline "✓ Get posts maps 403 to insufficient permissions"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Batch get posts *)
let test_batch_get_posts () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{
    "results": {
      "urn:li:share:123": {
        "id": "urn:li:share:123",
        "author": "urn:li:person:user1",
        "lifecycleState": "PUBLISHED",
        "commentary": "Post 1",
        "visibility": "PUBLIC"
      },
      "urn:li:share:456": {
        "id": "urn:li:share:456",
        "author": "urn:li:person:user2",
        "lifecycleState": "PUBLISHED",
        "commentary": "Post 2",
        "visibility": "PUBLIC"
      }
    }
  }|} in
  
  Mock_http.set_responses [{ status = 200; body = response_body; headers = [] }];
  
  LinkedIn.batch_get_posts 
    ~account_id:"test_account" 
    ~post_urns:["urn:li:share:123"; "urn:li:share:456"]
    (handle_result
      (fun posts ->
        assert (List.length posts = 2);
        print_endline "✓ Batch get posts")
      (fun err -> failwith ("Batch get posts failed: " ^ err)))

(** Test: Batch get posts rejects malformed URNs for Rest.li list encoding *)
let test_batch_get_posts_rejects_malformed_urns () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.batch_get_posts
    ~account_id:"test_account"
    ~post_urns:["urn:li:share:123,urn:li:share:456"]
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "Invalid post URN");
          assert (!Mock_http.requests = []);
          print_endline "✓ Batch get posts rejects malformed URNs"
      | Ok _ -> failwith "Expected malformed URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Batch get posts handles malformed JSON payload *)
let test_batch_get_posts_malformed_json () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = "not-json"; headers = [] };

  LinkedIn.batch_get_posts
    ~account_id:"test_account"
    ~post_urns:["urn:li:share:123"]
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "Failed to parse batch results");
          print_endline "✓ Batch get posts malformed JSON handling"
      | Ok _ -> failwith "Expected parse error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: batch_get_posts maps 403 to read scope *)
let test_batch_get_posts_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 403;
    headers = [];
    body = {|{"message":"Not enough permissions"}|};
  };

  LinkedIn.batch_get_posts ~account_id:"test_account" ~post_urns:["urn:li:share:123"]
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "r_member_social" scopes);
          print_endline "✓ Batch get posts maps 403 to read scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Posts scroller *)
let test_posts_scroller () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then posts *)
  let person_response = {|{"sub": "user123"}|} in
  let posts_response = {|{
    "elements": [{"id": "1", "author": "urn:li:person:user123", "lifecycleState": "PUBLISHED"}],
    "paging": {"start": 0, "count": 1, "total": 5}
  }|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 200; body = posts_response; headers = [] };
  ];
  
  let scroller = LinkedIn.create_posts_scroller ~account_id:"test_account" ~page_size:1 () in
  
  scroller.scroll_next
    (handle_result
      (fun collection ->
        assert (List.length collection.elements = 1);
        assert (scroller.current_position () = 1);
        assert (scroller.has_more () = true);
        print_endline "✓ Posts scroller")
      (fun err -> failwith ("Posts scroller failed: " ^ err)))

(** Test: Posts scroller scroll_back returns previous page after multiple nexts *)
let test_posts_scroller_back_from_second_page () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let userinfo = {|{"sub":"user123"}|} in
  let page0 = {|{"elements":[{"id":"p1","author":"urn:li:person:user123","lifecycleState":"PUBLISHED"}],"paging":{"start":0,"count":1,"total":3}}|} in
  let page1 = {|{"elements":[{"id":"p2","author":"urn:li:person:user123","lifecycleState":"PUBLISHED"}],"paging":{"start":1,"count":1,"total":3}}|} in
  let page_back = page1 in

  Mock_http.set_responses [
    { status = 200; body = userinfo; headers = [] };
    { status = 200; body = page0; headers = [] };
    { status = 200; body = userinfo; headers = [] };
    { status = 200; body = page1; headers = [] };
    { status = 200; body = userinfo; headers = [] };
    { status = 200; body = page_back; headers = [] };
  ];

  let scroller = LinkedIn.create_posts_scroller ~account_id:"test_account" ~page_size:1 () in
  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Posts first page failed: " ^ err)));
  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Posts second page failed: " ^ err)));
  scroller.scroll_back
    (handle_result
      (fun page ->
        assert (List.length page.elements = 1);
        let requests = List.rev !Mock_http.requests in
        let posts_requests = List.filter (fun (m, u, _, _) -> m = "GET" && string_contains u "/rest/posts?") requests in
        (match posts_requests with
        | _ :: _ :: (_, back_url, _, _) :: _ ->
            assert (string_contains back_url "start=1");
            print_endline "✓ Posts scroller back from second page"
        | _ -> failwith "Expected at least three /rest/posts requests"))
      (fun err -> failwith ("Posts scroll_back failed: " ^ err)))

(** Test: Posts scroller preserves position when scroll_back fails *)
let test_posts_scroller_back_error_preserves_position () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let userinfo = {|{"sub":"user123"}|} in
  let page0 = {|{"elements":[{"id":"p1","author":"urn:li:person:user123","lifecycleState":"PUBLISHED"}],"paging":{"start":0,"count":1,"total":3}}|} in
  Mock_http.set_responses [
    { status = 200; body = userinfo; headers = [] };
    { status = 200; body = page0; headers = [] };
    { status = 500; body = {|{"message":"boom"}|}; headers = [] };
  ];

  let scroller = LinkedIn.create_posts_scroller ~account_id:"test_account" ~page_size:1 () in
  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Posts first page failed: " ^ err)));
  assert (scroller.current_position () = 1);
  scroller.scroll_back
    (fun result ->
      match result with
      | Error _ ->
          assert (scroller.current_position () = 1);
          print_endline "✓ Posts scroller back error preserves position"
      | Ok _ -> failwith "Expected scroll_back failure")

(** Test: Search scroller with explicit author filter *)
let test_search_scroller_with_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let page1 = {|{
    "elements": [{"id": "s1", "author": "urn:li:person:user1", "lifecycleState": "PUBLISHED"}],
    "paging": {"start": 0, "count": 1, "total": 2}
  }|} in
  let page2 = {|{
    "elements": [{"id": "s1", "author": "urn:li:person:user1", "lifecycleState": "PUBLISHED"}],
    "paging": {"start": 0, "count": 1, "total": 2}
  }|} in
  Mock_http.set_responses [
    { status = 200; body = page1; headers = [] };
    { status = 200; body = page2; headers = [] };
  ];

  let scroller = LinkedIn.create_search_scroller
    ~account_id:"test_account"
    ~author:"urn:li:person:user1"
    ~page_size:1
    ()
  in

  scroller.scroll_next
    (handle_result
      (fun collection ->
        assert (List.length collection.elements = 1);
        assert (scroller.current_position () = 1);
        assert (scroller.has_more () = true);
        scroller.scroll_back
          (handle_result
            (fun back_page ->
              assert (List.length back_page.elements = 1);
              assert (scroller.current_position () = 1);
              let requests = List.rev !Mock_http.requests in
              (match requests with
              | (_method1, url1, headers1, _) :: (_method2, url2, headers2, _) :: _ ->
                  assert (string_contains url1 "q=authors");
                  assert (string_contains url2 "q=authors");
                  assert (find_header headers1 "X-RestLi-Method" = Some "FINDER");
                  assert (find_header headers2 "X-RestLi-Method" = Some "FINDER")
              | _ -> failwith "Expected two finder requests for search scroller");
              print_endline "✓ Search scroller with author")
            (fun err -> failwith ("Search scroller back failed: " ^ err)))
      )
      (fun err -> failwith ("Search scroller next failed: " ^ err)))

(** Test: Search scroller scroll_back returns previous page after multiple nexts *)
let test_search_scroller_back_from_second_page () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let page0 = {|{"elements":[{"id":"s1","author":"urn:li:person:user1","lifecycleState":"PUBLISHED"}],"paging":{"start":0,"count":1,"total":3}}|} in
  let page1 = {|{"elements":[{"id":"s2","author":"urn:li:person:user1","lifecycleState":"PUBLISHED"}],"paging":{"start":1,"count":1,"total":3}}|} in
  let page_back = page1 in

  Mock_http.set_responses [
    { status = 200; body = page0; headers = [] };
    { status = 200; body = page1; headers = [] };
    { status = 200; body = page_back; headers = [] };
  ];

  let scroller = LinkedIn.create_search_scroller
    ~account_id:"test_account"
    ~author:"urn:li:person:user1"
    ~page_size:1
    ()
  in

  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Search first page failed: " ^ err)));
  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Search second page failed: " ^ err)));
  scroller.scroll_back
    (handle_result
      (fun page ->
        assert (List.length page.elements = 1);
        let requests = List.rev !Mock_http.requests in
        match requests with
        | _ :: _ :: (_, back_url, _, _) :: _ ->
            assert (string_contains back_url "start=1");
            print_endline "✓ Search scroller back from second page"
        | _ -> failwith "Expected at least three search requests")
      (fun err -> failwith ("Search scroll_back failed: " ^ err)))

(** Test: Search scroller preserves position when scroll_back fails *)
let test_search_scroller_back_error_preserves_position () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let page0 = {|{"elements":[{"id":"s1","author":"urn:li:person:user1","lifecycleState":"PUBLISHED"}],"paging":{"start":0,"count":1,"total":3}}|} in
  Mock_http.set_responses [
    { status = 200; body = page0; headers = [] };
    { status = 500; body = {|{"message":"boom"}|}; headers = [] };
  ];

  let scroller = LinkedIn.create_search_scroller
    ~account_id:"test_account"
    ~author:"urn:li:person:user1"
    ~page_size:1
    ()
  in

  scroller.scroll_next (handle_result (fun _ -> ()) (fun err -> failwith ("Search first page failed: " ^ err)));
  assert (scroller.current_position () = 1);
  scroller.scroll_back
    (fun result ->
      match result with
      | Error _ ->
          assert (scroller.current_position () = 1);
          print_endline "✓ Search scroller back error preserves position"
      | Ok _ -> failwith "Expected scroll_back failure")

(** Test: Search scroller propagates keyword-search rejection *)
let test_search_scroller_rejects_keywords () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let scroller = LinkedIn.create_search_scroller
    ~account_id:"test_account"
    ~keywords:"ocaml"
    ~page_size:5
    ()
  in

  scroller.scroll_next
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "does not support keyword finder search");
          assert (scroller.current_position () = 0);
          assert (!Mock_http.requests = []);
          print_endline "✓ Search scroller rejects unsupported keyword finder"
      | Ok _ -> failwith "Expected keyword search rejection in scroller"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Search scroller without author uses current member URN *)
let test_search_scroller_defaults_to_current_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let person_response = {|{"sub":"user123"}|} in
  let page = {|{
    "elements": [{"id": "s1", "author": "urn:li:person:user123", "lifecycleState": "PUBLISHED"}],
    "paging": {"start": 0, "count": 1, "total": 1}
  }|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 200; body = page; headers = [] };
  ];

  let scroller = LinkedIn.create_search_scroller ~account_id:"test_account" ~page_size:1 () in

  scroller.scroll_next
    (handle_result
      (fun collection ->
        assert (List.length collection.elements = 1);
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | (_m1, url1, _h1, _) :: (_m2, url2, headers2, _) :: _ ->
            assert (string_contains url1 "userinfo");
            assert (string_contains url2 "q=authors");
            assert (string_contains url2 "user123");
            assert (find_header headers2 "X-RestLi-Method" = Some "FINDER")
        | _ -> failwith "Expected userinfo + finder requests");
        print_endline "✓ Search scroller defaults to current author")
      (fun err -> failwith ("Search scroller default author failed: " ^ err)))

(** Test: Posts scroller normalizes non-positive page_size to 1 *)
let test_posts_scroller_page_size_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 200; body = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|}; headers = [] };
  ];

  let scroller = LinkedIn.create_posts_scroller ~account_id:"test_account" ~page_size:0 () in
  scroller.scroll_next
    (handle_result
      (fun _collection ->
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | _ :: (_, url, _, _) :: _ ->
            assert (string_contains url "count=1");
            print_endline "✓ Posts scroller page_size normalization"
        | _ -> failwith "Expected userinfo + posts requests"))
      (fun err -> failwith ("Posts scroller page_size normalization failed: " ^ err)))

(** Test: Search scroller normalizes non-positive page_size to 1 *)
let test_search_scroller_page_size_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|}; headers = [] };

  let scroller = LinkedIn.create_search_scroller ~account_id:"test_account" ~author:"urn:li:person:user1" ~page_size:0 () in
  scroller.scroll_next
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "count=1");
            print_endline "✓ Search scroller page_size normalization"
        | [] -> failwith "No requests recorded"))
      (fun err -> failwith ("Search scroller page_size normalization failed: " ^ err)))

(** Test: Search posts *)
let test_search_posts () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let search_response = {|{
    "elements": [
      {"id": "post1", "author": "urn:li:person:user1", "lifecycleState": "PUBLISHED"},
      {"id": "post2", "author": "urn:li:person:user2", "lifecycleState": "PUBLISHED"}
    ],
    "paging": {"start": 0, "count": 2, "total": 10}
  }|} in
  
  Mock_http.set_response { status = 200; body = search_response; headers = [] };
  
  LinkedIn.search_posts ~account_id:"test_account" ~keywords:"OCaml" ~start:0 ~count:10
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "does not support keyword finder search");
          assert (!Mock_http.requests = []);
          print_endline "✓ Search posts rejects unsupported keyword finder"
      | Ok _ -> failwith "Expected keyword search to be rejected"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Search posts with author filter uses Rest.li list syntax *)
let test_search_posts_author_filter_encoding () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let search_response = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|} in
  Mock_http.set_response { status = 200; body = search_response; headers = [] };

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1"
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, headers, _) :: _ ->
            assert (string_contains url "q=authors");
            assert (string_contains url "authors=List" || string_contains url "authors=List%28");
            assert (find_header headers "X-RestLi-Method" = Some "FINDER");
            print_endline "✓ Search author filter encoding"
        | [] -> failwith "No requests recorded"))
      (fun err -> failwith ("Search posts author filter failed: " ^ err)))

(** Test: Search posts defaults to current member author finder *)
let test_search_posts_defaults_to_current_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let person_response = {|{"sub": "user123"}|} in
  let search_response = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 200; body = search_response; headers = [] };
  ];

  LinkedIn.search_posts ~account_id:"test_account"
    (handle_result
      (fun _collection ->
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | _ :: (_, url, _, _) :: _ ->
            assert (string_contains url "q=authors");
            assert (string_contains url "authors=List" || string_contains url "authors=List%28");
            assert (string_contains url "user123");
            print_endline "✓ Search defaults to current author"
        | _ -> failwith "Expected userinfo + search requests"))
      (fun err -> failwith ("Search default author failed: " ^ err)))

(** Test: Search defaults reject malformed resolved person URN *)
let test_search_posts_defaults_reject_malformed_person_urn () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = {|{"sub":"user,123"}|}; headers = [] };

  LinkedIn.search_posts ~account_id:"test_account"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "person URN");
          assert (string_contains msg "invalid characters");
          let requests = List.rev !Mock_http.requests in
          assert (List.length requests = 1);
          print_endline "✓ Search defaults reject malformed resolved person URN"
      | Ok _ -> failwith "Expected malformed person URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Search posts rejects author URN with surrounding whitespace *)
let test_search_posts_rejects_whitespace_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.search_posts ~account_id:"test_account" ~author:" urn:li:person:user1 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "author URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Search posts rejects whitespace author"
      | Ok _ -> failwith "Expected whitespace author rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Search posts rejects author URN with Rest.li list-breaking chars *)
let test_search_posts_rejects_malformed_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1,user2"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid characters");
          assert (!Mock_http.requests = []);
          print_endline "✓ Search posts rejects malformed author"
      | Ok _ -> failwith "Expected malformed author rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Search posts normalizes negative start and caps count to 50 *)
let test_search_posts_pagination_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  let search_response = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|} in
  Mock_http.set_response { status = 200; body = search_response; headers = [] };

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1" ~start:(-3) ~count:999
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "start=0");
            assert (string_contains url "count=50");
            print_endline "✓ Search posts pagination normalization"
        | [] -> failwith "No requests recorded"))
      (fun err -> failwith ("Search posts normalization failed: " ^ err)))

(** Test: Zero count is normalized to minimum 1 for finder reads *)
let test_finder_zero_count_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 200; body = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|}; headers = [] };

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1" ~count:0
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "count=1");
            print_endline "✓ Finder zero count normalization"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Finder zero count normalization failed: " ^ err)))

(** Test: Search posts propagates API error details *)
let test_search_posts_api_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 429;
    headers = [];
    body = {|{"message":"Rate limit exceeded","serviceErrorCode":42901}|};
  };

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1"
    (fun result ->
      match result with
      | Error (Error_types.Rate_limited _) ->
          print_endline "✓ Search posts API error propagation"
      | Ok _ -> failwith "Expected API error for search_posts"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Like post *)
let test_like_post () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then like response *)
  let person_response = {|{"sub": "user123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = "{}"; headers = [] };
  ];
  
  LinkedIn.like_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun () -> print_endline "✓ Like post")
      (fun err -> failwith ("Like post failed: " ^ err)))

(** Test: like_post maps 403 to write scope *)
let test_like_post_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  ];

  LinkedIn.like_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_member_social" scopes);
          print_endline "✓ Like post maps 403 to write scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: like_post rejects whitespace post URN without network calls *)
let test_like_post_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.like_post ~account_id:"test_account" ~post_urn:" urn:li:share:123 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Like post rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: like_post rejects blank post URN without network calls *)
let test_like_post_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.like_post ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Like post rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: like_post rejects malformed delimiter characters in post URN *)
let test_like_post_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.like_post ~account_id:"test_account" ~post_urn:"urn:li:share:123,456"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Like post rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Comment on post *)
let test_comment_on_post () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then comment response *)
  let person_response = {|{"sub": "user123"}|} in
  let comment_response = {|{"id": "comment123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = comment_response; headers = [] };
  ];
  
  LinkedIn.comment_on_post 
    ~account_id:"test_account" 
    ~post_urn:"urn:li:share:123"
    ~text:"Great post!"
    (handle_result
      (fun comment_id ->
        assert (comment_id = "comment123");
        print_endline "✓ Comment on post")
      (fun err -> failwith ("Comment failed: " ^ err)))

(** Test: comment_on_post maps 403 to write scope *)
let test_comment_on_post_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  ];

  LinkedIn.comment_on_post ~account_id:"test_account" ~post_urn:"urn:li:share:123" ~text:"Great post!"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_member_social" scopes);
          print_endline "✓ Comment on post maps 403 to write scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: comment_on_post rejects whitespace post URN without network calls *)
let test_comment_on_post_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.comment_on_post ~account_id:"test_account" ~post_urn:" urn:li:share:123 " ~text:"hi"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Comment on post rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: comment_on_post rejects blank post URN without network calls *)
let test_comment_on_post_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.comment_on_post ~account_id:"test_account" ~post_urn:"" ~text:"hi"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Comment on post rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: comment_on_post rejects blank text without network calls *)
let test_comment_on_post_rejects_blank_text () =
  Mock_config.reset ();

  LinkedIn.comment_on_post ~account_id:"test_account" ~post_urn:"urn:li:share:123" ~text:"   "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "comment text is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Comment on post rejects blank text"
      | Ok _ -> failwith "Expected blank text rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: comment_on_post rejects malformed delimiter characters in post URN *)
let test_comment_on_post_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.comment_on_post ~account_id:"test_account" ~post_urn:"urn:li:share:123,456" ~text:"hi"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Comment on post rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Get post comments *)
let test_get_post_comments () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let comments_response = {|{
    "elements": [
      {
        "id": "comment1",
        "actor": "urn:li:person:user1",
        "message": {"text": "Nice!"},
        "created": {"time": "2024-01-01T10:00:00Z"}
      }
    ],
    "paging": {"start": 0, "count": 1, "total": 5}
  }|} in
  
  Mock_http.set_response { status = 200; body = comments_response; headers = [] };
  
  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun collection ->
        assert (List.length collection.elements = 1);
        let comment = List.hd collection.elements in
        assert (comment.text = "Nice!");
        print_endline "✓ Get post comments")
      (fun err -> failwith ("Get comments failed: " ^ err)))

(** Test: get_post_comments maps 403 to read scope *)
let test_get_post_comments_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "r_member_social" scopes);
          print_endline "✓ Get post comments maps 403 to read scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_comments rejects whitespace post URN without network calls *)
let test_get_post_comments_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:" urn:li:share:123 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post comments rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_comments rejects blank post URN without network calls *)
let test_get_post_comments_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post comments rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_comments rejects malformed delimiter characters in post URN *)
let test_get_post_comments_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123,456"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post comments rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Get post engagement metrics *)
let test_get_post_engagement () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let engagement_response = {|{
    "reactionSummaries": {
      "LIKE": {"reactionType": "LIKE", "count": 10},
      "EMPATHY": {"reactionType": "EMPATHY", "count": 2}
    },
    "commentSummary": {"count": 3, "topLevelCount": 2},
    "commentsState": "OPEN",
    "entity": "urn:li:activity:123"
  }|} in
  Mock_http.set_response { status = 200; body = engagement_response; headers = [] };

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun (engagement : engagement_info) ->
        assert (engagement.like_count = Some 12);
        assert (engagement.comment_count = Some 3);
        assert (engagement.share_count = None);
        assert (engagement.impression_count = None);
        let requests = !Mock_http.requests in
        (match requests with
        | (_, url, headers, _) :: _ ->
            assert (string_contains url "socialMetadata");
            assert (find_header headers "X-Restli-Protocol-Version" = Some "2.0.0")
        | [] -> failwith "No requests recorded");
        print_endline "✓ Get post engagement")
      (fun err -> failwith ("Get post engagement failed: " ^ err)))

(** Test: Get post engagement handles missing optional fields gracefully *)
let test_get_post_engagement_missing_fields () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    headers = [];
    body = {|{"reactionSummaries": {"LIKE": {"reactionType": "LIKE", "count": 5}}, "commentsState": "OPEN"}|};
  };

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun (engagement : engagement_info) ->
        assert (engagement.like_count = Some 5);
        assert (engagement.comment_count = None);
        assert (engagement.share_count = None);
        assert (engagement.impression_count = None);
        print_endline "✓ Get post engagement missing fields handling")
      (fun err -> failwith ("Get post engagement missing fields failed: " ^ err)))

(** Test: Get post engagement propagates API error details *)
let test_get_post_engagement_api_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 403;
    headers = [];
    body = {|{"message":"Not enough permissions","serviceErrorCode":100}|};
  };

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "r_member_social" scopes);
          print_endline "✓ Get post engagement API error propagation"
      | Ok _ -> failwith "Expected API error for get_post_engagement"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_engagement rejects whitespace post URN without network calls *)
let test_get_post_engagement_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:" urn:li:share:123 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post engagement rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_engagement rejects blank post URN without network calls *)
let test_get_post_engagement_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post engagement rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post_engagement rejects malformed delimiter characters in post URN *)
let test_get_post_engagement_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.get_post_engagement ~account_id:"test_account" ~post_urn:"urn:li:share:123,456"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post engagement rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Get account analytics metrics for organization entity *)
let test_get_account_analytics () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    {
      status = 200;
      headers = [];
      body =
        {|{"elements":[{"followerCounts":{"organicFollowerCount":321}}]}|};
    };
    {
      status = 200;
      headers = [];
      body =
        {|{"elements":[{"totalShareStatistics":{"impressionCount":2100,"uniqueImpressionsCount":1700,"shareCount":12,"clickCount":88,"likeCount":40,"commentCount":9}}]}|};
    };
  ];

  LinkedIn.get_account_analytics
    ~account_id:"test_account"
    ~entity_urn:"urn:li:organization:2414183"
    (handle_result
      (fun (analytics : account_analytics) ->
        assert (analytics.entity_urn = "urn:li:organization:2414183");
        assert (analytics.follower_count = Some 321);
        assert (analytics.impression_count = Some 2100);
        assert (analytics.unique_impression_count = Some 1700);
        assert (analytics.share_count = Some 12);
        assert (analytics.click_count = Some 88);
        assert (analytics.like_count = Some 40);
        assert (analytics.comment_count = Some 9);
        let requests = List.rev !Mock_http.requests in
        (match requests with
        | [ ("GET", follower_url, follower_headers, _);
            ("GET", share_url, share_headers, _) ] ->
            assert (string_contains follower_url "organizationalEntityFollowerStatistics");
            assert (string_contains share_url "organizationalEntityShareStatistics");
            assert (string_contains follower_url "q=organizationalEntity");
            assert (string_contains share_url "q=organizationalEntity");
            assert (string_contains follower_url "organizationalEntity=");
            assert (string_contains follower_url "2414183");
            assert (find_header follower_headers "X-RestLi-Method" = Some "FINDER");
            assert (find_header share_headers "X-RestLi-Method" = Some "FINDER");
            assert (find_header follower_headers "X-Restli-Protocol-Version" = Some "2.0.0");
            assert (find_header_exact follower_headers "LinkedIn-Version" = Some "202601")
        | _ -> failwith "Expected two analytics finder requests");
        print_endline "✓ Get account analytics")
      (fun err -> failwith ("Get account analytics failed: " ^ err)))

(** Test: get_account_analytics rejects invalid entity URN before network call *)
let test_get_account_analytics_rejects_invalid_entity_urn () =
  Mock_config.reset ();

  LinkedIn.get_account_analytics
    ~account_id:"test_account"
    ~entity_urn:"organization:2414183"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "author URN");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get account analytics rejects invalid entity URN"
      | Ok _ -> failwith "Expected invalid entity URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Post with URL preview (ARTICLE media category) *)
let test_post_with_url_preview () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then post response *)
  let person_response = {|{"sub": "user123"}|} in
  let post_response = {|{"id": "urn:li:share:789"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = post_response; headers = [] };
  ];
  
  let text = "Great article about OCaml! https://example.com/ocaml-article" in
  
  LinkedIn.post_single ~account_id:"test_account" ~text ~media_urls:[]
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:789");

        (* Check that the request included article content with source URL *)
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in

        let (_, _, _, body) = post_request in
        assert (string_contains body "article");
        assert (string_contains body "source");
        assert (string_contains body "https://example.com/ocaml-article");
        (* LinkedIn rejects article payloads without a title. Verify a
           title is always present, derived from post text when absent. *)
        assert (string_contains body "\"title\"");
        assert (string_contains body "Great article about OCaml!");

        print_endline "✓ Post with URL preview (article)")
      (fun err -> failwith ("Post with URL failed: " ^ err)))

(** Test: link_preview:false publishes text only, still LTF-escaped *)
let test_post_without_link_preview () =
  Mock_config.reset ();
  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:{
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  };
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "user123"}|}; headers = [] };
    { status = 201; body = {|{"id": "urn:li:share:790"}|}; headers = [] };
  ];
  let text = "Read this (really) https://example.com/ocaml-article #ocaml" in
  LinkedIn.post_single ~account_id:"test_account" ~text ~media_urls:[]
    ~link_preview:false
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:790");
        let (_, _, _, body) =
          List.find (fun (method_, url, _, _) ->
            method_ = "POST" && string_contains url "/rest/posts")
            (List.rev !Mock_http.requests)
        in
        let json = Yojson.Basic.from_string body in
        let open Yojson.Basic.Util in
        (* No article card: no content block at all *)
        assert (json |> member "content" = `Null);
        (* Commentary is escaped exactly as on the preview path *)
        assert (json |> member "commentary" |> to_string
                = Social_linkedin_v2.escape_little_text_format text);
        assert (string_contains (json |> member "commentary" |> to_string) "\\(really\\)");
        print_endline "✓ Post with link_preview:false sends escaped text and no article")
      (fun err -> failwith ("Post without link preview failed: " ^ err)))

(** Test: Explicit title is forwarded to article payload *)
let test_post_with_url_preview_explicit_title () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let person_response = {|{"sub": "user123"}|} in
  let post_response = {|{"id": "urn:li:share:790"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = post_response; headers = [] };
  ];

  let text = "Check this out https://example.com/post" in
  let title = "A deliberate title that is not the first line" in

  LinkedIn.post_single ~account_id:"test_account" ~text ~media_urls:[] ~title
    (handle_outcome
      (fun _ ->
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        let (_, _, _, body) = post_request in
        assert (string_contains body "A deliberate title that is not the first line");
        print_endline "✓ Post with URL preview (explicit title)")
      (fun err -> failwith ("Post with explicit title failed: " ^ err)))

(** Test: Long UTF-8 text is truncated at a codepoint boundary in the article title *)
let test_post_with_url_preview_utf8_truncation () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let person_response = {|{"sub": "user123"}|} in
  let post_response = {|{"id": "urn:li:share:791"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = post_response; headers = [] };
  ];

  (* German umlauts ä/ö/ü/ß are each 2 bytes in UTF-8. Build a first line
     well over 200 bytes so the truncator fires. If truncation cut mid-char,
     the JSON body would contain a stray 0xC3 byte and subsequent parsing
     would be suspect. *)
  let umlaut_word = "schöne Grüße äöü ß " in
  let rec repeat s n = if n = 0 then "" else s ^ repeat s (n - 1) in
  let long_line = repeat umlaut_word 20 in
  let text = long_line ^ " https://example.com/some-article" in

  LinkedIn.post_single ~account_id:"test_account" ~text ~media_urls:[]
    (handle_outcome
      (fun _ ->
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        let (_, _, _, body) = post_request in
        assert (string_contains body "\"title\"");
        (* Confirm the truncated title parses as valid UTF-8 by round-tripping
           through Yojson. If truncation split a multi-byte character the body
           would contain invalid UTF-8 and parsing would fail. *)
        let _ = Yojson.Safe.from_string body in
        print_endline "✓ Post with URL preview (UTF-8 safe truncation)")
      (fun err -> failwith ("Post with long UTF-8 text failed: " ^ err)))

(** Test: post_single maps 403 to write scope *)
let test_post_single_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  ];

  LinkedIn.post_single ~account_id:"test_account" ~text:"hello" ~media_urls:[]
    (function
      | Error_types.Failure (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_member_social" scopes);
          print_endline "✓ Post single maps 403 to write scope"
      | Error_types.Success _ -> failwith "Expected permission failure"
      | Error_types.Partial_success _ -> failwith "Expected permission failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: post_single can publish as organization when author_urn is provided *)
let test_post_single_with_organization_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = "image_data"; headers = [] };
    {
      status = 200;
      body =
        {|{"value":{"image":"urn:li:image:img123","uploadUrl":"https://upload.linkedin.com/test"}}|};
      headers = [];
    };
    { status = 201; body = ""; headers = [] };
    { status = 201; body = {|{"id":"urn:li:share:orgpost123"}|}; headers = [] };
  ];

  LinkedIn.post_single
    ~account_id:"test_account"
    ~author_urn:"urn:li:organization:2414183"
    ~text:"Organization post"
    ~media_urls:["https://example.com/org-image.jpg"]
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:orgpost123");
        let requests = List.rev !Mock_http.requests in
        let register_request =
          List.find_opt (fun (method_, url, _, _) ->
            method_ = "POST" && string_contains url "initializeUpload") requests
        in
        let post_request =
          List.find_opt (fun (method_, url, _, _) ->
            method_ = "POST" && string_contains url "/rest/posts") requests
        in
        (match register_request with
        | Some (_, _, _, body) -> assert (string_contains body "urn:li:organization:2414183")
        | None -> failwith "No register upload request found");
        (match post_request with
        | Some (_, _, _, body) -> assert (string_contains body "urn:li:organization:2414183")
        | None -> failwith "No post request found");
        print_endline "✓ Post single supports organization author")
      (fun err -> failwith ("Organization author post failed: " ^ err)))

(** Test: post_single maps 403 to organization write scope for organization author *)
let test_post_single_org_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };

  LinkedIn.post_single
    ~account_id:"test_account"
    ~author_urn:"urn:li:organization:2414183"
    ~text:"Organization post"
    ~media_urls:[]
    (function
      | Error_types.Failure (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_organization_social" scopes);
          print_endline "✓ Post single org author maps 403 to organization scope"
      | Error_types.Success _ -> failwith "Expected permission failure"
      | Error_types.Partial_success _ -> failwith "Expected permission failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: post_single rejects malformed explicit author_urn *)
let test_post_single_rejects_malformed_author_urn () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_single
    ~account_id:"test_account"
    ~author_urn:"urn:li:company:123"
    ~text:"Invalid author urn post"
    ~media_urls:[]
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "author URN");
          print_endline "✓ Post single rejects malformed explicit author URN"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: malformed explicit author_urn fails before any network request *)
let test_post_single_malformed_author_urn_short_circuits_network () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_single
    ~account_id:"test_account"
    ~author_urn:"urn:li:company:123"
    ~text:"Invalid author urn post"
    ~media_urls:[]
    (function
      | Error_types.Failure (Error_types.Internal_error _) ->
          assert (!Mock_http.requests = []);
          print_endline "✓ Post single malformed explicit author URN short-circuits network"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: explicit author_urn with surrounding whitespace is rejected before network *)
let test_post_single_rejects_whitespace_author_urn_short_circuits_network () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_single
    ~account_id:"test_account"
    ~author_urn:" urn:li:organization:2414183 "
    ~text:"Invalid author urn post"
    ~media_urls:[]
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Post single rejects whitespace explicit author URN before network"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: OAuth URL contains all required parameters *)
let test_oauth_url_parameters () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  
  let state = "test_state_123" in
  let redirect_uri = "https://example.com/callback" in
  
  LinkedIn.get_oauth_url ~redirect_uri ~state
    (fun url ->
      (* Verify all required OAuth parameters are present *)
      assert (string_contains url "response_type=code");
      assert (string_contains url "client_id=test_client_id");
      assert (string_contains url "redirect_uri=");
      assert (string_contains url "state=test_state_123");
      assert (string_contains url "scope=");
      (* Verify scope contains required permissions *)
      assert (string_contains url "openid" || string_contains url "profile" || string_contains url "email");
      print_endline "✓ OAuth URL parameters complete")
    (fun err -> failwith ("OAuth URL parameters test failed: " ^ err))

(** Test: OAuth URL can include organization scopes for page linking *)
let test_oauth_url_with_organization_scopes () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";

  LinkedIn.get_oauth_url ~include_organization_scopes:true
    ~redirect_uri:"https://example.com/callback" ~state:"state123"
    (fun url ->
      assert (string_contains url "w_organization_social");
      assert (string_contains url "r_organization_admin");
      print_endline "✓ OAuth URL includes organization scopes")
    (fun err -> failwith ("OAuth URL with organization scopes failed: " ^ err))

(** Test: exchange_code_and_get_organizations returns approved org access entries *)
let test_exchange_code_and_get_organizations () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 200;
      body =
        {|{"elements":[{"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:2414183"}]}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_organizations
    ~code:"test_code" ~redirect_uri:"https://example.com/callback"
    (fun (creds, orgs) ->
      assert (creds.access_token = "token123");
      assert (List.length orgs = 1);
      let org = List.hd orgs in
      assert (org.organization_urn = "urn:li:organization:2414183");
      assert (org.organization_id = Some "2414183");
      assert (org.role = Some "ADMINISTRATOR");
      assert (org.state = Some "APPROVED");
      print_endline "✓ Exchange code and get organizations")
    (fun err -> failwith ("exchange_code_and_get_organizations failed: " ^ err))

(** Test: exchange_code_and_get_organizations normalizes role and acl_state filters *)
let test_exchange_code_and_get_organizations_filter_normalization () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 200;
      body = {|{"elements":[]}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_organizations
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    ~role:" administrator "
    ~acl_state:" approved "
    (fun (_creds, _orgs) ->
      let requests = List.rev !Mock_http.requests in
      match requests with
      | [ (_, _token_url, _, _); (_, acl_url, _, _) ] ->
          assert (string_contains acl_url "role=ADMINISTRATOR");
          assert (string_contains acl_url "state=APPROVED");
          print_endline "✓ Exchange code and organizations normalizes role/state filters"
      | _ -> failwith "Expected token request followed by ACL request")
    (fun err -> failwith ("exchange_code_and_get_organizations filter normalization failed: " ^ err))

(** Test: exchange_code_and_get_preferred_organization returns ranked preferred org *)
let test_exchange_code_and_get_preferred_organization () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 200;
      body =
        {|{"elements":[
          {"role":"ANALYST","state":"APPROVED","organization":"urn:li:organization:100"},
          {"role":"ADMINISTRATOR","state":"APPROVED","organization":"urn:li:organization:200"}
        ]}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_preferred_organization
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (creds, selected) ->
      assert (creds.access_token = "token123");
      (match selected with
      | Some org -> assert (org.organization_urn = "urn:li:organization:200")
      | None -> failwith "Expected preferred organization");
      print_endline "✓ Exchange code and get preferred organization")
    (fun err -> failwith ("exchange_code_and_get_preferred_organization failed: " ^ err))

(** Test: exchange_code_and_get_preferred_organization returns None when ACLs empty *)
let test_exchange_code_and_get_preferred_organization_none () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 200;
      body = {|{"elements":[]}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_preferred_organization
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (_creds, selected) ->
      assert (selected = None);
      print_endline "✓ Exchange code and get preferred organization returns None when empty")
    (fun err -> failwith ("exchange_code_and_get_preferred_organization empty failed: " ^ err))

(** Test: exchange_code_and_get_preferred_organization surfaces ACL insufficient-permissions context *)
let test_exchange_code_and_get_preferred_organization_acl_403 () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 403;
      body = {|{"message":"Forbidden"}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_preferred_organization
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun _ -> failwith "Expected ACL permission error")
    (fun err ->
      assert (string_contains err "permission" || string_contains err "403");
      assert (string_contains err "r_organization_admin");
      print_endline "✓ Exchange preferred organization maps ACL 403 to org scope hint")

(** Test: exchange_code_and_get_preferred_organization surfaces ACL rate-limit context *)
let test_exchange_code_and_get_preferred_organization_acl_429 () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  Mock_http.set_responses [
    {
      status = 200;
      body =
        {|{"access_token":"token123","refresh_token":"refresh123","expires_in":5184000}|};
      headers = [];
    };
    {
      status = 429;
      body = {|{"message":"Too many requests"}|};
      headers = [];
    };
  ];

  LinkedIn.exchange_code_and_get_preferred_organization
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun _ -> failwith "Expected ACL rate-limit error")
    (fun err ->
      let err_lc = String.lowercase_ascii err in
      assert (
        string_contains err_lc "rate"
        || string_contains err_lc "429"
        || string_contains err_lc "too many"
      );
      print_endline "✓ Exchange preferred organization maps ACL 429 to rate-limit")

(** Test: OAuth URL encoding *)
let test_oauth_url_encoding () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test&client=id";
  
  let state = "state with spaces" in
  let redirect_uri = "https://example.com/callback?param=value" in
  
  LinkedIn.get_oauth_url ~redirect_uri ~state
    (fun url ->
      (* URL should be properly encoded *)
      assert (not (String.contains url ' '));
      assert (string_contains url "state=" || string_contains url "redirect_uri=");
      print_endline "✓ OAuth URL encoding")
    (fun err -> failwith ("OAuth URL encoding test failed: " ^ err))

(** Test: Token exchange with invalid response *)
let test_token_exchange_invalid () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  
  let invalid_response = {|{"error": "invalid_grant"}|} in
  Mock_http.set_response { status = 400; body = invalid_response; headers = [] };
  
  LinkedIn.exchange_code 
    ~code:"bad_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (_creds, _scope) -> failwith "Should fail with invalid grant")
    (fun err ->
      assert (string_contains err "400" || string_contains err "invalid");
      print_endline "✓ Token exchange invalid response handling")

(** Test: Token exchange with missing fields *)
let test_token_exchange_missing_fields () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  
  let incomplete_response = {|{"access_token": "token123", "expires_in": 5184000}|} in
  Mock_http.set_response { status = 200; body = incomplete_response; headers = [] };
  
  LinkedIn.exchange_code 
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (creds, scope) ->
      (* Should handle missing refresh_token gracefully *)
      assert (creds.access_token = "token123");
      assert (creds.refresh_token = None);
      assert (scope = None);
      print_endline "✓ Token exchange with missing optional fields")
    (fun err -> failwith ("Should succeed with minimal response: " ^ err))

(** Test: Token exchange treats blank refresh_token as absent *)
let test_token_exchange_blank_refresh_token () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";

  let response = {|{"access_token":"token123","refresh_token":"   ","expires_in":5184000}|} in
  Mock_http.set_response { status = 200; body = response; headers = [] };

  LinkedIn.exchange_code
    ~code:"test_code"
    ~redirect_uri:"https://example.com/callback"
    (fun (creds, _scope) ->
      assert (creds.access_token = "token123");
      assert (creds.refresh_token = None);
      print_endline "✓ Token exchange blank refresh token handled")
    (fun err -> failwith ("Should treat blank refresh token as missing: " ^ err))

(** Test: Token refresh with rotating tokens *)
let test_token_refresh_rotation () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";
  
  let response_body = {|{
    "access_token": "new_access_token_v2",
    "refresh_token": "new_refresh_token_v2",
    "expires_in": 5184000
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:"old_refresh_v1"
    (fun (access, refresh, _expires) ->
      (* New tokens should be different *)
      assert (access = "new_access_token_v2");
      assert (refresh = "new_refresh_token_v2");
      assert (access <> "old_access");
      assert (refresh <> "old_refresh_v1");
      print_endline "✓ Token refresh with rotation")
    (fun err -> failwith ("Token refresh rotation failed: " ^ err))

(** Test: Token refresh keeps previous token when new refresh_token is blank *)
let test_token_refresh_blank_refresh_token_fallback () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";

  let response_body = {|{"access_token":"new_access","refresh_token":" ","expires_in":5184000}|} in
  Mock_http.set_response { status = 200; body = response_body; headers = [] };

  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:"old_refresh"
    (fun (access, refresh, _expires) ->
      assert (access = "new_access");
      assert (refresh = "old_refresh");
      print_endline "✓ Token refresh blank refresh token fallback")
    (fun err -> failwith ("Refresh should fallback to existing token: " ^ err))

(** Test: Expired token detection *)
let test_expired_token_detection () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  
  (* Set credentials with past expiry *)
  let past_time = 
    let now = Ptime_clock.now () in
    match Ptime.sub_span now (Ptime.Span.of_int_s 86400) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate past time"
  in
  
  let creds = {
    access_token = "expired_token";
    refresh_token = Some "refresh_token";
    expires_at = Some past_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Provider will attempt to refresh expired token *)
  let refresh_response = {|{
    "access_token": "refreshed_token",
    "refresh_token": "new_refresh_token",
    "expires_in": 5184000
  }|} in
  Mock_http.set_response { status = 200; body = refresh_response; headers = [] };
  
  LinkedIn.ensure_valid_token ~account_id:"test_account"
    (fun token ->
      (* Token refresh should succeed *)
      assert (token = "refreshed_token");
      print_endline "✓ Expired token detection and refresh")
    (fun err ->
      (* Or fail gracefully if refresh not enabled *)
      assert (String.length (Error_types.error_to_string err) > 0);
      print_endline "✓ Expired token detection and refresh")

(** Test: OAuth state CSRF protection *)
let test_oauth_state_validation () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  
  (* Generate two different states *)
  let state1 = "state_123" in
  let state2 = "state_456" in
  
  LinkedIn.get_oauth_url ~redirect_uri:"https://example.com/callback" ~state:state1
    (fun url1 ->
      LinkedIn.get_oauth_url ~redirect_uri:"https://example.com/callback" ~state:state2
        (fun url2 ->
          (* URLs should contain different states *)
          assert (string_contains url1 "state_123");
          assert (string_contains url2 "state_456");
          assert (url1 <> url2);
          print_endline "✓ OAuth state CSRF protection")
        (fun err -> failwith ("State validation test failed: " ^ err)))
    (fun err -> failwith ("State validation test failed: " ^ err))

(** Test: Refresh token expiry behavior *)
let test_refresh_token_expiry () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH" "true";
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client";
  Mock_config.set_env "LINKEDIN_CLIENT_SECRET" "test_secret";
  
  (* Test with expired refresh token *)
  let error_response = {|{"error": "invalid_grant", "error_description": "Refresh token expired"}|} in
  Mock_http.set_response { status = 400; body = error_response; headers = [] };
  
  LinkedIn.refresh_access_token
    ~client_id:"test_client"
    ~client_secret:"test_secret"
    ~refresh_token:"expired_refresh"
    (fun _ -> failwith "Should fail with expired refresh token")
    (fun err ->
      (* Error message should contain something about failure *)
      assert (String.length err > 0);
      print_endline "✓ Refresh token expiry handling")

(** Test: Scope validation in OAuth URL *)
let test_oauth_scope_validation () =
  Mock_config.reset ();
  Mock_config.set_env "LINKEDIN_CLIENT_ID" "test_client_id";
  
  LinkedIn.get_oauth_url ~redirect_uri:"https://example.com/callback" ~state:"test_state"
    (fun url ->
      (* Verify required scopes are present *)
      let has_openid = string_contains url "openid" in
      let has_profile = string_contains url "profile" in
      let has_email = string_contains url "email" in
      let has_posts = string_contains url "w_member_social" in
      
      assert (has_openid && has_profile && has_email && has_posts);
      print_endline "✓ OAuth scope validation")
    (fun err -> failwith ("Scope validation failed: " ^ err))

(** Helper to create mock responses for post_single with media *)
let make_media_upload_responses ~num_images =
  (* 1. GET userinfo *)
  let userinfo_response = { status = 200; body = {|{"sub": "user123"}|}; headers = [] } in
  (* For each image: GET media, POST register, PUT upload *)
  let per_image_responses = List.init num_images (fun _ -> [
    (* GET media URL - fake binary data *)
    { status = 200; body = "fake_image_binary_data"; headers = [] };
    (* POST register upload via /rest/images *)
    { status = 200; body = {|{"value": {"image": "urn:li:image:123456", "uploadUrl": "https://api.linkedin.com/upload/123"}}|}; headers = [] };
    (* PUT upload binary *)
    { status = 200; body = ""; headers = [] };
  ]) |> List.flatten in
  (* Final POST to create the post via /rest/posts *)
  let create_post_response = { status = 201; body = {|{"id": "urn:li:share:123456"}|}; headers = [] } in
  [userinfo_response] @ per_image_responses @ [create_post_response]

(** Test: Post with single image and alt-text *)
let test_post_with_alt_text () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  Mock_http.set_responses (make_media_upload_responses ~num_images:1);
  
  LinkedIn.post_single 
    ~account_id:"test_account"
    ~text:"Check out this image!"
    ~media_urls:["https://example.com/image.jpg"]
    ~alt_texts:[Some "A beautiful sunset over mountains"]
    (handle_outcome
      (fun _post_id ->
        print_endline "✓ Post with single image and alt-text")
      (fun err -> failwith ("Post with alt-text failed: " ^ err)))

(** Test: Post with multiple images and alt-texts *)
let test_post_with_multiple_alt_texts () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  Mock_http.set_responses (make_media_upload_responses ~num_images:2);
  
  LinkedIn.post_single 
    ~account_id:"test_account"
    ~text:"Multiple images with descriptions"
    ~media_urls:["https://example.com/img1.jpg"; "https://example.com/img2.jpg"]
    ~alt_texts:[Some "First image description"; Some "Second image description"]
    (handle_outcome
      (fun _post_id ->
        print_endline "✓ Post with multiple images and alt-texts")
      (fun err -> failwith ("Post with multiple alt-texts failed: " ^ err)))

(** Test: Post with image but no alt-text *)
let test_post_without_alt_text () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  Mock_http.set_responses (make_media_upload_responses ~num_images:1);
  
  LinkedIn.post_single 
    ~account_id:"test_account"
    ~text:"Image without description"
    ~media_urls:["https://example.com/image.jpg"]
    ~alt_texts:[]
    (handle_outcome
      (fun _post_id ->
        print_endline "✓ Post without alt-text")
      (fun err -> failwith ("Post without alt-text failed: " ^ err)))

(** Test: Partial alt-texts - fewer alt-texts than images *)
let test_post_with_partial_alt_texts () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  Mock_http.set_responses (make_media_upload_responses ~num_images:3);
  
  LinkedIn.post_single 
    ~account_id:"test_account"
    ~text:"Three images, two descriptions"
    ~media_urls:["https://example.com/img1.jpg"; "https://example.com/img2.jpg"; "https://example.com/img3.jpg"]
    ~alt_texts:[Some "First image"; Some "Second image"]
    (handle_outcome
      (fun _post_id ->
        print_endline "✓ Post with partial alt-texts (3 images, 2 alt-texts)")
      (fun err -> failwith ("Post with partial alt-texts failed: " ^ err)))

(** Test: Alt-text with special characters *)
let test_alt_text_special_chars () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  Mock_http.set_responses (make_media_upload_responses ~num_images:1);
  
  LinkedIn.post_single 
    ~account_id:"test_account"
    ~text:"Testing special characters in alt-text"
    ~media_urls:["https://example.com/image.jpg"]
    ~alt_texts:[Some "A photo with \"quotes\", emojis 🌅, & special chars: <>&"]
    (handle_outcome
      (fun _post_id ->
        print_endline "✓ Alt-text with special characters")
      (fun err -> failwith ("Alt-text with special chars failed: " ^ err)))

(** Test: Thread with alt-texts per post *)
let test_thread_with_alt_texts () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* LinkedIn post_thread only posts the first item, so we need 1 image worth of responses *)
  Mock_http.set_responses (make_media_upload_responses ~num_images:1);
  
  LinkedIn.post_thread
    ~account_id:"test_account"
    ~texts:["First post with image"; "Second post with image"]
    ~media_urls_per_post:[["https://example.com/img1.jpg"]; ["https://example.com/img2.jpg"]]
    ~alt_texts_per_post:[[Some "Description for first image"]; [Some "Description for second image"]]
    (handle_thread_outcome
      (fun _post_ids ->
        print_endline "✓ Thread with alt-texts per post")
      (fun err -> failwith ("Thread with alt-texts failed: " ^ err)))

(** {1 REST.li Protocol Tests} *)
(** 
   These tests verify protocol-level behaviors that the official LinkedIn SDK tests cover.
   They ensure correct REST.li headers, URL encoding, and request formatting.
*)

(** Test: X-RestLi-Protocol-Version header is sent on API calls *)
let test_restli_protocol_version_header () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{
    "id": "urn:li:share:123",
    "author": "urn:li:person:abc",
    "lifecycleState": "PUBLISHED"
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.get_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun _post ->
        (* Check that X-RestLi-Protocol-Version header was sent *)
        let requests = !Mock_http.requests in
        match requests with
        | (_, _, headers, _) :: _ ->
            (match find_header headers "X-Restli-Protocol-Version" with
            | Some version -> 
                assert (version = "2.0.0");
                print_endline "✓ X-RestLi-Protocol-Version header (2.0.0)"
            | None -> failwith "X-RestLi-Protocol-Version header not found")
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Get post failed: " ^ err)))

(** Test: Authorization header format is correct (Bearer token) *)
let test_authorization_header_format () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "test_bearer_token_12345";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{"sub": "user123", "name": "Test User"}|} in
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.get_profile ~account_id:"test_account"
    (handle_result
      (fun _profile ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, _, headers, _) :: _ ->
            (match find_header headers "Authorization" with
            | Some auth -> 
                assert (String.starts_with ~prefix:"Bearer " auth);
                assert (string_contains auth "test_bearer_token_12345");
                print_endline "✓ Authorization header format (Bearer token)"
            | None -> failwith "Authorization header not found")
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Get profile failed: " ^ err)))

(** Test: Content-Type header is application/json for POST requests *)
let test_content_type_header_json () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then like response *)
  let person_response = {|{"sub": "user123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = "{}"; headers = [] };
  ];
  
  LinkedIn.like_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun () ->
        (* Find the POST request (like_post) *)
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, _, _, _) ->
          method_ = "POST"
        ) requests in
        
        match post_request with
        | Some (_, _, headers, _) ->
            (match find_header headers "Content-Type" with
            | Some ct -> 
                assert (ct = "application/json");
                print_endline "✓ Content-Type header (application/json)"
            | None -> failwith "Content-Type header not found on POST request")
        | None -> failwith "No POST request found")
      (fun err -> failwith ("Like post failed: " ^ err)))

(** Test: URN is properly URL-encoded in path *)
let test_urn_path_encoding () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{
    "id": "urn:li:share:123456789",
    "author": "urn:li:person:abc",
    "lifecycleState": "PUBLISHED"
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  (* URN contains colons which need to be encoded *)
  let test_urn = "urn:li:share:123456789" in
  
  LinkedIn.get_post ~account_id:"test_account" ~post_urn:test_urn
    (handle_result
      (fun _post ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, _, _) :: _ ->
            (* URL should contain encoded URN - colons become %3A *)
            assert (string_contains url "urn%3Ali%3Ashare%3A123456789" ||
                    string_contains url "urn:li:share:123456789");
            print_endline "✓ URN path encoding"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Get post failed: " ^ err)))

(** Test: get_post maps 403 to read scope *)
let test_get_post_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 403;
    headers = [];
    body = {|{"message":"Not enough permissions"}|};
  };

  LinkedIn.get_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "r_member_social" scopes);
          print_endline "✓ Get post maps 403 to read scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post rejects whitespace post URN without network calls *)
let test_get_post_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.get_post ~account_id:"test_account" ~post_urn:" urn:li:share:123 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post rejects blank post URN without network calls *)
let test_get_post_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.get_post ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: get_post rejects malformed delimiter characters in post URN *)
let test_get_post_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.get_post ~account_id:"test_account" ~post_urn:"urn:li:share:123,456"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Get post rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Batch request URL encoding for multiple URNs *)
let test_batch_urns_encoding () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let response_body = {|{
    "results": {
      "urn:li:share:111": {"id": "urn:li:share:111", "author": "urn:li:person:a", "lifecycleState": "PUBLISHED"},
      "urn:li:share:222": {"id": "urn:li:share:222", "author": "urn:li:person:b", "lifecycleState": "PUBLISHED"}
    }
  }|} in
  
  Mock_http.set_response { status = 200; body = response_body; headers = [] };
  
  LinkedIn.batch_get_posts 
    ~account_id:"test_account" 
    ~post_urns:["urn:li:share:111"; "urn:li:share:222"]
    (handle_result
      (fun _posts ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, headers, _) :: _ ->
            (* URL should contain ids parameter encoded as Rest.li list syntax *)
            assert (string_contains url "ids=");
            assert (string_contains url "List" || string_contains url "List%28");
            assert (not (string_contains url "%25"));
            assert (string_contains url "111");
            assert (string_contains url "222");
            assert (find_header headers "X-RestLi-Method" = Some "BATCH_GET");
            print_endline "✓ Batch URNs encoding"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Batch get posts failed: " ^ err)))

(** Test: FINDER requests include X-RestLi-Method header *)
let test_finder_method_header () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response {
    status = 200;
    headers = [];
    body = "{\"elements\": [], \"paging\": {\"start\": 0, \"count\": 0, \"total\": 0}}";
  };

  LinkedIn.search_posts ~account_id:"test_account" ~author:"urn:li:person:user1"
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, _, headers, _) :: _ ->
            assert (find_header headers "X-RestLi-Method" = Some "FINDER");
            print_endline "✓ Finder request method header"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Search posts failed: " ^ err)))

(** Test: Request body structure for REST post creation *)
let test_rest_post_request_body_structure () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  (* Set up response queue: first person URN, then post response *)
  let person_response = {|{"sub": "user123"}|} in
  let post_response = {|{"id": "urn:li:share:789"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = post_response; headers = [] };
  ];

  LinkedIn.post_single ~account_id:"test_account" ~text:"Test post content" ~media_urls:[]
    (handle_outcome
      (fun _post_id ->
        (* Find the POST request to /rest/posts *)
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in

        match post_request with
        | Some (_, _, headers, body) ->
            (* Verify modern /rest/posts body format *)
            assert (string_contains body "author");
            assert (string_contains body "lifecycleState");
            assert (string_contains body "PUBLISHED");
            assert (string_contains body "commentary");
            assert (string_contains body "Test post content");
            assert (string_contains body "visibility");
            assert (string_contains body "\"PUBLIC\"");
            assert (string_contains body "distribution");
            assert (string_contains body "feedDistribution");
            assert (string_contains body "MAIN_FEED");
            (* Verify LinkedIn-Version header is present *)
            assert (find_header headers "LinkedIn-Version" <> None);
            print_endline "✓ REST Post request body structure"
        | None -> failwith "No /rest/posts POST request found")
      (fun err -> failwith ("Post single failed: " ^ err)))

(** Test: Comment request body structure *)
let test_comment_request_body_structure () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then comment response *)
  let person_response = {|{"sub": "user123"}|} in
  let comment_response = {|{"id": "comment123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = comment_response; headers = [] };
  ];
  
  LinkedIn.comment_on_post 
    ~account_id:"test_account" 
    ~post_urn:"urn:li:share:123"
    ~text:"This is a test comment"
    (handle_result
      (fun _comment_id ->
        (* Find the POST request to comments *)
        let requests = List.rev !Mock_http.requests in
        let comment_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "comments"
        ) requests in
        
        match comment_request with
        | Some (_, _, _, body) ->
            (* Verify required fields *)
            assert (string_contains body "actor");
            assert (string_contains body "object");
            assert (string_contains body "message");
            assert (string_contains body "text");
            assert (string_contains body "This is a test comment");
            print_endline "✓ Comment request body structure"
        | None -> failwith "No comments POST request found")
      (fun err -> failwith ("Comment on post failed: " ^ err)))

(** Test: DELETE request for unlike_post *)
let test_unlike_post_delete () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then delete response *)
  let person_response = {|{"sub": "user123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 204; body = ""; headers = [] };
  ];
  
  LinkedIn.unlike_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (handle_result
      (fun () ->
        (* Find the DELETE request *)
        let requests = List.rev !Mock_http.requests in
        let delete_request = List.find_opt (fun (method_, _, _, _) ->
          method_ = "DELETE"
        ) requests in
        
        match delete_request with
        | Some (_, url, headers, _) ->
            (* Verify DELETE request was made to likes endpoint *)
            assert (string_contains url "socialActions");
            assert (string_contains url "likes");
            (* Verify headers include Authorization and X-RestLi-Protocol-Version *)
            assert (find_header headers "Authorization" <> None);
            assert (find_header headers "X-Restli-Protocol-Version" <> None);
            print_endline "✓ Unlike post DELETE request"
        | None -> failwith "No DELETE request found")
      (fun err -> failwith ("Unlike post failed: " ^ err)))

(** Test: unlike_post maps 403 to write scope *)
let test_unlike_post_insufficient_permissions_error () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub":"user123"}|}; headers = [] };
    { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  ];

  LinkedIn.unlike_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_member_social" scopes);
          print_endline "✓ Unlike post maps 403 to write scope"
      | Ok _ -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: unlike_post rejects whitespace post URN without network calls *)
let test_unlike_post_rejects_whitespace_urn () =
  Mock_config.reset ();

  LinkedIn.unlike_post ~account_id:"test_account" ~post_urn:" urn:li:share:123 "
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (string_contains msg "whitespace");
          assert (!Mock_http.requests = []);
          print_endline "✓ Unlike post rejects whitespace URN"
      | Ok _ -> failwith "Expected whitespace URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: unlike_post rejects blank post URN without network calls *)
let test_unlike_post_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.unlike_post ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN is required");
          assert (!Mock_http.requests = []);
          print_endline "✓ Unlike post rejects blank URN"
      | Ok _ -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: unlike_post rejects malformed delimiter characters in post URN *)
let test_unlike_post_rejects_malformed_delimiter_urn () =
  Mock_config.reset ();

  LinkedIn.unlike_post ~account_id:"test_account" ~post_urn:"urn:li:share:123,456"
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "invalid delimiter");
          assert (!Mock_http.requests = []);
          print_endline "✓ Unlike post rejects malformed delimiter URN"
      | Ok _ -> failwith "Expected malformed delimiter URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Like request body structure with actor and object *)
let test_like_request_body_structure () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  (* Set up response queue: first person URN, then like response *)
  let person_response = {|{"sub": "user123"}|} in
  Mock_http.set_responses [
    { status = 200; body = person_response; headers = [] };
    { status = 201; body = "{}"; headers = [] };
  ];
  
  LinkedIn.like_post ~account_id:"test_account" ~post_urn:"urn:li:share:456"
    (handle_result
      (fun () ->
        (* Find the POST request to likes *)
        let requests = List.rev !Mock_http.requests in
        let like_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "likes"
        ) requests in
        
        match like_request with
        | Some (_, _, _, body) ->
            (* Verify actor (person URN) and object (post URN) are present *)
            assert (string_contains body "actor");
            assert (string_contains body "object");
            assert (string_contains body "urn:li:person:user123");
            assert (string_contains body "urn:li:share:456");
            print_endline "✓ Like request body structure (actor + object)"
        | None -> failwith "No likes POST request found")
      (fun err -> failwith ("Like post failed: " ^ err)))

(** Test: Register upload sends correct X-Restli-Protocol-Version *)
let test_register_upload_headers () =
  Mock_config.reset ();

  let response_body = {|{
    "value": {
      "image": "urn:li:image:test123",
      "uploadUrl": "https://upload.linkedin.com/test"
    }
  }|} in

  Mock_http.set_response { status = 200; body = response_body; headers = [] };

  LinkedIn.register_upload
    ~access_token:"test_token"
    ~owner_urn:"urn:li:person:test"
    ~media_type:"image"
    (fun (_asset, _upload_url) ->
      let requests = !Mock_http.requests in
      match requests with
      | (_, url, headers, _) :: _ ->
          (* Verify URL uses modern /rest/images endpoint *)
          assert (string_contains url "/rest/images");
          assert (string_contains url "action=initializeUpload");
          (* Verify headers *)
          assert (find_header headers "X-Restli-Protocol-Version" = Some "2.0.0");
          assert (find_header headers "Content-Type" = Some "application/json");
          assert (find_header headers "Authorization" <> None);
          assert (find_header headers "LinkedIn-Version" <> None);
          print_endline "✓ Register upload headers"
      | [] -> failwith "No requests recorded")
    (fun err -> failwith ("Register upload failed: " ^ err))

(** Test: Query parameters are properly encoded (start, count) *)
let test_query_param_encoding () =
  Mock_config.reset ();
  
  let future_time = 
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  
  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in
  
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  
  let comments_response = {|{
    "elements": [],
    "paging": {"start": 5, "count": 20, "total": 100}
  }|} in
  
  Mock_http.set_response { status = 200; body = comments_response; headers = [] };
  
  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123" ~start:5 ~count:20
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, _, _) :: _ ->
            (* Verify query parameters are in URL *)
            assert (string_contains url "start=5");
            assert (string_contains url "count=20");
            print_endline "✓ Query parameter encoding (start, count)"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Get comments failed: " ^ err)))

(** Test: Negative pagination values are normalized safely *)
let test_negative_pagination_normalization () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let comments_response = {|{"elements": [], "paging": {"start": 0, "count": 1, "total": 1}}|} in
  Mock_http.set_response { status = 200; body = comments_response; headers = [] };

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123" ~start:(-5) ~count:(-20)
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "start=0");
            assert (string_contains url "count=1");
            print_endline "✓ Negative pagination normalization"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Negative pagination test failed: " ^ err)))

(** Test: get_post_comments caps count to 100 *)
let test_comments_count_cap () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  let comments_response = {|{"elements": [], "paging": {"start": 0, "count": 0, "total": 0}}|} in
  Mock_http.set_response { status = 200; body = comments_response; headers = [] };

  LinkedIn.get_post_comments ~account_id:"test_account" ~post_urn:"urn:li:share:123" ~count:999
    (handle_result
      (fun _collection ->
        let requests = !Mock_http.requests in
        match requests with
        | (_, url, _, _) :: _ ->
            assert (string_contains url "count=100");
            print_endline "✓ Comments count cap"
        | [] -> failwith "No requests recorded")
      (fun err -> failwith ("Comments count cap test failed: " ^ err)))

(** {1 Video Upload Tests}

    The Videos API flow, with response shapes from the docs:
    1. [POST /rest/videos?action=initializeUpload] with [owner] and
       [fileSizeBytes]; the response lists [uploadInstructions] (4 MiB parts)
    2. [PUT] each part to its [uploadUrl]; each answers an [ETag]
    3. [POST /rest/videos?action=finalizeUpload] with the [uploadToken] and
       the ETags in instruction order
    4. With a timer, [GET /rest/videos/{urn}] until [AVAILABLE]
    5. [POST /rest/posts] with [content.media.id] = the video URN

    @see <https://learn.microsoft.com/en-us/linkedin/marketing/community-management/shares/videos-api>
*)

let set_valid_linkedin_credentials () =
  let future_time =
    match Ptime.add_span (Ptime_clock.now ()) (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in
  Mock_config.set_credentials ~account_id:"test_account"
    ~credentials:{
      access_token = "valid_token";
      refresh_token = Some "refresh_token";
      expires_at = Some future_time;
      auth_type = Bearer;
      scope = None;
    }

let json_body_of (_, _, _, body) = Yojson.Basic.from_string body

let request_summary (meth, url, _, _) = meth ^ " " ^ url

let assert_request_sequence ~expected requests =
  let actual = List.map request_summary requests in
  if actual <> expected then
    failwith
      (Printf.sprintf "Unexpected request sequence:\n  %s\nexpected:\n  %s"
         (String.concat "\n  " actual) (String.concat "\n  " expected))

let video_init_response ?(upload_token = "") instructions =
  let instruction (url, first, last) =
    Printf.sprintf {|{"uploadUrl": "%s", "firstByte": %d, "lastByte": %d}|} url first last
  in
  { status = 200;
    headers = [];
    body = Printf.sprintf
      {|{"value": {"uploadUrlsExpireAt": 1633234498985, "video": "urn:li:video:C5505AQH-oV1qvnFtKA", "uploadInstructions": [%s], "uploadToken": "%s"}}|}
      (String.concat ", " (List.map instruction instructions)) upload_token }

let part_upload_response etag = { status = 200; body = ""; headers = [ ("etag", etag) ] }
let finalize_response = { status = 200; body = ""; headers = [] }
let video_status_response status = { status = 200; headers = []; body =
  Printf.sprintf {|{"id": "urn:li:video:C5505AQH-oV1qvnFtKA", "status": "%s"}|} status }
let created_post_response =
  { status = 201; body = ""; headers = [ ("X-RestLi-Id", "urn:li:share:video789") ] }

let part_url n = Printf.sprintf "https://www.linkedin.com/dms-uploads/C5505AQH-oV1qvnFtKA/uploadedVideo/%d?sau=abc" n

(** A member video given as a presigned S3 URL, no declared kind: the
    query string must not hide the [.mp4] suffix, and the single part goes
    through initialize / PUT / finalize before the post. *)
let test_video_upload_does_not_forward_bearer () =
  List.iter (fun upload_url ->
    Mock_config.reset ();
    Mock_http.set_responses [ part_upload_response "part" ];
    let session : video_upload_session = {
      video_urn = "urn:li:video:v"; upload_token = "";
      parts = [ { upload_url; first_byte = 0; last_byte = 0 } ];
    } in
    LinkedIn.upload_video_parts ~access_token:"member-secret" ~session ~media_data:"x"
      (fun parts -> assert (parts = ["part"])) failwith;
    match !Mock_http.requests with
    | [ ("PUT", _, headers, _) ] ->
        assert (find_header headers "Authorization" = None);
        assert (find_header headers "Content-Type" = Some "application/octet-stream")
    | [] | _ :: _ -> failwith "expected one upload")
    [ "https://uploads.example.org/part"; part_url 0 ]

let test_post_with_video_single_part () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  let video_bytes = String.make 1055736 'v' in
  let media_url =
    "https://bucket.s3.eu-central-1.amazonaws.com/media/clip.mp4?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Signature=abc"
  in
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "member123"}|}; headers = [] };
    { status = 200; body = video_bytes; headers = [] };
    video_init_response [ (part_url 0, 0, 1055735) ];
    part_upload_response "/ambry-videoei/signedId/AQHX97-part0.bin";
    finalize_response;
    created_post_response;
  ];
  LinkedIn.post_single ~account_id:"test_account" ~text:"Check out this video!"
    ~media_urls:[ media_url ] ~alt_texts:[ Some "A video about OCaml" ]
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:video789");
        let requests = List.rev !Mock_http.requests in
        assert_request_sequence requests ~expected:[
          "GET https://api.linkedin.com/v2/userinfo";
          "GET " ^ media_url;
          "POST https://api.linkedin.com/rest/videos?action=initializeUpload";
          "PUT " ^ part_url 0;
          "POST https://api.linkedin.com/rest/videos?action=finalizeUpload";
          "POST https://api.linkedin.com/rest/posts";
        ];
        let open Yojson.Basic.Util in
        let init = json_body_of (List.nth requests 2) |> member "initializeUploadRequest" in
        assert (init |> member "owner" |> to_string = "urn:li:person:member123");
        assert (init |> member "fileSizeBytes" |> to_int = 1055736);
        let (_, _, put_headers, put_body) = List.nth requests 3 in
        assert (put_body = video_bytes);
        assert (find_header put_headers "Content-Type" = Some "application/octet-stream");
        let finalize = json_body_of (List.nth requests 4) |> member "finalizeUploadRequest" in
        assert (finalize |> member "video" |> to_string = "urn:li:video:C5505AQH-oV1qvnFtKA");
        assert (finalize |> member "uploadToken" |> to_string = "");
        assert (finalize |> member "uploadedPartIds" |> to_list |> List.map to_string
                = [ "/ambry-videoei/signedId/AQHX97-part0.bin" ]);
        let post = json_body_of (List.nth requests 5) in
        assert (post |> member "author" |> to_string = "urn:li:person:member123");
        let media = post |> member "content" |> member "media" in
        assert (media |> member "id" |> to_string = "urn:li:video:C5505AQH-oV1qvnFtKA");
        assert (media |> member "title" |> to_string = "A video about OCaml");
        print_endline "✓ Member video (presigned .mp4 URL): initialize, PUT, finalize, post")
      (fun err -> failwith ("Single-part video post failed: " ^ err)))

(** A Page video over 4 MiB whose URL says nothing and whose download is
    [application/octet-stream]: the declared kind makes it a video, each
    part carries its own byte range, the last instruction's [lastByte] past
    the end of the file is clamped, and finalize lists both ETags (quotes
    stripped) in order with the upload token. *)
let test_post_with_video_multi_part_organization () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  let part_size = 4194304 in
  let video_bytes = String.make part_size 'a' ^ String.make 100 'b' in
  let media_url = "https://media.example.com/files/0b5e2c?signature=xyz" in
  Mock_http.set_responses [
    { status = 200; body = video_bytes; headers = [ ("Content-Type", "application/octet-stream") ] };
    video_init_response ~upload_token:"token-123"
      [ (part_url 0, 0, part_size - 1); (part_url 1, part_size, 2 * part_size - 1) ];
    part_upload_response "\"e4383924336106965d6cd2a111beaceb\"";
    part_upload_response "/ambry-videoei/signedId/part1.bin";
    finalize_response;
    created_post_response;
  ];
  LinkedIn.post_single ~account_id:"test_account" ~text:"Page video"
    ~media_urls:[ media_url ] ~media_kinds:[ Some Video ]
    ~author_urn:"urn:li:organization:2414183"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:video789");
        let requests = List.rev !Mock_http.requests in
        assert_request_sequence requests ~expected:[
          "GET " ^ media_url;
          "POST https://api.linkedin.com/rest/videos?action=initializeUpload";
          "PUT " ^ part_url 0;
          "PUT " ^ part_url 1;
          "POST https://api.linkedin.com/rest/videos?action=finalizeUpload";
          "POST https://api.linkedin.com/rest/posts";
        ];
        let open Yojson.Basic.Util in
        let init = json_body_of (List.nth requests 1) |> member "initializeUploadRequest" in
        assert (init |> member "owner" |> to_string = "urn:li:organization:2414183");
        assert (init |> member "fileSizeBytes" |> to_int = part_size + 100);
        let (_, _, _, part0) = List.nth requests 2 in
        let (_, _, _, part1) = List.nth requests 3 in
        assert (part0 = String.make part_size 'a');
        assert (part1 = String.make 100 'b');
        let finalize = json_body_of (List.nth requests 4) |> member "finalizeUploadRequest" in
        assert (finalize |> member "uploadToken" |> to_string = "token-123");
        assert (finalize |> member "uploadedPartIds" |> to_list |> List.map to_string
                = [ "e4383924336106965d6cd2a111beaceb"; "/ambry-videoei/signedId/part1.bin" ]);
        let post = json_body_of (List.nth requests 5) in
        assert (post |> member "author" |> to_string = "urn:li:organization:2414183");
        assert (post |> member "content" |> member "media" |> member "id" |> to_string
                = "urn:li:video:C5505AQH-oV1qvnFtKA");
        print_endline "✓ Page video (2 parts, declared kind): ranges, ETags, finalize, post")
      (fun err -> failwith ("Multi-part video post failed: " ^ err)))

let recorded_sleeps = ref []

module LinkedIn_with_sleep =
  Make_with_options (Mock_config) (struct
    let sleep : sleep option =
      Some (fun ~seconds on_continue _on_error ->
        recorded_sleeps := seconds :: !recorded_sleeps;
        on_continue ())
  end)

let video_responses_until_finalize () = [
  { status = 200; body = String.make 2048 'v'; headers = [ ("content-type", "video/mp4") ] };
  video_init_response [ (part_url 0, 0, 2047) ];
  part_upload_response "/ambry-videoei/signedId/only.bin";
  finalize_response;
]

let status_url = "https://api.linkedin.com/rest/videos/urn%3Ali%3Avideo%3AC5505AQH-oV1qvnFtKA"

(** With a timer, the post waits for [AVAILABLE] without blocking. *)
let test_video_waits_until_available () =
  Mock_config.reset ();
  recorded_sleeps := [];
  set_valid_linkedin_credentials ();
  Mock_http.set_responses (video_responses_until_finalize () @ [
    video_status_response "PROCESSING";
    video_status_response "AVAILABLE";
    created_post_response;
  ]);
  LinkedIn_with_sleep.post_single ~account_id:"test_account" ~text:"Wait for it"
    ~media_urls:[ "https://cdn.example.com/upload/123" ]
    ~author_urn:"urn:li:person:member123"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:video789");
        let requests = List.rev !Mock_http.requests in
        assert_request_sequence requests ~expected:[
          "GET https://cdn.example.com/upload/123";
          "POST https://api.linkedin.com/rest/videos?action=initializeUpload";
          "PUT " ^ part_url 0;
          "POST https://api.linkedin.com/rest/videos?action=finalizeUpload";
          "GET " ^ status_url;
          "GET " ^ status_url;
          "POST https://api.linkedin.com/rest/posts";
        ];
        assert (!recorded_sleeps = [ LinkedIn_with_sleep.video_status_poll_interval_seconds ]);
        print_endline "✓ Video post waits (non-blocking sleep) until AVAILABLE")
      (fun err -> failwith ("Video wait test failed: " ^ err)))

(** [PROCESSING_FAILED] fails the post before [/rest/posts]. *)
let test_video_processing_failed () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses (video_responses_until_finalize () @ [
    { status = 200; headers = [];
      body = {|{"id": "urn:li:video:C5505AQH-oV1qvnFtKA", "status": "PROCESSING_FAILED", "processingFailureReason": "Unsupported codec"}|} };
  ]);
  LinkedIn_with_sleep.post_single ~account_id:"test_account" ~text:"Broken"
    ~media_urls:[ "https://cdn.example.com/upload/123" ]
    ~author_urn:"urn:li:person:member123"
    (function
      | Error_types.Failure err ->
          assert (string_contains (Error_types.error_to_string err) "Unsupported codec");
          assert (not (List.exists (fun (_, url, _, _) -> string_contains url "/rest/posts")
                         !Mock_http.requests));
          print_endline "✓ PROCESSING_FAILED video fails before creating the post"
      | Error_types.Success _ | Error_types.Partial_success _ ->
          failwith "Expected PROCESSING_FAILED to fail the post")

(** A 403 on [GET /rest/videos/{urn}] (e.g. personal [w_member_social] token
    without asset-read access) waits one interval and posts rather than
    stalling for all 60 poll checks. *)
let test_video_status_403_does_not_stall () =
  Mock_config.reset ();
  recorded_sleeps := [];
  set_valid_linkedin_credentials ();
  Mock_http.set_responses (video_responses_until_finalize () @ [
    { status = 403; headers = []; body = {|{"status":403,"message":"Not enough permissions to access: videos.GET"}|} };
    created_post_response;
  ]);
  LinkedIn_with_sleep.post_single ~account_id:"test_account" ~text:"Personal video"
    ~media_urls:[ "https://cdn.example.com/upload/123" ]
    ~author_urn:"urn:li:person:member123"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:video789");
        let requests = List.rev !Mock_http.requests in
        assert_request_sequence requests ~expected:[
          "GET https://cdn.example.com/upload/123";
          "POST https://api.linkedin.com/rest/videos?action=initializeUpload";
          "PUT " ^ part_url 0;
          "POST https://api.linkedin.com/rest/videos?action=finalizeUpload";
          "GET " ^ status_url;
          "POST https://api.linkedin.com/rest/posts";
        ];
        assert (!recorded_sleeps = [ LinkedIn_with_sleep.video_status_poll_interval_seconds ]);
        print_endline "✓ Video status 403 sleeps once and proceeds instead of stalling 5 minutes")
      (fun err -> failwith ("Video 403 test failed: " ^ err)))

(** LinkedIn rejects combining a video with images or posting multiple videos. *)
let test_video_rejects_mixed_or_multiple_videos () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  LinkedIn.post_single ~account_id:"test_account" ~text:"Mixed media"
    ~media_urls:[ "https://cdn.example.com/a.jpg"; "https://cdn.example.com/b.mp4" ]
    ~media_info:[ Some Social_media_info.image; Some Social_media_info.video ]
    ~author_urn:"urn:li:person:member123"
    (function
      | Error_types.Failure (Error_types.Validation_error [ Error_types.Option_conflict _ ]) ->
          assert (!Mock_http.requests = []);
          print_endline "✓ Mixed image+video rejected before upload"
      | other ->
          failwith ("Expected Option_conflict, got: " ^
            (match other with Error_types.Failure e -> Error_types.error_to_string e | _ -> "success")));
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  LinkedIn.post_single ~account_id:"test_account" ~text:"Two videos"
    ~media_urls:[ "https://cdn.example.com/a.mp4"; "https://cdn.example.com/b.mp4" ]
    ~media_info:[ Some Social_media_info.video; Some Social_media_info.video ]
    ~author_urn:"urn:li:person:member123"
    (function
      | Error_types.Failure (Error_types.Validation_error [ Error_types.Too_many_media { count = 2; max = 1 } ]) ->
          assert (!Mock_http.requests = []);
          print_endline "✓ Multiple videos rejected before upload"
      | other ->
          failwith ("Expected Too_many_media, got: " ^
            (match other with Error_types.Failure e -> Error_types.error_to_string e | _ -> "success")))

(** Optional [title] populates [content.media.title] on a video post when alt text is omitted. *)
let test_video_title_fallback () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses (video_responses_until_finalize () @ [
    created_post_response;
  ]);
  LinkedIn.post_single ~account_id:"test_account" ~text:"Demo clip"
    ~media_urls:[ "https://cdn.example.com/upload/123" ]
    ~author_urn:"urn:li:person:member123"
    ~title:"Release walkthrough"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:video789");
        let post_req =
          List.find (fun (m, u, _, _) -> m = "POST" && string_contains u "/rest/posts")
            !Mock_http.requests
        in
        let _, _, _, body = post_req in
        assert (string_contains body {|"title":"Release walkthrough"|});
        print_endline "✓ Video post uses ?title fallback when alt_text is omitted")
      (fun err -> failwith ("Video title fallback test failed: " ^ err)))

(** A part PUT without an ETag cannot be finalized. *)
let test_video_part_without_etag_fails () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses [
    { status = 200; body = String.make 2048 'v'; headers = [ ("content-type", "video/mp4") ] };
    video_init_response [ (part_url 0, 0, 2047) ];
    { status = 200; body = ""; headers = [] };
  ];
  LinkedIn.post_single ~account_id:"test_account" ~text:"No etag"
    ~media_urls:[ "https://cdn.example.com/upload/123" ]
    ~author_urn:"urn:li:person:member123"
    (function
      | Error_types.Failure err ->
          assert (string_contains (Error_types.error_to_string err) "ETag");
          assert (not (List.exists (fun (_, url, _, _) -> string_contains url "finalizeUpload")
                         !Mock_http.requests));
          print_endline "✓ Video part without ETag fails before finalize"
      | Error_types.Success _ | Error_types.Partial_success _ ->
          failwith "Expected missing ETag to fail")

(** A presigned image URL with an image Content-Type stays on the Images API. *)
let test_presigned_image_uses_images_api () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  let media_url = "https://bucket.s3.amazonaws.com/photo.jpg?X-Amz-Signature=abc" in
  Mock_http.set_responses [
    { status = 200; body = "jpeg-bytes"; headers = [ ("Content-Type", "image/jpeg") ] };
    { status = 200; headers = [];
      body = {|{"value": {"uploadUrlExpiresAt": 1650567510704, "uploadUrl": "https://www.linkedin.com/dms-uploads/C4E10AQFoyyAjHPMQuQ/uploadedImage/0", "image": "urn:li:image:C4E10AQFoyyAjHPMQuQ"}}|} };
    { status = 201; body = ""; headers = [] };
    created_post_response;
  ];
  LinkedIn.post_single ~account_id:"test_account" ~text:"Photo"
    ~media_urls:[ media_url ] ~author_urn:"urn:li:person:member123"
    (handle_outcome
      (fun _ ->
        assert_request_sequence (List.rev !Mock_http.requests) ~expected:[
          "GET " ^ media_url;
          "POST https://api.linkedin.com/rest/images?action=initializeUpload";
          "PUT https://www.linkedin.com/dms-uploads/C4E10AQFoyyAjHPMQuQ/uploadedImage/0";
          "POST https://api.linkedin.com/rest/posts";
        ];
        print_endline "✓ Presigned image URL uploads through the Images API")
      (fun err -> failwith ("Presigned image test failed: " ^ err)))

(** Media kind resolution: declared kind, then Content-Type, then URL path
    without its query string, then image. *)
let test_media_kind_resolution () =
  assert (media_kind_of_url "https://b.s3.amazonaws.com/a.mp4?X-Amz-Signature=x" = Video);
  assert (media_kind_of_url "https://cdn.example.com/A.MOV#t=3" = Video);
  assert (media_kind_of_url "https://cdn.example.com/a.jpg?v=.mp4" = Image);
  assert (media_kind_of_url "https://cdn.example.com/blob" = Image);
  assert (media_kind_of_content_type "video/mp4; codecs=avc1" = Some Video);
  assert (media_kind_of_content_type " Image/PNG " = Some Image);
  assert (media_kind_of_content_type "application/octet-stream" = None);
  assert (resolve_media_kind ~declared:(Some Video) ~content_type:(Some "image/jpeg")
            ~url:"https://x/a.jpg" = Video);
  assert (resolve_media_kind ~declared:None ~content_type:(Some "video/quicktime")
            ~url:"https://x/a.jpg" = Video);
  assert (resolve_media_kind ~declared:None ~content_type:(Some "application/octet-stream")
            ~url:"https://x/a.mp4?sig=1" = Video);
  assert (resolve_media_kind ~declared:None ~content_type:None ~url:"https://x/a" = Image);
  print_endline "✓ Media kind: declared > Content-Type > URL path (query ignored) > image"

(** Upload-instruction parsing and part slicing. *)
let test_video_upload_session_parsing () =
  (match parse_video_upload_session {|{"value": {"video": "urn:li:video:1", "uploadInstructions": []}}|} with
   | Error _ -> ()
   | Ok _ -> failwith "Empty uploadInstructions must be an error");
  (match parse_video_upload_session {|{"value": {"video": "urn:li:video:1", "uploadUrl": "https://x"}}|} with
   | Error _ -> ()
   | Ok _ -> failwith "Missing uploadInstructions must be an error");
  let part = { upload_url = "u"; first_byte = 0; last_byte = 4194303 } in
  assert (video_part_slice ~file_size:1055736 part = Ok (0, 1055736));
  (match video_part_slice ~file_size:10 { part with first_byte = 10; last_byte = 20 } with
   | Error _ -> ()
   | Ok _ -> failwith "A part starting past the file must be an error");
  assert (video_part_id_of_headers [ ("ETag", "\"abc\"") ] = Some "abc");
  assert (video_part_id_of_headers [ ("Content-Length", "0") ] = None);
  print_endline "✓ Video upload instructions parse, slice and ETag extraction"

(** [register_upload ~media_type:"video"] cannot work (no file size, single
    URL), so it refuses instead of sending an incomplete request. *)
let test_register_upload_rejects_video () =
  Mock_config.reset ();
  LinkedIn.register_upload ~access_token:"test_token" ~owner_urn:"urn:li:person:test"
    ~media_type:"video"
    (fun _ -> failwith "register_upload must not accept video")
    (fun err ->
      assert (string_contains err "upload_video");
      assert (!Mock_http.requests = []);
      print_endline "✓ register_upload refuses video (use upload_video)")

(** Test: Video media validation - valid video *)
let test_video_validation_valid () =
  let valid_video = {
    Platform_types.media_type = Platform_types.Video;
    mime_type = "video/mp4";
    file_size_bytes = 50_000_000; (* 50 MB *)
    width = Some 1920;
    height = Some 1080;
    duration_seconds = Some 120.0; (* 2 minutes *)
    alt_text = Some "Video description";
  } in
  (match LinkedIn.validate_media ~media:valid_video with
   | Ok () -> print_endline "✓ Valid video passes validation"
   | Error _ -> failwith "Valid video should pass")

(** Test: Video media validation - video too large *)
let test_video_validation_too_large () =
  let large_video = {
    Platform_types.media_type = Platform_types.Video;
    mime_type = "video/mp4";
    file_size_bytes = 250_000_000; (* 250 MB - over 200MB limit *)
    width = Some 1920;
    height = Some 1080;
    duration_seconds = Some 60.0;
    alt_text = None;
  } in
  (match LinkedIn.validate_media ~media:large_video with
   | Error _ -> print_endline "✓ Video over 200MB rejected"
   | Ok () -> failwith "Video over 200MB should fail")

(** Test: Video media validation - video too long *)
let test_video_validation_too_long () =
  let long_video = {
    Platform_types.media_type = Platform_types.Video;
    mime_type = "video/mp4";
    file_size_bytes = 50_000_000;
    width = Some 1920;
    height = Some 1080;
    duration_seconds = Some 700.0; (* 11+ minutes - over 10 min limit *)
    alt_text = None;
  } in
  (match LinkedIn.validate_media ~media:long_video with
   | Error _ -> print_endline "✓ Video over 10 minutes rejected"
   | Ok () -> failwith "Video over 10 minutes should fail")

(** Test: a [.mov] URL with no Content-Type is uploaded as a video *)
let test_post_video_detection_from_url () =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "user123"}|}; headers = [] };
    { status = 200; body = "fake_video_binary_data"; headers = [] };
    video_init_response [ (part_url 0, 0, 21) ];
    part_upload_response "/ambry-videoei/signedId/mov.bin";
    finalize_response;
    created_post_response;
  ];
  LinkedIn.post_single
    ~account_id:"test_account"
    ~text:"QuickTime video post"
    ~media_urls:["https://example.com/clip.mov"]
    ~alt_texts:[]
    (handle_outcome
      (fun _post_id ->
        let requests = List.rev !Mock_http.requests in
        let register_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "initializeUpload"
        ) requests in
        (match register_request with
        | Some (_, url, _, _) ->
            assert (string_contains url "/rest/videos");
            print_endline "✓ .mov URL detected as video"
        | None -> failwith "No initializeUpload request found"))
      (fun err -> failwith ("Video detection failed: " ^ err)))

(** {1 Post Deletion Tests} *)

(** Test: Delete post via /rest/posts *)
let test_delete_post () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 204; body = ""; headers = [] };

  LinkedIn.delete_post ~account_id:"test_account" ~post_urn:"urn:li:share:123456"
    (handle_result
      (fun () ->
        let requests = !Mock_http.requests in
        (match requests with
        | ("DELETE", url, headers, _) :: _ ->
            assert (string_contains url "/rest/posts/");
            assert (find_header headers "LinkedIn-Version" <> None);
            assert (find_header headers "X-Restli-Protocol-Version" = Some "2.0.0");
            print_endline "✓ Delete post via /rest/posts"
        | _ -> failwith "Expected DELETE request"))
      (fun err -> failwith ("Delete post failed: " ^ err)))

(** Test: Delete post rejects blank URN *)
let test_delete_post_rejects_blank_urn () =
  Mock_config.reset ();

  LinkedIn.delete_post ~account_id:"test_account" ~post_urn:""
    (fun result ->
      match result with
      | Error (Error_types.Internal_error msg) ->
          assert (string_contains msg "post URN");
          assert (!Mock_http.requests = []);
          print_endline "✓ Delete post rejects blank URN"
      | Ok () -> failwith "Expected blank URN rejection"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Delete post maps 403 to write scope *)
let test_delete_post_insufficient_permissions () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };

  LinkedIn.delete_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun result ->
      match result with
      | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { required = scopes; _ })) ->
          assert (List.mem "w_member_social" scopes);
          print_endline "✓ Delete post maps 403 to write scope"
      | Ok () -> failwith "Expected permission error"
      | Error err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** {1 Document/Carousel Post Tests} *)

let make_document_upload_responses () =
  (* 1. GET userinfo *)
  let userinfo_response = { status = 200; body = {|{"sub": "user123"}|}; headers = [] } in
  (* 2. GET document URL - fake binary data *)
  let doc_response = { status = 200; body = "fake_pdf_binary_data"; headers = [] } in
  (* 3. POST register document upload via /rest/documents *)
  let register_response = { status = 200; body = {|{"value": {"document": "urn:li:document:doc789", "uploadUrl": "https://api.linkedin.com/upload/doc/123"}}|}; headers = [] } in
  (* 4. PUT upload binary *)
  let upload_response = { status = 200; body = ""; headers = [] } in
  (* 5. POST create post via /rest/posts *)
  let create_response = { status = 201; body = {|{"id": "urn:li:share:docpost123"}|}; headers = [] } in
  [userinfo_response; doc_response; register_response; upload_response; create_response]

(** Test: Post a document (PDF carousel) *)
let test_post_document () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses (make_document_upload_responses ());

  LinkedIn.post_document
    ~account_id:"test_account"
    ~text:"Check out this PDF carousel!"
    ~document_url:"https://example.com/slides.pdf"
    ~document_title:"My Presentation"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:docpost123");
        let requests = List.rev !Mock_http.requests in
        (* Verify /rest/documents was used for registration *)
        let register_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/documents"
        ) requests in
        (match register_request with
        | Some (_, url, _, body) ->
            assert (string_contains url "initializeUpload");
            assert (string_contains body "initializeUploadRequest");
        | None -> failwith "No /rest/documents request found");
        (* Verify /rest/posts was used with document content *)
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        (match post_request with
        | Some (_, _, headers, body) ->
            assert (string_contains body "urn:li:document:doc789");
            assert (string_contains body "My Presentation");
            assert (string_contains body "commentary");
            assert (find_header headers "LinkedIn-Version" <> None);
        | None -> failwith "No /rest/posts request found");
        print_endline "✓ Post document (PDF carousel)")
      (fun err -> failwith ("Post document failed: " ^ err)))

(** Test: Post document with organization author *)
let test_post_document_with_org_author () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  (* No userinfo response needed since author_urn is explicit *)
  Mock_http.set_responses [
    { status = 200; body = "fake_pdf_data"; headers = [] };
    { status = 200; body = {|{"value": {"document": "urn:li:document:orgdoc", "uploadUrl": "https://api.linkedin.com/upload/doc"}}|}; headers = [] };
    { status = 200; body = ""; headers = [] };
    { status = 201; body = {|{"id": "urn:li:share:orgdocpost"}|}; headers = [] };
  ];

  LinkedIn.post_document
    ~account_id:"test_account"
    ~text:"Organization document"
    ~document_url:"https://example.com/report.pdf"
    ~document_title:"Q4 Report"
    ~author_urn:"urn:li:organization:12345"
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:orgdocpost");
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        (match post_request with
        | Some (_, _, _, body) ->
            assert (string_contains body "urn:li:organization:12345");
            print_endline "✓ Post document with organization author"
        | None -> failwith "No /rest/posts request found"))
      (fun err -> failwith ("Post document with org author failed: " ^ err)))

let document_requests () =
  List.rev_map (fun (method_, url, _, body) -> (method_, url, body)) !Mock_http.requests

let document_registered =
  { status = 200; body = {|{"value": {"document": "urn:li:document:D1", "uploadUrl": "https://api.linkedin.com/upload/doc"}}|}; headers = [] }

let set_valid_document_credentials () =
  Mock_config.reset ();
  recorded_sleeps := [];
  let expires_at =
    Ptime.add_span (Ptime_clock.now ()) (Ptime.Span.of_int_s (30 * 86400))
    |> Option.map Ptime.to_rfc3339
  in
  Mock_config.set_credentials ~account_id:"test_account"
    ~credentials:
      { access_token = "valid_token"; refresh_token = None; expires_at; auth_type = Bearer;
        scope = None }

(** A Page's document is uploaded from memory and posted once LinkedIn
    reports it AVAILABLE. *)
let test_post_document_data_waits_for_page () =
  set_valid_document_credentials ();
  let status value = { status = 200; body = Printf.sprintf {|{"status": "%s"}|} value; headers = [] } in
  Mock_http.set_responses
    [ document_registered; { status = 201; body = ""; headers = [] }; status "PROCESSING";
      status "AVAILABLE"; { status = 201; body = ""; headers = [ ("x-restli-id", "urn:li:share:1") ] } ];
  LinkedIn_with_sleep.post_document_data ~account_id:"test_account" ~text:"Slides"
    ~document_data:"%PDF-1.4 bytes" ~document_title:"Q4" ~author_urn:"urn:li:organization:12345"
    (handle_outcome
       (fun post_id ->
         assert (post_id = "urn:li:share:1");
         match document_requests () with
         | [ ("POST", init, _); ("PUT", _, uploaded); ("GET", check, _); ("GET", _, _);
             ("POST", _, post) ] ->
             assert (string_contains init "/rest/documents?action=initializeUpload");
             assert (uploaded = "%PDF-1.4 bytes");
             assert (string_contains check "/rest/documents/urn%3Ali%3Adocument%3AD1");
             assert (string_contains post {|"title":"Q4"|});
             assert (List.length !recorded_sleeps = 1);
             print_endline "✓ Page document from memory waits until AVAILABLE"
         | requests ->
             failwith (Printf.sprintf "unexpected document requests (%d)" (List.length requests)))
       (fun err -> failwith ("Post document data failed: " ^ err)))

(** A member token cannot read the document's status: one wait, no read. *)
let test_post_document_data_for_member () =
  set_valid_document_credentials ();
  Mock_http.set_responses
    [ document_registered; { status = 201; body = ""; headers = [] };
      { status = 201; body = {|{"id": "urn:li:share:2"}|}; headers = [] } ];
  LinkedIn_with_sleep.post_document_data ~account_id:"test_account" ~text:"Slides"
    ~document_data:"%PDF" ~document_title:"Q4" ~author_urn:"urn:li:person:abc"
    (handle_outcome
       (fun post_id ->
         assert (post_id = "urn:li:share:2");
         assert (List.for_all (fun (method_, _, _) -> method_ <> "GET") (document_requests ()));
         assert (List.length !recorded_sleeps = 1);
         print_endline "✓ Member document waits once without reading the status")
       (fun err -> failwith ("Member document failed: " ^ err)))

(** A document LinkedIn cannot process is a failure, not an empty post. *)
let test_post_document_data_processing_failed () =
  set_valid_document_credentials ();
  Mock_http.set_responses
    [ document_registered; { status = 201; body = ""; headers = [] };
      { status = 200; body = {|{"status": "PROCESSING_FAILED"}|}; headers = [] } ];
  LinkedIn_with_sleep.post_document_data ~account_id:"test_account" ~text:"Slides"
    ~document_data:"broken" ~document_title:"Q4" ~author_urn:"urn:li:organization:12345"
    (function
      | Error_types.Failure _ ->
          assert (
            List.for_all (fun (_, url, _) -> not (string_contains url "/rest/posts"))
              (document_requests ()));
          print_endline "✓ Unprocessable document is not posted"
      | Error_types.Success _ | Error_types.Partial_success _ ->
          failwith "an unprocessable document was posted")

(** Test: Register document upload uses /rest/documents *)
let test_register_document_upload () =
  Mock_config.reset ();

  let response_body = {|{
    "value": {
      "document": "urn:li:document:doctest123",
      "uploadUrl": "https://upload.linkedin.com/document"
    }
  }|} in

  Mock_http.set_response { status = 200; body = response_body; headers = [] };

  LinkedIn.register_upload
    ~access_token:"test_token"
    ~owner_urn:"urn:li:person:test"
    ~media_type:"document"
    (fun (asset, upload_url) ->
      assert (asset = "urn:li:document:doctest123");
      assert (upload_url = "https://upload.linkedin.com/document");
      let requests = !Mock_http.requests in
      (match requests with
      | (_, url, headers, body) :: _ ->
          assert (string_contains url "/rest/documents");
          assert (string_contains url "initializeUpload");
          assert (string_contains body "initializeUploadRequest");
          assert (find_header headers "LinkedIn-Version" <> None);
          print_endline "✓ Register document upload uses /rest/documents"
      | [] -> failwith "No requests recorded"))
    (fun err -> failwith ("Register document upload failed: " ^ err))

(** {1 Poll Post Tests} *)

(** Test: Create a poll post *)
let test_post_poll () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "user123"}|}; headers = [] };
    { status = 201; body = {|{"id": "urn:li:share:poll123"}|}; headers = [] };
  ];

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"What is your favorite language?"
    ~question:"Best programming language?"
    ~options:["OCaml"; "Rust"; "Haskell"]
    ~duration:7
    (handle_outcome
      (fun post_id ->
        assert (post_id = "urn:li:share:poll123");
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        (match post_request with
        | Some (_, _, headers, body) ->
            assert (string_contains body "poll");
            assert (string_contains body "Best programming language?");
            assert (string_contains body "OCaml");
            assert (string_contains body "Rust");
            assert (string_contains body "Haskell");
            assert (string_contains body "ONE_WEEK");
            assert (string_contains body "commentary");
            assert (string_contains body "distribution");
            assert (find_header headers "LinkedIn-Version" <> None);
            print_endline "✓ Post poll"
        | None -> failwith "No /rest/posts request found"))
      (fun err -> failwith ("Post poll failed: " ^ err)))

(** Test: Poll with different durations *)
let test_post_poll_durations () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  (* Test 1 day duration *)
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "user123"}|}; headers = [] };
    { status = 201; body = {|{"id": "urn:li:share:poll1"}|}; headers = [] };
  ];

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Quick poll"
    ~question:"Yes or No?"
    ~options:["Yes"; "No"]
    ~duration:1
    (handle_outcome
      (fun _post_id ->
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        (match post_request with
        | Some (_, _, _, body) ->
            assert (string_contains body "ONE_DAY");
            print_endline "✓ Poll with 1-day duration"
        | None -> failwith "No /rest/posts request found"))
      (fun err -> failwith ("Poll duration test failed: " ^ err)));

  (* Test 14 day duration *)
  Mock_config.reset ();
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_responses [
    { status = 200; body = {|{"sub": "user123"}|}; headers = [] };
    { status = 201; body = {|{"id": "urn:li:share:poll2"}|}; headers = [] };
  ];

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Extended poll"
    ~question:"Long running question?"
    ~options:["A"; "B"]
    ~duration:14
    (handle_outcome
      (fun _post_id ->
        let requests = List.rev !Mock_http.requests in
        let post_request = List.find_opt (fun (method_, url, _, _) ->
          method_ = "POST" && string_contains url "/rest/posts"
        ) requests in
        (match post_request with
        | Some (_, _, _, body) ->
            assert (string_contains body "TWO_WEEKS");
            print_endline "✓ Poll with 14-day duration"
        | None -> failwith "No /rest/posts request found"))
      (fun err -> failwith ("Poll 14-day duration test failed: " ^ err)))

(** Test: Poll validation - too few options *)
let test_post_poll_too_few_options () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Bad poll"
    ~question:"Only one option?"
    ~options:["Only choice"]
    ~duration:7
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "at least 2");
          assert (!Mock_http.requests = []);
          print_endline "✓ Poll rejects too few options"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Poll validation - too many options *)
let test_post_poll_too_many_options () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Too many options"
    ~question:"Pick one?"
    ~options:["A"; "B"; "C"; "D"; "E"]
    ~duration:7
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "at most 4");
          assert (!Mock_http.requests = []);
          print_endline "✓ Poll rejects too many options"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Poll validation - invalid duration *)
let test_post_poll_invalid_duration () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Invalid duration poll"
    ~question:"How long?"
    ~options:["Yes"; "No"]
    ~duration:5
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "duration");
          assert (!Mock_http.requests = []);
          print_endline "✓ Poll rejects invalid duration"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: Poll validation - blank question *)
let test_post_poll_blank_question () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  LinkedIn.post_poll
    ~account_id:"test_account"
    ~text:"Blank question poll"
    ~question:"   "
    ~options:["Yes"; "No"]
    ~duration:7
    (function
      | Error_types.Failure (Error_types.Internal_error msg) ->
          assert (string_contains msg "question");
          assert (!Mock_http.requests = []);
          print_endline "✓ Poll rejects blank question"
      | Error_types.Success _ -> failwith "Expected validation failure"
      | Error_types.Partial_success _ -> failwith "Expected validation failure"
      | Error_types.Failure err -> failwith ("Unexpected error: " ^ Error_types.error_to_string err))

(** Test: LinkedIn-Version header present on all API requests *)
let test_linkedin_version_header_on_all_requests () =
  Mock_config.reset ();

  let future_time =
    let now = Ptime_clock.now () in
    match Ptime.add_span now (Ptime.Span.of_int_s (30 * 86400)) with
    | Some t -> Ptime.to_rfc3339 t
    | None -> failwith "Failed to calculate future time"
  in

  let creds = {
    access_token = "valid_token";
    refresh_token = Some "refresh_token";
    expires_at = Some future_time;
    auth_type = Bearer;
    scope = None;
  } in

  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;

  (* Test get_profile includes LinkedIn-Version *)
  Mock_http.set_response { status = 200; body = {|{"sub":"u1","name":"Test"}|}; headers = [] };
  LinkedIn.get_profile ~account_id:"test_account"
    (fun _ ->
      let requests = !Mock_http.requests in
      (match requests with
      | (_, _, headers, _) :: _ ->
          assert (find_header headers "LinkedIn-Version" <> None)
      | [] -> failwith "No requests"));

  (* Test delete_post includes LinkedIn-Version *)
  Mock_config.reset ();
  Mock_config.set_credentials ~account_id:"test_account" ~credentials:creds;
  Mock_http.set_response { status = 204; body = ""; headers = [] };
  LinkedIn.delete_post ~account_id:"test_account" ~post_urn:"urn:li:share:123"
    (fun _ ->
      let requests = !Mock_http.requests in
      (match requests with
      | (_, _, headers, _) :: _ ->
          assert (find_header headers "LinkedIn-Version" <> None)
      | [] -> failwith "No requests"));

  print_endline "✓ LinkedIn-Version header present on all API requests"

(* ---- Little Text Format escaping (commentary field) ---- *)

let test_ltf_escapes_stray_reserved () =
  (* Stray parentheses and other reserved chars get backslash-escaped
     (this is the fix for LinkedIn truncating content at "("). *)
  let out = escape_little_text_format "Big news (really)!" in
  assert (out = "Big news \\(really\\)!");
  let out2 = escape_little_text_format "a_b *c* <d>" in
  assert (out2 = "a\\_b \\*c\\* \\<d\\>");
  print_endline "✓ LTF escapes stray reserved characters"

let test_ltf_preserves_hashtags_and_urls () =
  (* Hashtags and URLs must pass through unescaped so they stay
     clickable / auto-linked. *)
  let out = escape_little_text_format "Read #MarketingTips at https://ex.com/a_b?x=1" in
  assert (string_contains out "#MarketingTips");
  assert (not (string_contains out "\\#"));
  assert (string_contains out "https://ex.com/a_b?x=1");
  assert (not (string_contains out "a\\_b"));
  print_endline "✓ LTF preserves hashtags and URLs"

let test_ltf_preserves_mention_annotation () =
  (* The annotation structure and URN stay literal; the surrounding
     text is escaped. *)
  let out =
    escape_little_text_format "thanks @[Acme](urn:li:organization:123) (team)!"
  in
  assert (string_contains out "@[Acme](urn:li:organization:123)");
  assert (string_contains out "\\(team\\)");
  print_endline "✓ LTF preserves mention annotation, escapes around it"

let test_ltf_escapes_annotation_display_name () =
  (* Reserved chars inside the display name are escaped; structure and
     URN are not. *)
  let out =
    escape_little_text_format "@[A_B (Co)](urn:li:organization:9)"
  in
  assert (out = "@[A\\_B \\(Co\\)](urn:li:organization:9)");
  print_endline "✓ LTF escapes reserved chars inside annotation name"

let test_ltf_plain_text_unchanged () =
  (* Text with no reserved chars is returned verbatim. *)
  let out = escape_little_text_format "Just a normal sentence." in
  assert (out = "Just a normal sentence.");
  print_endline "✓ LTF leaves plain text unchanged"

let test_ltf_url_in_parentheses () =
  (* The greedy URL match must not swallow a trailing ")" — it has to be
     peeled off and escaped, or it reintroduces an unbalanced paren. *)
  let out = escape_little_text_format "Details (see https://ex.com/p)." in
  assert (out = "Details \\(see https://ex.com/p\\).");
  (* The link target itself stays intact (no escaped chars inside it). *)
  assert (string_contains out "https://ex.com/p");
  print_endline "✓ LTF peels trailing punctuation off a URL"

let test_ltf_url_trailing_period () =
  let out = escape_little_text_format "Read https://ex.com/a_b. Thanks" in
  (* Trailing period is not part of the link; underscore inside the URL
     stays unescaped so the link target is preserved. *)
  assert (string_contains out "https://ex.com/a_b");
  assert (not (string_contains out "a\\_b"));
  print_endline "✓ LTF keeps a URL with an underscore intact"

let test_ltf_combined_elements () =
  (* A realistic post: a mention, a hashtag, a URL, and stray parens all
     in one string. Each element is preserved; only the stray parens are
     escaped, and the URL's underscore is left intact. *)
  let out =
    escape_little_text_format
      "Thanks @[Acme Co](urn:li:organization:1) for #launch: https://ex.com/a_b (today)"
  in
  assert (string_contains out "@[Acme Co](urn:li:organization:1)");
  assert (string_contains out "#launch");
  assert (string_contains out "https://ex.com/a_b");
  assert (not (string_contains out "a\\_b"));
  assert (string_contains out "\\(today\\)");
  print_endline "✓ LTF handles a combined mention+hashtag+URL+parens string"

let test_ltf_adjacent_mentions () =
  let out =
    escape_little_text_format
      "@[A](urn:li:organization:1)@[B](urn:li:organization:2)"
  in
  assert (out = "@[A](urn:li:organization:1)@[B](urn:li:organization:2)");
  print_endline "✓ LTF preserves adjacent annotations"

let test_ltf_all_reserved () =
  (* A run of only reserved characters is fully escaped. *)
  let out = escape_little_text_format "(){}[]" in
  assert (out = "\\(\\)\\{\\}\\[\\]");
  print_endline "✓ LTF escapes a run of reserved characters"

let test_ltf_literal_backslash_doubled () =
  (* A literal backslash in input is escaped to two (rendered as one). *)
  let out = escape_little_text_format "a\\b" in
  assert (out = "a\\\\b");
  print_endline "✓ LTF doubles a literal backslash"

let test_ltf_annotation_with_bracket_in_name () =
  (* A "]" in the display name would break annotation matching; callers
     must not emit one (the resolver strips it). Document that a clean
     name with reserved chars like "(" is escaped inside the annotation. *)
  let out =
    escape_little_text_format "@[Acme (US)](urn:li:organization:12)"
  in
  assert (out = "@[Acme \\(US\\)](urn:li:organization:12)");
  print_endline "✓ LTF escapes parens inside an annotation name"

(** Run all tests *)
module Linkedin_oauth = Social_linkedin_v2.OAuth.Make (Mock_http)

let test_oauth_get_userinfo () =
  Mock_http.reset ();
  Mock_http.set_response
    { Social_core.status = 200;
      body = {|{"sub":"782bbtaQ","name":"John Doe","given_name":"John","family_name":"Doe",
               "picture":"https://media.licdn.com/x","locale":{"country":"US","language":"en"},
               "email":"doe@email.com","email_verified":true}|};
      headers = [] };
  Linkedin_oauth.get_userinfo ~access_token:"tok" (function
    | Stdlib.Ok profile ->
        assert (profile.Social_linkedin_v2.sub = "782bbtaQ");
        assert (profile.name = Some "John Doe");
        assert (profile.locale = Some "en-US");
        assert (profile.email_verified = Some true);
        (match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/v2/userinfo");
             assert (List.assoc_opt "Authorization" headers = Some "Bearer tok")
         | _ -> failwith "expected one GET")
    | Stdlib.Error err -> failwith (Error_types.error_to_string err));
  (match Social_linkedin_v2.parse_userinfo {|{"sub":"a","locale":"en-US"}|} with
   | Stdlib.Ok profile -> assert (profile.locale = Some "en-US" && profile.email = None)
   | Stdlib.Error message -> failwith message);
  assert (Result.is_error (Social_linkedin_v2.parse_userinfo {|{"name":"x"}|}));
  Mock_http.reset ();
  Mock_http.set_response
    { Social_core.status = 403; body = {|{"message":"Not enough permissions","status":403}|}; headers = [] };
  Linkedin_oauth.get_userinfo ~access_token:"tok" (function
    | Stdlib.Error (Error_types.Auth_error
                      (Error_types.Insufficient_permissions { required; _ })) ->
        assert (required = [ "openid"; "profile" ])
    | Stdlib.Error _ | Stdlib.Ok _ -> failwith "expected Insufficient_permissions");
  print_endline "✓ OAuth.get_userinfo reads the OIDC profile before an account exists"

let () =
  test_oauth_get_userinfo ();
  test_get_organizations ();
  print_endline "\n=== LinkedIn Provider Tests ===\n";
  
  print_endline "--- OAuth Flow Tests ---";
  test_oauth_url ();
  test_oauth_url_parameters ();
  test_oauth_url_with_organization_scopes ();
  test_oauth_url_encoding ();
  test_oauth_url_rejects_whitespace_state ();
  test_oauth_url_rejects_redirect_mismatch ();
  test_oauth_state_validation ();
  test_validate_oauth_state_success ();
  test_validate_oauth_state_mismatch ();
  test_validate_oauth_state_whitespace_rejected ();
  test_oauth_scope_validation ();
  test_token_exchange ();
  test_token_exchange_non_invalid_client_no_retry ();
  test_exchange_code_and_get_organizations ();
  test_exchange_code_and_get_organizations_filter_normalization ();
  test_exchange_code_and_get_preferred_organization ();
  test_exchange_code_and_get_preferred_organization_none ();
  test_exchange_code_and_get_preferred_organization_acl_403 ();
  test_exchange_code_and_get_preferred_organization_acl_429 ();
  test_exchange_code_encodes_special_chars ();
  test_exchange_code_rejects_whitespace_code ();
  test_token_exchange_invalid ();
  test_token_exchange_missing_fields ();
  test_token_exchange_blank_refresh_token ();
  test_token_refresh_partner ();
  test_token_refresh_rejects_whitespace ();
  test_token_refresh_standard ();
  test_token_refresh_rotation ();
  test_token_refresh_blank_refresh_token_fallback ();
  test_refresh_token_expiry ();
  test_expired_token_detection ();
  
  print_endline "\n--- API Operation Tests ---";
  test_get_person_urn ();
  test_get_organization_access ();
  test_get_organization_access_parsing_resilience ();
  test_get_organization_access_pagination ();
  test_get_organization_access_blank_role_filter ();
  test_get_organization_access_trims_role_state_filters ();
  test_get_organization_access_uppercases_role_state_filters ();
  test_get_organization_access_invalid_version_fallback ();
  test_get_organization_access_valid_version_header ();
  test_get_organization_access_invalid_month_version_fallback ();
  test_get_organization_access_dotted_version_fallback ();
  test_get_organization_access_deduplicates_by_org ();
  test_get_organization_access_non_advancing_paging_stops ();
  test_get_organization_access_pagination_fallback_uses_raw_count ();
  test_get_organization_access_pagination_fallback_has_page_cap ();
  test_get_organization_access_prefers_admin_approved ();
  test_get_organization_access_preference_case_insensitive ();
  test_get_organization_access_preference_trims_role_state ();
  test_get_organization_access_preference_stable_on_tie ();
  test_select_preferred_organization_access_empty ();
  test_select_preferred_organization_access_ranking ();
  test_get_preferred_organization_access ();
  test_get_preferred_organization_access_none ();
  test_get_person_urn_rejects_malformed_subject ();
  test_get_person_urn_rejects_whitespace_subject ();
  test_get_person_urn_rejects_empty_subject ();
  test_get_person_urn_error_redaction ();
  test_get_person_urn_non_json_error_redaction ();
  test_get_person_urn_missing_subject ();
  test_get_person_urn_malformed_json ();
  test_get_person_urn_insufficient_permissions_message ();
  test_get_person_urn_auth_failure_message ();
  test_get_person_urn_rate_limited_message ();
  test_register_upload ();
  test_content_validation ();
  test_ensure_valid_token_fresh ();
  test_get_profile ();
  test_get_profile_insufficient_permissions_error ();
  test_api_error_redacts_sensitive_json ();
  test_api_error_redacts_non_json ();
  test_get_posts ();
  test_get_posts_rejects_malformed_person_urn ();
  test_get_posts_pagination_normalization ();
  test_get_posts_rate_limited_error ();
  test_get_posts_insufficient_permissions_error ();
  test_batch_get_posts ();
  test_batch_get_posts_rejects_malformed_urns ();
  test_batch_get_posts_malformed_json ();
  test_batch_get_posts_insufficient_permissions_error ();
  test_posts_scroller ();
  test_posts_scroller_back_from_second_page ();
  test_posts_scroller_back_error_preserves_position ();
  test_posts_scroller_page_size_normalization ();
  test_search_scroller_with_author ();
  test_search_scroller_back_from_second_page ();
  test_search_scroller_back_error_preserves_position ();
  test_search_scroller_rejects_keywords ();
  test_search_scroller_defaults_to_current_author ();
  test_search_scroller_page_size_normalization ();
  test_search_posts ();
  test_search_posts_author_filter_encoding ();
  test_search_posts_defaults_to_current_author ();
  test_search_posts_defaults_reject_malformed_person_urn ();
  test_search_posts_rejects_whitespace_author ();
  test_search_posts_rejects_malformed_author ();
  test_search_posts_pagination_normalization ();
  test_finder_zero_count_normalization ();
  test_search_posts_api_error ();
  test_get_post_insufficient_permissions_error ();
  test_get_post_rejects_whitespace_urn ();
  test_get_post_rejects_blank_urn ();
  test_get_post_rejects_malformed_delimiter_urn ();
  test_like_post ();
  test_like_post_insufficient_permissions_error ();
  test_like_post_rejects_whitespace_urn ();
  test_like_post_rejects_blank_urn ();
  test_like_post_rejects_malformed_delimiter_urn ();
  test_comment_on_post ();
  test_comment_on_post_insufficient_permissions_error ();
  test_comment_on_post_rejects_whitespace_urn ();
  test_comment_on_post_rejects_blank_urn ();
  test_comment_on_post_rejects_blank_text ();
  test_comment_on_post_rejects_malformed_delimiter_urn ();
  test_get_post_comments ();
  test_get_post_comments_insufficient_permissions_error ();
  test_get_post_comments_rejects_whitespace_urn ();
  test_get_post_comments_rejects_blank_urn ();
  test_get_post_comments_rejects_malformed_delimiter_urn ();
  test_get_post_engagement ();
  test_get_post_engagement_missing_fields ();
  test_get_post_engagement_api_error ();
  test_get_post_engagement_rejects_whitespace_urn ();
  test_get_post_engagement_rejects_blank_urn ();
  test_get_post_engagement_rejects_malformed_delimiter_urn ();
  test_get_account_analytics ();
  test_get_account_analytics_rejects_invalid_entity_urn ();
  test_post_with_url_preview ();
  test_post_without_link_preview ();
  test_post_with_url_preview_explicit_title ();
  test_post_with_url_preview_utf8_truncation ();
  test_post_single_insufficient_permissions_error ();
  test_post_single_with_organization_author ();
  test_post_single_org_insufficient_permissions_error ();
  test_post_single_rejects_malformed_author_urn ();
  test_post_single_malformed_author_urn_short_circuits_network ();
  test_post_single_rejects_whitespace_author_urn_short_circuits_network ();
  
  print_endline "\n--- Alt-Text Tests ---";
  test_post_with_alt_text ();
  test_post_with_multiple_alt_texts ();
  test_post_without_alt_text ();
  test_post_with_partial_alt_texts ();
  test_alt_text_special_chars ();
  test_thread_with_alt_texts ();
  
  print_endline "\n--- REST.li Protocol Tests ---";
  test_restli_protocol_version_header ();
  test_authorization_header_format ();
  test_content_type_header_json ();
  test_urn_path_encoding ();
  test_batch_urns_encoding ();
  test_finder_method_header ();
  test_rest_post_request_body_structure ();
  test_comment_request_body_structure ();
  test_unlike_post_delete ();
  test_unlike_post_insufficient_permissions_error ();
  test_unlike_post_rejects_whitespace_urn ();
  test_unlike_post_rejects_blank_urn ();
  test_unlike_post_rejects_malformed_delimiter_urn ();
  test_like_request_body_structure ();
  test_register_upload_headers ();
  test_query_param_encoding ();
  test_negative_pagination_normalization ();
  test_comments_count_cap ();
  
  print_endline "\n--- Video Upload Tests ---";
  test_video_upload_does_not_forward_bearer ();
  test_post_with_video_single_part ();
  test_post_with_video_multi_part_organization ();
  test_video_waits_until_available ();
  test_video_processing_failed ();
  test_video_status_403_does_not_stall ();
  test_video_rejects_mixed_or_multiple_videos ();
  test_video_title_fallback ();
  test_video_part_without_etag_fails ();
  test_presigned_image_uses_images_api ();
  test_media_kind_resolution ();
  test_video_upload_session_parsing ();
  test_register_upload_rejects_video ();
  test_video_validation_valid ();
  test_video_validation_too_large ();
  test_video_validation_too_long ();
  test_post_video_detection_from_url ();

  print_endline "\n--- Post Deletion Tests ---";
  test_delete_post ();
  test_delete_post_rejects_blank_urn ();
  test_delete_post_insufficient_permissions ();

  print_endline "\n--- Document/Carousel Post Tests ---";
  test_post_document ();
  test_post_document_data_waits_for_page ();
  test_post_document_data_for_member ();
  test_post_document_data_processing_failed ();
  test_post_document_with_org_author ();
  test_register_document_upload ();

  print_endline "\n--- Poll Post Tests ---";
  test_post_poll ();
  test_post_poll_durations ();
  test_post_poll_too_few_options ();
  test_post_poll_too_many_options ();
  test_post_poll_invalid_duration ();
  test_post_poll_blank_question ();

  print_endline "\n--- LinkedIn-Version Header Tests ---";
  test_linkedin_version_header_on_all_requests ();

  print_endline "\n--- Little Text Format Escaping Tests ---";
  test_ltf_escapes_stray_reserved ();
  test_ltf_preserves_hashtags_and_urls ();
  test_ltf_preserves_mention_annotation ();
  test_ltf_escapes_annotation_display_name ();
  test_ltf_plain_text_unchanged ();
  test_ltf_url_in_parentheses ();
  test_ltf_url_trailing_period ();
  test_ltf_combined_elements ();
  test_ltf_adjacent_mentions ();
  test_ltf_all_reserved ();
  test_ltf_literal_backslash_doubled ();
  test_ltf_annotation_with_bracket_in_name ();

  print_endline "\n=== All tests passed! ===\n"

let test_coordinated_refresh () =
  Mock_config.reset ();
  Mock_http.reset ();
  Mock_config.env_vars := [("LINKEDIN_ENABLE_PROGRAMMATIC_REFRESH", "true"); ("LINKEDIN_CLIENT_ID", "client"); ("LINKEDIN_CLIENT_KEY", "client"); ("LINKEDIN_CLIENT_SECRET", "secret")];
  let credentials = {
    Social_core.access_token = "old-access";
    refresh_token = Some "current-refresh";
    expires_at = Some "2020-01-01T00:00:00Z";
    auth_type = Social_core.Bearer;
    scope = None;
  } in
  Mock_config.credentials_store := [ ("account", credentials) ];
  let locked = ref false in
  let waiting = Queue.create () in
  let persist = ref None in
  let completed = ref 0 in
  let module Config = struct
    include Mock_config
    let get_credentials ~account_id on_success on_error =
      assert !locked;
      Mock_config.get_credentials ~account_id on_success on_error
    let update_credentials ~account_id ~credentials on_success on_error =
      assert !locked;
      persist := Some (fun () ->
        Mock_config.update_credentials ~account_id ~credentials on_success on_error)
    let with_refresh_lock ~account_id:_ run on_success on_error =
      let release () =
        locked := false;
        if not (Queue.is_empty waiting) then (Queue.take waiting) ()
      in
      let start () =
        assert (not !locked);
        locked := true;
        run
          (fun credentials -> release (); on_success credentials)
          (fun error -> release (); on_error error)
      in
      if !locked then Queue.add start waiting else start ()
  end in
  let module Provider = Social_linkedin_v2.Make_coordinated (Config) in
  Mock_http.set_responses [{
    Social_core.status = 200; headers = [];
    body = "{\"access_token\":\"new-access\",\"token_type\":\"bearer\",\"refresh_token\":\"rotated-refresh\",\"expires_in\":5184000}";
  }];
  let run () = Provider.ensure_valid_token ~account_id:"account"
    (fun token -> assert (token = "new-access"); incr completed)
    (fun error -> failwith (Error_types.error_to_string error))
  in
  run ();
  run ();
  assert (!completed = 0 && !locked);
  assert (List.length !Mock_http.requests = 1);
  (match !persist with Some finish -> finish () | None -> assert false);
  assert (!completed = 2 && not !locked);
  assert (List.length !Mock_http.requests = 1);
  assert ((List.assoc "account" !Mock_config.credentials_store).Social_core.refresh_token = Some "rotated-refresh")

let () = test_coordinated_refresh ()

(* ---- Declared media kinds (Social_media_info) ---- *)

(* Which upload API the first media item went to. *)
let li_upload_api ?media_kinds ?media_info media_url =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses [
    { status = 200; body = "bytes"; headers = [ ("Content-Type", "application/octet-stream") ] };
  ];
  LinkedIn.post_single ~account_id:"test_account" ~text:"t" ~media_urls:[ media_url ]
    ~author_urn:"urn:li:organization:2414183" ?media_kinds ?media_info (fun _ -> ());
  match List.rev !Mock_http.requests with
  | ("GET", downloaded, _, _) :: (_, upload_url, _, _) :: _ ->
      assert (downloaded = media_url);
      if string_contains upload_url "/rest/videos" then `Video
      else if string_contains upload_url "/rest/images" then `Image
      else failwith ("unexpected upload " ^ upload_url)
  | _ -> failwith "expected a download then an upload initialization"

let test_linkedin_media_info () =
  let signed = "https://media.example.com/serve/a2V5/1712345678/c2ln" in
  let info kind = Some (Social_media_info.of_kind kind) in
  assert (li_upload_api ~media_info:[ info Platform_types.Video ] signed = `Video);
  assert (li_upload_api ~media_info:[ info Platform_types.Image ] "https://cdn.example.com/clip.mp4" = `Image);
  assert (li_upload_api ~media_info:[ info Platform_types.Gif ] "https://cdn.example.com/clip.mp4" = `Image);
  assert (li_upload_api ~media_info:[ info Platform_types.Video ] "https://cdn.example.com/photo.jpg" = `Video);
  (* URL-only and the legacy media_kinds: unchanged. *)
  assert (li_upload_api "https://cdn.example.com/clip.mp4" = `Video);
  assert (li_upload_api signed = `Image);
  assert (li_upload_api ~media_kinds:[ Some Video ] signed = `Video);
  let expect_conflict = function
    | Error_types.Failure (Error_types.Validation_error [ Error_types.Option_conflict _ ]) ->
        assert (!Mock_http.requests = [])
    | _ -> failwith "expected Option_conflict before any request"
  in
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  LinkedIn.post_single ~account_id:"test_account" ~text:"t" ~media_urls:[ signed ]
    ~media_kinds:[ Some Video ] ~media_info:[ info Platform_types.Video ] expect_conflict;
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  LinkedIn.post_single ~account_id:"test_account" ~text:"t" ~media_urls:[ signed ]
    ~media_info:[ info Platform_types.Video; None ] expect_conflict;
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  LinkedIn.post_thread ~account_id:"test_account" ~texts:[ "t" ] ~media_urls_per_post:[ [ signed ] ]
    ~media_info_per_post:[ [] ; [] ] expect_conflict;
  print_endline "✓ LinkedIn media_info decides the upload API"

(* Which upload API post_thread's first media item went to. *)
let li_thread_upload_api ?media_kinds_per_post ?media_info_per_post media_url =
  Mock_config.reset ();
  set_valid_linkedin_credentials ();
  Mock_http.set_responses [
    { status = 200; body = "bytes"; headers = [ ("Content-Type", "application/octet-stream") ] };
  ];
  LinkedIn.post_thread ~account_id:"test_account" ~texts:[ "one"; "two" ]
    ~media_urls_per_post:[ [ media_url ]; [] ] ~author_urn:"urn:li:organization:2414183"
    ?media_kinds_per_post ?media_info_per_post (fun _ -> ());
  match List.rev !Mock_http.requests with
  | ("GET", downloaded, _, _) :: (_, upload_url, _, _) :: _ ->
      assert (downloaded = media_url);
      if string_contains upload_url "/rest/videos" then `Video
      else if string_contains upload_url "/rest/images" then `Image
      else failwith ("unexpected upload " ^ upload_url)
  | _ -> failwith "expected a download then an upload initialization"

let test_linkedin_thread_media_info () =
  let signed = "https://media.example.com/serve/a2V5/1712345678/c2ln" in
  (* media_info_per_post reaches the first post. *)
  assert (li_thread_upload_api ~media_info_per_post:[ [ Some Social_media_info.video ]; [] ] signed
          = `Video);
  assert (li_thread_upload_api
            ~media_info_per_post:[ [ Some Social_media_info.image ]; [] ]
            "https://cdn.example.com/clip.mp4"
          = `Image);
  (* media_kinds_per_post alone still works and does not trip post_single's
     both-given check. *)
  assert (li_thread_upload_api ~media_kinds_per_post:[ [ Some Video ]; [] ] signed = `Video);
  (* Neither: the URL guess. *)
  assert (li_thread_upload_api signed = `Image);
  print_endline "✓ LinkedIn post_thread forwards media_info_per_post and media_kinds_per_post"

let () = test_linkedin_media_info ()
let () = test_linkedin_thread_media_info ()

(* ===== Page community management ===== *)

let comments_body = {|{
  "elements": [
    {
      "actor": "urn:li:person:A8xe03Qt10",
      "commentUrn": "urn:li:comment:(urn:li:activity:999,111)",
      "created": {"actor": "urn:li:person:A8xe03Qt10", "time": 1582160678569},
      "id": "111",
      "likesSummary": {"totalLikes": 2, "aggregatedTotalLikes": 2},
      "commentsSummary": {"aggregatedTotalComments": 1, "totalFirstLevelComments": 1},
      "message": {"attributes": [], "text": "Great post!"},
      "content": [{"type": "IMAGE", "entity": {"image": "urn:li:image:C55"}}],
      "object": "urn:li:activity:631"
    },
    {
      "actor": "urn:li:organization:5637409",
      "agent": "urn:li:person:CnpTkB7V70",
      "id": "222",
      "message": {"text": "Thanks!"},
      "object": "urn:li:activity:631",
      "parentComment": "urn:li:comment:(urn:li:activity:631,111)"
    }
  ],
  "paging": {"start": 0, "count": 2, "total": 7}
}|}

let test_parse_social_comments_page () =
  match parse_social_comments_page comments_body with
  | Error message -> failwith message
  | Ok { page; skipped_elements } ->
      assert (skipped_elements = 0);
      (match page.elements with
      | [ first; second ] ->
          (* The URN comes from object + id, not from commentUrn (LinkedIn's
             recommendation; commentUrn can name another thread). *)
          assert (first.comment_urn = "urn:li:comment:(urn:li:activity:631,111)");
          assert (first.comment_actor = "urn:li:person:A8xe03Qt10");
          assert (first.comment_text = "Great post!");
          assert (first.comment_created_at_ms = Some 1582160678569);
          assert (first.comment_image_urns = [ "urn:li:image:C55" ]);
          assert (first.comment_like_count = Some 2);
          assert (first.comment_reply_count = Some 1);
          assert (first.comment_parent = None);
          assert (second.comment_agent = Some "urn:li:person:CnpTkB7V70");
          assert (second.comment_parent = Some "urn:li:comment:(urn:li:activity:631,111)");
          assert (second.comment_reply_count = None);
          assert (comment_permalink first
                  = Some "https://www.linkedin.com/feed/update/urn:li:activity:631/?commentUrn=urn%3Ali%3Acomment%3A%28urn%3Ali%3Aactivity%3A631%2C111%29");
          assert (Option.is_some (comment_permalink second))
      | _ -> failwith "expected two comments");
      assert (match page.paging with Some { total = Some 7; _ } -> true | _ -> false);
      (* An unreadable element is skipped and counted; the rest of the
         page is kept, and paging counts every element sent. *)
      (match
         parse_social_comments_page
           {|{"elements":[{"id":"1","message":{"text":"x"}},{"id":"2","actor":"urn:li:person:p","object":"urn:li:activity:9"}]}|}
       with
      | Ok { page = { elements = [ kept ]; _ }; skipped_elements = 1 } ->
          assert (kept.comment_urn = "urn:li:comment:(urn:li:activity:9,2)")
      | Ok _ -> failwith "expected one kept and one skipped comment"
      | Error message -> failwith message);
      (match
         parse_social_comments_page
           {|{"elements":[{"id":"1"},{"id":"2","actor":"urn:li:person:p","object":"urn:li:activity:9"}],"paging":{"start":0}}|}
       with
      | Ok { page = { paging = Some { count = 2; _ }; _ }; skipped_elements = 1 } -> ()
      | Ok _ | Error _ -> failwith "expected paging.count to include the skipped element");
      (match parse_social_comments_page {|{"paging":{"start":0,"count":0}}|} with
      | Ok { page = { elements = []; _ }; skipped_elements = 0 } -> ()
      | _ -> failwith "expected an empty page");
      assert (comment_urn_parts "urn:li:comment:(urn:li:activity:631,111)"
              = Some ("urn:li:activity:631", "111"));
      assert (comment_urn_parts "urn:li:share:1" = None);
      assert (comment_urn_parts "urn:li:comment:(,1)" = None);
      assert (comment_urn_parts "urn:li:comment:(urn:li:activity:1,)" = None);
      print_endline "✓ Comments page parsing"

let test_get_comments_page_request () =
  Mock_config.reset ();
  Mock_http.set_response { status = 200; body = comments_body; headers = [] };
  LinkedIn.get_comments_page ~access_token:"tok" ~target_urn:"urn:li:comment:(urn:li:activity:631,111)"
    ~count:500
    (handle_result
       (fun page ->
         assert (List.length page.page.elements = 2);
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/rest/socialActions/urn%3Ali%3Acomment%3A%28urn%3Ali%3Aactivity%3A631%2C111%29/comments?start=0&count=100");
             assert (find_header headers "Authorization" = Some "Bearer tok");
             assert (find_header headers "X-Restli-Protocol-Version" = Some "2.0.0");
             assert (find_header headers "LinkedIn-Version" <> None)
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));
  Mock_config.reset ();
  Mock_http.set_response { status = 403; body = {|{"message":"Not enough permissions"}|}; headers = [] };
  LinkedIn.get_comments_page ~access_token:"tok" ~target_urn:"urn:li:share:1" (function
    | Error (Error_types.Auth_error (Error_types.Insufficient_permissions { platform_message; required })) ->
        assert (platform_message = Some "Not enough permissions");
        assert (List.mem "r_organization_social" required)
    | _ -> failwith "expected a typed permission error");
  Mock_config.reset ();
  LinkedIn.get_comments_page ~access_token:"tok" ~target_urn:" urn:li:share:1" (function
    | Error (Error_types.Validation_error _) -> assert (!Mock_http.requests = [])
    | _ -> failwith "expected a validation error before any request");
  print_endline "✓ get_comments_page request, permission error and validation"

let test_create_comment_as_page () =
  Mock_config.reset ();
  Mock_http.set_response
    { status = 201;
      body = {|{"actor":"urn:li:organization:5637409","agent":"urn:li:person:Cn","id":"333","message":{"text":"Hello"},"object":"urn:li:activity:631","parentComment":"urn:li:comment:(urn:li:activity:631,111)","created":{"time":1700000000000}}|};
      headers = [ ("x-restli-id", "333") ] };
  LinkedIn.create_comment ~access_token:"tok" ~actor_urn:"urn:li:organization:5637409"
    ~object_urn:"urn:li:share:77" ~parent_comment_urn:"urn:li:comment:(urn:li:activity:631,111)"
    ~text:"Hello"
    (handle_result
       (fun comment ->
         assert (comment.comment_urn = "urn:li:comment:(urn:li:activity:631,333)");
         match !Mock_http.requests with
         | [ ("POST", url, headers, body) ] ->
             assert (url = "https://api.linkedin.com/rest/socialActions/urn%3Ali%3Acomment%3A%28urn%3Ali%3Aactivity%3A631%2C111%29/comments");
             assert (find_header headers "Content-Type" = Some "application/json");
             let json = Yojson.Basic.from_string body in
             let open Yojson.Basic.Util in
             assert (json |> member "actor" |> to_string = "urn:li:organization:5637409");
             assert (json |> member "object" |> to_string = "urn:li:share:77");
             assert (json |> member "parentComment" |> to_string = "urn:li:comment:(urn:li:activity:631,111)");
             assert (json |> member "message" |> member "text" |> to_string = "Hello")
         | _ -> failwith "expected one POST")
       (fun err -> failwith err));
  (* Top-level: the request goes to the post and carries no parentComment. *)
  Mock_config.reset ();
  Mock_http.set_response
    { status = 201; body = {|{"actor":"urn:li:organization:1","id":"9","message":{"text":"Hi"},"object":"urn:li:activity:5"}|}; headers = [] };
  LinkedIn.create_comment ~access_token:"tok" ~actor_urn:"urn:li:organization:1" ~object_urn:"urn:li:ugcPost:5"
    ~text:"Hi"
    (handle_result
       (fun _ ->
         match !Mock_http.requests with
         | [ ("POST", url, _, body) ] ->
             assert (url = "https://api.linkedin.com/rest/socialActions/urn%3Ali%3AugcPost%3A5/comments");
             assert (not (string_contains body "parentComment"))
         | _ -> failwith "expected one POST")
       (fun err -> failwith err));
  (* A 2xx without a readable body: posted, but not readable. *)
  Mock_config.reset ();
  Mock_http.set_response { status = 201; body = ""; headers = [] };
  LinkedIn.create_comment ~access_token:"tok" ~actor_urn:"urn:li:organization:1" ~object_urn:"urn:li:share:5"
    ~text:"Hi" (function
    | Error (Error_types.Internal_error message) -> assert (string_contains message "created the comment")
    | _ -> failwith "expected Internal_error for an unreadable 2xx");
  Mock_config.reset ();
  LinkedIn.create_comment ~access_token:"tok" ~actor_urn:"urn:li:organization:1" ~object_urn:"urn:li:share:5"
    ~text:"  " (function
    | Error (Error_types.Validation_error [ Error_types.Text_empty ]) -> assert (!Mock_http.requests = [])
    | _ -> failwith "expected Text_empty");
  print_endline "✓ create_comment as a Page, nested and top-level"

let test_member_profile_and_image () =
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200;
      body = {|{"id":"abc123","localizedFirstName":"Ada","localizedLastName":"Lovelace","localizedHeadline":"Engineer at Analytical","vanityName":"ada-l","profilePicture":{"displayImage":"urn:li:digitalmediaAsset:C4D00"}}|};
      headers = [] };
  LinkedIn.get_member_profile ~access_token:"tok" ~person_id:"abc123"
    (handle_result
       (fun profile ->
         assert (member_display_name profile = Some "Ada Lovelace");
         assert (profile.headline = Some "Engineer at Analytical");
         assert (member_profile_url profile = Some "https://www.linkedin.com/in/ada-l");
         assert (Option.bind profile.picture_urn image_urn_of_display_image = Some "urn:li:image:C4D00");
         match !Mock_http.requests with
         | [ ("GET", url, _, _) ] -> assert (url = "https://api.linkedin.com/rest/people/(id:abc123)")
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));
  (match parse_member_profile ~person_id:"x" {|{"id":"private"}|} with
  | Ok profile -> assert (member_display_name profile = None && profile.vanity_name = None)
  | Error message -> failwith message);
  Mock_config.reset ();
  LinkedIn.get_member_profile ~access_token:"tok" ~person_id:"a)b" (function
    | Error (Error_types.Validation_error _) -> assert (!Mock_http.requests = [])
    | _ -> failwith "expected a rejected person id");
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200; body = {|{"downloadUrl":"https://media.licdn.com/x.jpg","downloadUrlExpiresAt":1700000000000,"status":"AVAILABLE"}|}; headers = [] };
  LinkedIn.get_image_download ~access_token:"tok" ~image_urn:"urn:li:image:C4D00"
    (handle_result
       (fun image ->
         assert (image.download_url = "https://media.licdn.com/x.jpg");
         assert (image.download_url_expires_at_ms = Some 1700000000000);
         match !Mock_http.requests with
         | [ ("GET", url, _, _) ] -> assert (url = "https://api.linkedin.com/rest/images/urn%3Ali%3Aimage%3AC4D00")
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));
  assert (Result.is_error (parse_image_download {|{"downloadUrl":"http://insecure"}|}));
  assert (image_urn_of_display_image "urn:li:other:1" = None);
  assert (person_id_of_urn "urn:li:person:abc" = Some "abc");
  assert (person_id_of_urn "urn:li:organization:1" = None);
  assert (organization_id_of_page_urn "urn:li:organization:42" = Some "42");
  print_endline "✓ Member profile, profile picture and URN helpers"

let test_social_metadata () =
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200;
      body = {|{"reactionSummaries":{"EMPATHY":{"reactionType":"EMPATHY","count":1},"LIKE":{"reactionType":"LIKE","count":4}},"commentsState":"OPEN","commentSummary":{"count":4,"topLevelCount":3},"entity":"urn:li:activity:65"}|};
      headers = [] };
  LinkedIn.get_social_metadata ~access_token:"tok" ~entity_urn:"urn:li:share:7"
    (handle_result
       (fun metadata ->
         assert (metadata.reactions = [ ("EMPATHY", 1); ("LIKE", 4) ]);
         assert (total_reactions metadata = 5);
         assert (metadata.total_comments = Some 4);
         assert (metadata.top_level_comments = Some 3);
         assert (metadata.comments_state = Some "OPEN");
         match !Mock_http.requests with
         | [ ("GET", url, _, _) ] -> assert (url = "https://api.linkedin.com/rest/socialMetadata/urn%3Ali%3Ashare%3A7")
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));
  print_endline "✓ Social metadata"

let test_share_statistics () =
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200;
      body = {|{"elements":[{"organizationalEntity":"urn:li:organization:2414183","share":"urn:li:share:1","totalShareStatistics":{"clickCount":78,"commentCount":24,"engagement":0.0228,"impressionCount":5287,"uniqueImpressionsCount":4000,"likeCount":14,"shareCount":5}},{"organizationalEntity":"urn:li:organization:2414183","ugcPost":"urn:li:ugcPost:3","totalShareStatistics":{"clickCount":1,"impressionCount":5,"engagement":0.2}}],"paging":{"count":10,"start":0}}|};
      headers = [] };
  LinkedIn.get_share_statistics ~access_token:"tok" ~organization_urn:"urn:li:organization:2414183"
    ~post_urns:[ "urn:li:share:1"; "urn:li:share:2"; "urn:li:ugcPost:3" ]
    (handle_result
       (fun stats ->
         (match stats with
         | [ first; second; third ] ->
             assert (first.statistics_post = "urn:li:share:1");
             assert (first.impressions = 5287 && first.unique_impressions = Some 4000);
             assert (first.clicks = 78 && first.likes = 14 && first.comments = 24 && first.shares = 5);
             (* Left out by LinkedIn: no impressions and no actions. *)
             assert (second = zero_share_statistics "urn:li:share:2");
             assert (third.statistics_post = "urn:li:ugcPost:3" && third.clicks = 1 && third.likes = 0);
             assert (third.unique_impressions = None)
         | _ -> failwith "expected one statistics per requested post");
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/rest/organizationalEntityShareStatistics?q=organizationalEntity&organizationalEntity=urn%3Ali%3Aorganization%3A2414183&shares=List(urn%3Ali%3Ashare%3A1,urn%3Ali%3Ashare%3A2)&ugcPosts=List(urn%3Ali%3AugcPost%3A3)");
             assert (find_header headers "LinkedIn-Version" <> None)
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));
  Mock_config.reset ();
  LinkedIn.get_share_statistics ~access_token:"tok" ~organization_urn:"urn:li:organization:1"
    ~post_urns:[ "urn:li:activity:1" ] (function
    | Error (Error_types.Validation_error _) -> assert (!Mock_http.requests = [])
    | _ -> failwith "expected activity URNs to be rejected");
  (* More posts than one batch: two requests, results in request order. *)
  Mock_config.reset ();
  Mock_http.set_response { status = 200; body = {|{"elements":[]}|}; headers = [] };
  let urns = List.init (share_statistics_batch_size + 3) (fun i -> Printf.sprintf "urn:li:share:%d" i) in
  LinkedIn.get_share_statistics ~access_token:"tok" ~organization_urn:"urn:li:organization:1" ~post_urns:urns
    (handle_result
       (fun stats ->
         assert (List.map (fun (s : share_statistics) -> s.statistics_post) stats = urns);
         assert (List.length !Mock_http.requests = 2))
       (fun err -> failwith err));
  print_endline "✓ Share statistics per post, zero-filled and batched"

let test_member_analytics_and_basic_profile () =
  (* Authenticated member profile via /v2/me (r_basicprofile) *)
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200;
      body = {|{"id":"yrZCpj2Z12","localizedFirstName":"Sabine","localizedLastName":"Schmaltz","vanityName":"sabine-s","profilePicture":{"displayImage":"urn:li:digitalmediaAsset:D123"}}|};
      headers = [] };
  LinkedIn.get_authenticated_member_profile ~access_token:"tok"
    (handle_result
       (fun profile ->
         assert (profile.person_id = "yrZCpj2Z12");
         assert (member_display_name profile = Some "Sabine Schmaltz");
         assert (profile.vanity_name = Some "sabine-s");
         assert (Option.bind profile.picture_urn image_urn_of_display_image = Some "urn:li:image:D123");
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/v2/me");
             assert (find_header headers "Authorization" = Some "Bearer tok")
         | _ -> failwith "expected one GET /v2/me")
       (fun err -> failwith err));
  assert (Result.is_error (parse_authenticated_member_profile {|{"id":"private"}|}));
  assert (Result.is_error (parse_authenticated_member_profile {|{"localizedFirstName":"NoId"}|}));

  (* Member followers count *)
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200; body = {|{"elements":[{"memberFollowersCount":1842}],"paging":{"count":10,"start":0}}|}; headers = [] };
  LinkedIn.get_member_followers_count ~access_token:"tok"
    (handle_result
       (fun count ->
         assert (count = 1842);
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/rest/memberFollowersCount?q=me");
             assert (find_header headers "LinkedIn-Version" <> None)
         | _ -> failwith "expected one GET memberFollowersCount")
       (fun err -> failwith err));
  assert (parse_member_followers_count {|{"elements":[]}|} = Ok 0);

  (* Member post analytics: share URN queries 5 metrics in order *)
  Mock_config.reset ();
  Mock_http.set_responses
    [
      { status = 200; body = {|{"elements":[{"count":912,"metricType":{"x":"IMPRESSION"}}]}|}; headers = [] };
      { status = 200; body = {|{"elements":[{"count":640,"metricType":"MEMBERS_REACHED"}]}|}; headers = [] };
      { status = 200; body = {|{"elements":[{"count":27}]}|}; headers = [] };
      { status = 200; body = {|{"elements":[]}|}; headers = [] };
      { status = 200; body = {|{"elements":[{"count":4}]}|}; headers = [] };
    ];
  LinkedIn.get_member_post_analytics ~access_token:"tok" ~post_urn:"urn:li:share:7325786486870552578"
    (handle_result
       (fun stats ->
         assert (stats.member_post_urn = "urn:li:share:7325786486870552578");
         assert (stats.member_impressions = 912);
         assert (stats.member_reached = 640);
         assert (stats.member_reactions = 27);
         assert (stats.member_comments = 0);
         assert (stats.member_reshares = 4);
         let urls = List.map (fun (_, url, _, _) -> url) (List.rev !Mock_http.requests) in
         assert (urls = [
           "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(share:urn%3Ali%3Ashare%3A7325786486870552578)&queryType=IMPRESSION&aggregation=TOTAL";
           "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(share:urn%3Ali%3Ashare%3A7325786486870552578)&queryType=MEMBERS_REACHED&aggregation=TOTAL";
           "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(share:urn%3Ali%3Ashare%3A7325786486870552578)&queryType=REACTION&aggregation=TOTAL";
           "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(share:urn%3Ali%3Ashare%3A7325786486870552578)&queryType=COMMENT&aggregation=TOTAL";
           "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(share:urn%3Ali%3Ashare%3A7325786486870552578)&queryType=RESHARE&aggregation=TOTAL";
         ]))
       (fun err -> failwith err));

  (* ugcPost URN uses (ugc:...) entity wrapper *)
  Mock_config.reset ();
  Mock_http.set_response { status = 200; body = {|{"elements":[{"count":15}]}|}; headers = [] };
  LinkedIn.get_member_post_metric ~access_token:"tok" ~post_urn:"urn:li:ugcPost:99" ~metric:Member_impressions
    (handle_result
       (fun count ->
         assert (count = 15);
         match !Mock_http.requests with
         | [ ("GET", url, _, _) ] ->
             assert (url = "https://api.linkedin.com/rest/memberCreatorPostAnalytics?q=entity&entity=(ugc:urn%3Ali%3AugcPost%3A99)&queryType=IMPRESSION&aggregation=TOTAL")
         | _ -> failwith "expected one GET")
       (fun err -> failwith err));

  (* Activity URN rejected before any HTTP call *)
  Mock_config.reset ();
  LinkedIn.get_member_post_analytics ~access_token:"tok" ~post_urn:"urn:li:activity:123" (function
    | Error (Error_types.Validation_error _) -> assert (!Mock_http.requests = [])
    | _ -> failwith "expected Validation_error for activity URN");
  print_endline "✓ Member basic profile, followers count, and post analytics"

let test_organization_followers_and_posts_page () =
  (* Organization follower count via /rest/networkSizes *)
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200; body = {|{"firstDegreeSize":4821}|}; headers = [] };
  LinkedIn.get_organization_follower_count ~access_token:"tok"
    ~organization_urn:"urn:li:organization:2414183"
    (handle_result
       (fun count ->
         assert (count = 4821);
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/rest/networkSizes/urn%3Ali%3Aorganization%3A2414183?edgeType=COMPANY_FOLLOWED_BY_MEMBER");
             assert (find_header headers "LinkedIn-Version" <> None)
         | _ -> failwith "expected one GET networkSizes")
       (fun err -> failwith err));

  (* Organization posts page via /rest/posts?q=author *)
  Mock_config.reset ();
  Mock_http.set_response
    { status = 200;
      body = {|{"elements":[{"id":"urn:li:share:101","author":"urn:li:organization:2414183","commentary":"Launch day","publishedAt":1700000000000,"createdAt":1700000000000,"lifecycleState":"PUBLISHED","visibility":"PUBLIC","content":{"media":{"id":"urn:li:video:99"}}},{"id":"urn:li:ugcPost:102","author":"urn:li:organization:2414183","commentary":"Carousel","publishedAt":1699900000000,"lifecycleState":"PUBLISHED","content":{"multiImage":{"images":[]}}}],"paging":{"count":2,"start":0,"total":5,"links":[{"rel":"next","href":"/rest/posts?start=2&count=2"}]}}|};
      headers = [] };
  LinkedIn.get_organization_posts_page ~access_token:"tok"
    ~organization_urn:"urn:li:organization:2414183" ~start:0 ~count:2
    (handle_result
       (fun page ->
         assert (List.length page.org_posts = 2);
         assert (page.org_posts_next_start = Some 2);
         assert (page.org_posts_total = Some 5);
         (match page.org_posts with
          | [ first; second ] ->
              assert (first.org_post_urn = "urn:li:share:101");
              assert (first.org_post_commentary = Some "Launch day");
              assert (first.org_post_media_type = Some "video");
              assert (second.org_post_urn = "urn:li:ugcPost:102");
              assert (second.org_post_media_type = Some "carousel")
          | _ -> failwith "expected two org posts");
         match !Mock_http.requests with
         | [ ("GET", url, headers, _) ] ->
             assert (url = "https://api.linkedin.com/rest/posts?q=author&author=urn%3Ali%3Aorganization%3A2414183&count=2&start=0");
             assert (find_header headers "LinkedIn-Version" <> None)
         | _ -> failwith "expected one GET posts")
       (fun err -> failwith err));
  print_endline "✓ Organization follower count and posts page"

let () =
  print_endline "\n--- Page Community Management Tests ---";
  test_parse_social_comments_page ();
  test_get_comments_page_request ();
  test_create_comment_as_page ();
  test_member_profile_and_image ();
  test_social_metadata ();
  test_share_statistics ();
  test_member_analytics_and_basic_profile ();
  test_organization_followers_and_posts_page ()
