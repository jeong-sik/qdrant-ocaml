(** Qdrant Client Unit Tests *)

module Q = Qdrant

(* Test helpers *)
let distance_testable = Alcotest.testable
  (fun fmt d -> Format.fprintf fmt "%s" (Q.distance_to_string d))
  (=)

(* Distance type tests *)
let test_distance_cosine () =
  Alcotest.(check string) "cosine" "Cosine" (Q.distance_to_string Q.Cosine)

let test_distance_euclid () =
  Alcotest.(check string) "euclid" "Euclid" (Q.distance_to_string Q.Euclid)

let test_distance_dot () =
  Alcotest.(check string) "dot" "Dot" (Q.distance_to_string Q.Dot)

let test_distance_manhattan () =
  Alcotest.(check string) "manhattan" "Manhattan" (Q.distance_to_string Q.Manhattan)

(* Error type tests *)
let test_error_connection () =
  let err = Q.ConnectionError "timeout" in
  Alcotest.(check string) "connection error"
    "Connection error: timeout"
    (Q.error_to_string err)

let test_error_api () =
  let err = Q.ApiError (404, "not found") in
  Alcotest.(check string) "api error"
    "API error 404: not found"
    (Q.error_to_string err)

let test_error_parse () =
  let err = Q.ParseError "invalid json" in
  Alcotest.(check string) "parse error"
    "Parse error: invalid json"
    (Q.error_to_string err)

let test_error_timeout () =
  Alcotest.(check string) "timeout"
    "Request timeout"
    (Q.error_to_string Q.Timeout)

let test_error_notfound () =
  let err = Q.NotFound "collection" in
  Alcotest.(check string) "not found"
    "Not found: collection"
    (Q.error_to_string err)

(* Config tests *)
let test_default_config () =
  let config = Q.default_config in
  Alcotest.(check string) "base_url" "http://localhost:6333" config.base_url;
  Alcotest.(check bool) "no api_key" true (Option.is_none config.api_key);
  Alcotest.(check int) "timeout" 30 (int_of_float config.timeout_s)

let test_config_from_env () =
  (* config_from_env reads from env vars - test with custom timeout *)
  let config = Q.config_from_env ~timeout_s:60.0 () in
  Alcotest.(check int) "custom timeout" 60 (int_of_float config.timeout_s)

(* Vector config tests *)
let test_vector_config () =
  let vc = Q.{ size = 1024; distance = Cosine } in
  Alcotest.(check int) "size" 1024 vc.size;
  Alcotest.(check distance_testable) "distance" Q.Cosine vc.distance

(* Point creation tests *)
let test_point_creation () =
  let p = Q.{
    id = "test-1";
    vector = [| 0.1; 0.2; 0.3 |];
    payload = [("key", `String "value")];
  } in
  Alcotest.(check string) "id" "test-1" p.id;
  Alcotest.(check int) "vector length" 3 (Array.length p.vector);
  Alcotest.(check int) "payload length" 1 (List.length p.payload)

(* Search result tests *)
let test_search_result () =
  let sr = Q.{
    id = "result-1";
    score = 0.95;
    payload = `Assoc [("title", `String "test")];
    vector = Some [| 0.1; 0.2 |];
  } in
  Alcotest.(check string) "id" "result-1" sr.id;
  Alcotest.(check (float 0.01)) "score" 0.95 sr.score;
  Alcotest.(check bool) "has vector" true (Option.is_some sr.vector)

(* Collection info tests *)
let test_collection_info () =
  let ci = Q.{
    status = "green";
    vectors_count = 1000;
    points_count = 1000;
    segments_count = 2;
  } in
  Alcotest.(check string) "status" "green" ci.status;
  Alcotest.(check int) "vectors" 1000 ci.vectors_count;
  Alcotest.(check int) "points" 1000 ci.points_count;
  Alcotest.(check int) "segments" 2 ci.segments_count

(* Validation error tests - simplified from 5 typed tests to 1 string test *)
let test_validation_error () =
  let err = Q.ValidationError "Collection name cannot be empty" in
  Alcotest.(check string) "validation error"
    "Validation error: Collection name cannot be empty"
    (Q.error_to_string err)

(* Filter sum type tests *)
let test_filter_match_keyword () =
  let filter = Q.Filter.(Must [MatchKeyword ("category", "tech")]) in
  let json = Q.Filter.to_json filter in
  Alcotest.(check string) "match keyword json"
    {|{"must":[{"key":"category","match":{"value":"tech"}}]}|}
    (Yojson.Safe.to_string json)

let test_filter_range () =
  let b : float Q.Filter.bounds = { gt = None; gte = Some 10.0; lt = None; lte = Some 100.0 } in
  let filter = Q.Filter.(Must [Range ("price", b)]) in
  let json = Q.Filter.to_json filter in
  Alcotest.(check string) "range json"
    {|{"must":[{"key":"price","range":{"gte":10.0,"lte":100.0}}]}|}
    (Yojson.Safe.to_string json)

let test_filter_should () =
  let filter = Q.Filter.(Should [MatchKeyword ("a", "1"); MatchKeyword ("b", "2")]) in
  let json = Q.Filter.to_json filter in
  Alcotest.(check string) "should json"
    {|{"should":[{"key":"a","match":{"value":"1"}},{"key":"b","match":{"value":"2"}}]}|}
    (Yojson.Safe.to_string json)

let test_filter_must_not () =
  let filter = Q.Filter.(MustNot [IsNull "field"]) in
  let json = Q.Filter.to_json filter in
  Alcotest.(check string) "must_not json"
    {|{"must_not":[{"is_null":{"key":"field"}}]}|}
    (Yojson.Safe.to_string json)

let test_filter_geo_radius () =
  let center = Q.Filter.{ lat = 37.5665; lon = 126.9780 } in
  let filter = Q.Filter.(Must [GeoRadius ("location", center, 1000.0)]) in
  let json = Q.Filter.to_json filter in
  Alcotest.(check string) "geo radius json"
    {|{"must":[{"key":"location","geo_radius":{"center":{"lat":37.5665,"lon":126.978},"radius":1000.0}}]}|}
    (Yojson.Safe.to_string json)

let test_filter_bounds_validation () =
  let raised = ref false in
  (try
    let _ = Q.Filter.bounds () in ()
  with Invalid_argument _ -> raised := true);
  Alcotest.(check bool) "bounds requires at least one" true !raised

(* Fluent API tests - Go/Rust-inspired helpers *)
let test_fluent_match_keyword () =
  let open Q.Filter in
  let filter = must [match_keyword "category" "tech"] in
  let json = to_json filter in
  Alcotest.(check string) "fluent match_keyword"
    {|{"must":[{"key":"category","match":{"value":"tech"}}]}|}
    (Yojson.Safe.to_string json)

let test_fluent_range () =
  let open Q.Filter in
  let filter = must [range "price" ~gte:10.0 ~lte:100.0 ()] in
  let json = to_json filter in
  Alcotest.(check string) "fluent range"
    {|{"must":[{"key":"price","range":{"gte":10.0,"lte":100.0}}]}|}
    (Yojson.Safe.to_string json)

let test_fluent_complex () =
  let open Q.Filter in
  let filter = combine [
    must [match_keyword "status" "active"];
    should [
      match_any "tags" ["ai"; "ml"];
      geo_radius "location" ~lat:37.5 ~lon:127.0 ~radius_m:1000.0;
    ];
    must_not [is_null "deleted_at"];
  ] in
  let json = to_json filter in
  (* Just check it produces valid JSON *)
  let _ = Yojson.Safe.from_string (Yojson.Safe.to_string json) in
  Alcotest.(check pass) "fluent complex filter produces valid JSON" () ()

let test_fluent_full_text () =
  let open Q.Filter in
  let filter = must [full_text "content" "machine learning"] in
  let json = to_json filter in
  Alcotest.(check string) "fluent full_text"
    {|{"must":[{"key":"content","match":{"text":"machine learning"}}]}|}
    (Yojson.Safe.to_string json)

let test_fluent_is_not_null () =
  let open Q.Filter in
  let filter = must [is_not_null "field"] in
  let json = to_json filter in
  Alcotest.(check string) "fluent is_not_null"
    {|{"must":[{"must_not":[{"is_null":{"key":"field"}}]}]}|}
    (Yojson.Safe.to_string json)

(* Test suites *)
let () =
  Alcotest.run "Qdrant" [
    "distance", [
      ("cosine", `Quick, test_distance_cosine);
      ("euclid", `Quick, test_distance_euclid);
      ("dot", `Quick, test_distance_dot);
      ("manhattan", `Quick, test_distance_manhattan);
    ];
    "error", [
      ("connection", `Quick, test_error_connection);
      ("api", `Quick, test_error_api);
      ("parse", `Quick, test_error_parse);
      ("timeout", `Quick, test_error_timeout);
      ("notfound", `Quick, test_error_notfound);
    ];
    "validation", [
      ("string", `Quick, test_validation_error);
    ];
    "filter", [
      ("match_keyword", `Quick, test_filter_match_keyword);
      ("range", `Quick, test_filter_range);
      ("should", `Quick, test_filter_should);
      ("must_not", `Quick, test_filter_must_not);
      ("geo_radius", `Quick, test_filter_geo_radius);
      ("bounds_validation", `Quick, test_filter_bounds_validation);
    ];
    "filter_fluent", [
      ("match_keyword", `Quick, test_fluent_match_keyword);
      ("range", `Quick, test_fluent_range);
      ("complex", `Quick, test_fluent_complex);
      ("full_text", `Quick, test_fluent_full_text);
      ("is_not_null", `Quick, test_fluent_is_not_null);
    ];
    "config", [
      ("default", `Quick, test_default_config);
      ("from_env", `Quick, test_config_from_env);
    ];
    "types", [
      ("vector_config", `Quick, test_vector_config);
      ("point", `Quick, test_point_creation);
      ("search_result", `Quick, test_search_result);
      ("collection_info", `Quick, test_collection_info);
    ];
  ]
