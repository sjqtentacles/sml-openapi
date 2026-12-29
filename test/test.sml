(* Tests for sml-openapi: a Petstore-lite OpenAPI 3.0 spec given in BOTH JSON
   and the equivalent YAML, asserting they parse to the same typed model, that
   the model fields are as expected, and that JSON/YAML serialization round-
   trips back to a structurally equal model. *)

structure Tests =
struct
  open Harness
  structure O = OpenApi

  (* ---- the JSON form ---- *)
  val jsonSpec =
    "{\n\
    \  \"openapi\": \"3.0.0\",\n\
    \  \"info\": {\n\
    \    \"title\": \"Petstore\",\n\
    \    \"version\": \"1.0.0\",\n\
    \    \"description\": \"A sample API\"\n\
    \  },\n\
    \  \"servers\": [ { \"url\": \"https://api.example.com/v1\" } ],\n\
    \  \"paths\": {\n\
    \    \"/pets\": {\n\
    \      \"get\": {\n\
    \        \"operationId\": \"listPets\",\n\
    \        \"summary\": \"List all pets\",\n\
    \        \"responses\": {\n\
    \          \"200\": {\n\
    \            \"description\": \"A list of pets\",\n\
    \            \"content\": {\n\
    \              \"application/json\": {\n\
    \                \"schema\": { \"type\": \"array\",\n\
    \                             \"items\": { \"$ref\": \"#/components/schemas/Pet\" } }\n\
    \              }\n\
    \            }\n\
    \          }\n\
    \        }\n\
    \      },\n\
    \      \"post\": {\n\
    \        \"operationId\": \"createPet\",\n\
    \        \"requestBody\": {\n\
    \          \"required\": true,\n\
    \          \"content\": {\n\
    \            \"application/json\": {\n\
    \              \"schema\": { \"$ref\": \"#/components/schemas/Pet\" }\n\
    \            }\n\
    \          }\n\
    \        },\n\
    \        \"responses\": { \"201\": { \"description\": \"Created\" } }\n\
    \      }\n\
    \    }\n\
    \  },\n\
    \  \"components\": {\n\
    \    \"schemas\": {\n\
    \      \"Pet\": {\n\
    \        \"type\": \"object\",\n\
    \        \"required\": [ \"id\", \"name\" ],\n\
    \        \"properties\": {\n\
    \          \"id\":   { \"type\": \"integer\", \"format\": \"int64\" },\n\
    \          \"name\": { \"type\": \"string\" },\n\
    \          \"tag\":  { \"type\": \"string\" }\n\
    \        }\n\
    \      }\n\
    \    }\n\
    \  }\n\
    \}"

  (* ---- the equivalent YAML form ---- *)
  val yamlSpec =
    "openapi: '3.0.0'\n\
    \info:\n\
    \  title: Petstore\n\
    \  version: '1.0.0'\n\
    \  description: A sample API\n\
    \servers:\n\
    \  - url: 'https://api.example.com/v1'\n\
    \paths:\n\
    \  /pets:\n\
    \    get:\n\
    \      operationId: listPets\n\
    \      summary: List all pets\n\
    \      responses:\n\
    \        '200':\n\
    \          description: A list of pets\n\
    \          content:\n\
    \            application/json:\n\
    \              schema:\n\
    \                type: array\n\
    \                items:\n\
    \                  $ref: '#/components/schemas/Pet'\n\
    \    post:\n\
    \      operationId: createPet\n\
    \      requestBody:\n\
    \        required: true\n\
    \        content:\n\
    \          application/json:\n\
    \            schema:\n\
    \              $ref: '#/components/schemas/Pet'\n\
    \      responses:\n\
    \        '201':\n\
    \          description: Created\n\
    \components:\n\
    \  schemas:\n\
    \    Pet:\n\
    \      type: object\n\
    \      required:\n\
    \        - id\n\
    \        - name\n\
    \      properties:\n\
    \        id:\n\
    \          type: integer\n\
    \          format: int64\n\
    \        name:\n\
    \          type: string\n\
    \        tag:\n\
    \          type: string\n"

  fun runAll () =
    let
      val mj = O.parseJson jsonSpec
      val my = O.parseYaml yamlSpec

      (* ---------- top-level fields ---------- *)
      val () = section "top-level document"
      val () = checkString "openapi version" ("3.0.0", #openapi mj)
      val () = checkString "info.title" ("Petstore", #title (#info mj))
      val () = checkString "info.version" ("1.0.0", #version (#info mj))
      val () = checkBool "info.description present"
                 (true, #description (#info mj) = SOME "A sample API")
      val () = checkInt "one server" (1, List.length (#servers mj))
      val () = checkString "server url"
                 ("https://api.example.com/v1", #url (hd (#servers mj)))
      val () = checkInt "one path" (1, List.length (#paths mj))

      (* ---------- the /pets path ---------- *)
      val () = section "/pets path item"
      val (ppath, pitem) = hd (#paths mj)
      val () = checkString "path key" ("/pets", ppath)
      val () = checkBool "has get" (true, isSome (#get pitem))
      val () = checkBool "has post" (true, isSome (#post pitem))
      val () = checkBool "no delete" (false, isSome (#delete pitem))

      val getOp = valOf (#get pitem)
      val () = checkBool "get.operationId" (true, #operationId getOp = SOME "listPets")
      val () = checkBool "get.summary" (true, #summary getOp = SOME "List all pets")
      val () = checkInt "get has one response" (1, List.length (#responses getOp))
      val (code, resp) = hd (#responses getOp)
      val () = checkString "response code" ("200", code)
      val () = checkString "response description" ("A list of pets", #description resp)

      (* array schema with $ref items *)
      val (mt, arrSchema) = hd (#content resp)
      val () = checkString "media type" ("application/json", mt)
      val () =
        check "200 schema is an array of $ref Pet"
          (case arrSchema of
               O.Schema { stype = SOME "array",
                          items = SOME (O.Schema { sref = SOME r, ... }), ... } =>
                 r = "#/components/schemas/Pet"
             | _ => false)

      val postOp = valOf (#post pitem)
      val () = checkBool "post.operationId" (true, #operationId postOp = SOME "createPet")
      val rb = valOf (#requestBody postOp)
      val () = checkBool "requestBody required" (true, #required rb)
      val () =
        check "requestBody schema is $ref Pet"
          (case #content rb of
               [ (_, O.Schema { sref = SOME r, ... }) ] => r = "#/components/schemas/Pet"
             | _ => false)

      (* ---------- components.schemas.Pet ---------- *)
      val () = section "components.schemas.Pet"
      val comps = valOf (#components mj)
      val (pname, petSchema) = hd (#schemas comps)
      val () = checkString "schema name" ("Pet", pname)
      val () =
        check "Pet object with required + ordered properties"
          (case petSchema of
               O.Schema { stype = SOME "object", required = ["id", "name"],
                          properties = [ ("id", O.Schema { stype = SOME "integer",
                                                           sformat = SOME "int64", ... }),
                                         ("name", O.Schema { stype = SOME "string", ... }),
                                         ("tag", O.Schema { stype = SOME "string", ... }) ],
                          ... } => true
             | _ => false)

      (* ---------- JSON form == YAML form ---------- *)
      val () = section "JSON and YAML parse to the same model"
      val () = checkBool "models structurally equal" (true, O.equal (mj, my))

      (* ---------- round-trips ---------- *)
      val () = section "round-trips"
      val () = checkBool "parseJson (toJson m) = m" (true, O.equal (O.parseJson (O.toJson mj), mj))
      val () = checkBool "parseYaml (toYaml m) = m" (true, O.equal (O.parseYaml (O.toYaml mj), mj))
      val () = checkBool "toJson then re-parse equals YAML model"
                 (true, O.equal (O.parseJson (O.toJson my), mj))
      val () = checkBool "auto-detect parse JSON" (true, O.equal (O.parse jsonSpec, mj))
      val () = checkBool "auto-detect parse YAML" (true, O.equal (O.parse yamlSpec, mj))

      (* ---------- errors ---------- *)
      val () = section "errors"
      val () = checkRaises "parseJson raises on garbage" (fn () => O.parseJson "{ not valid")
      val () = checkBool "parseOpt NONE on garbage" (true, not (isSome (O.parseOpt "{ : : :")))
      val () = checkBool "parseOpt SOME on valid" (true, isSome (O.parseOpt jsonSpec))

      (* ---------- large integers survive the YAML<->JSON bridge ----------
         `1700000000000` (a millisecond epoch) is > 2^31, so it does not fit a
         fixed-width 32-bit `int` (MLton's default; Poly/ML's `int` is 63-bit,
         also fixed-width). Both compilers' `IntInf` is arbitrary precision.
         Before `JInt` became `IntInf.int` this value round-tripped WRONG or
         CRASHED: the YAML->JSON bridge's `IntInf.toInt` raised `Overflow`, and
         `Int.fromString`/`Int.toString` overflowed under 32-bit MLton. We place
         it in an `enum`, whose members are carried through the typed model as
         typed values (`VInt` holds an `IntInf.int`), so the
         value survives parse -> model -> re-serialize end to end. *)
      val () = section "large integers (YAML<->JSON, > 2^31)"
      val bigYaml =
        "openapi: '3.0.0'\n\
        \info:\n\
        \  title: Big\n\
        \  version: '1.0.0'\n\
        \paths: {}\n\
        \components:\n\
        \  schemas:\n\
        \    Stamp:\n\
        \      type: integer\n\
        \      enum:\n\
        \        - 1700000000000\n"
      val bigJson =
        "{\n\
        \  \"openapi\": \"3.0.0\",\n\
        \  \"info\": { \"title\": \"Big\", \"version\": \"1.0.0\" },\n\
        \  \"paths\": {},\n\
        \  \"components\": {\n\
        \    \"schemas\": {\n\
        \      \"Stamp\": { \"type\": \"integer\", \"enum\": [ 1700000000000 ] }\n\
        \    }\n\
        \  }\n\
        \}"
      (* Pull the single enum member out of the Stamp schema. *)
      fun stampEnum (m : O.openapi) =
        case #components m of
            SOME { schemas = [ (_, O.Schema { enum, ... }) ] } =>
              List.map O.valueToString enum
          | _ => [ "<no Stamp schema>" ]
      val myBig = O.parseYaml bigYaml
      val mjBig = O.parseJson bigJson
      val () = checkStringList "YAML large int preserved losslessly"
                 (["1700000000000"], stampEnum myBig)
      val () = checkStringList "JSON large int preserved losslessly"
                 (["1700000000000"], stampEnum mjBig)
      val () = checkBool "YAML and JSON large-int models equal"
                 (true, O.equal (myBig, mjBig))
      (* Full YAML<->JSON round-trips through both serializers (the bridge path
         that used to crash on `IntInf.toInt`). *)
      val () = checkBool "large int survives parseJson (toJson m)"
                 (true, O.equal (O.parseJson (O.toJson mjBig), mjBig))
      val () = checkBool "large int survives parseYaml (toYaml m)"
                 (true, O.equal (O.parseYaml (O.toYaml myBig), myBig))
      val () = checkStringList "large int still intact after JSON round-trip"
                 (["1700000000000"], stampEnum (O.parseJson (O.toJson mjBig)))
      val () = checkStringList "large int still intact after YAML round-trip"
                 (["1700000000000"], stampEnum (O.parseYaml (O.toYaml myBig)))

      (* A document with one operation (its members as JSON text) and one
         schema S. *)
      fun docWith (opMembers, schema) =
        "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"T\",\"version\":\"1\"},\
        \\"paths\":{\"/p\":{\"get\":{" ^ opMembers ^ "}}},\
        \\"components\":{\"schemas\":{\"S\":" ^ schema ^ "}}}"
      fun getOf (m : O.openapi) = valOf (#get (#2 (hd (#paths m))))
      fun roundTrips name m =
        ( checkBool (name ^ ": parseJson (toJson m) = m") (true, O.equal (O.parseJson (O.toJson m), m))
        ; checkBool (name ^ ": parseYaml (toYaml m) = m") (true, O.equal (O.parseYaml (O.toYaml m), m)) )
      fun raises name msg thunk =
        checkString name (msg, (ignore (thunk ()); "no exception")
                               handle O.OpenApiError m => m)

      val () = section "$ref in parameters, responses and request bodies"
      val mr = O.parseJson (docWith
        ("\"parameters\":[{\"$ref\":\"#/components/parameters/limit\"},\
         \{\"name\":\"q\",\"in\":\"query\"}],\
         \\"requestBody\":{\"$ref\":\"#/components/requestBodies/B\"},\
         \\"responses\":{\"200\":{\"$ref\":\"#/components/responses/Ok\"},\
         \\"404\":{\"description\":\"\"}}", "{}"))
      val opr = getOf mr
      val () = checkBool "parameter references" (true,
                 List.map O.parameterRef (#parameters opr)
                   = [SOME "#/components/parameters/limit", NONE])
      val () = checkString "inline parameter name" ("q", #name (List.last (#parameters opr)))
      val () = checkBool "request body reference" (true,
                 O.requestBodyRef (valOf (#requestBody opr)) = SOME "#/components/requestBodies/B")
      val () = checkBool "response references" (true,
                 List.map (O.responseRef o #2) (#responses opr)
                   = [SOME "#/components/responses/Ok", NONE])
      val () = roundTrips "references" mr
      val () = checkBool "references can be built" (true,
                 hd (#parameters opr) = O.refParameter "#/components/parameters/limit"
                 andalso #requestBody opr = SOME (O.refRequestBody "#/components/requestBodies/B")
                 andalso #2 (hd (#responses opr)) = O.refResponse "#/components/responses/Ok")
      val msib = O.parseJson (docWith
        ("\"parameters\":[{\"$ref\":\"#/p\",\"name\":\"n\",\"in\":\"query\",\"description\":\"d\"}],\
         \\"responses\":{\"200\":{\"$ref\":\"#/r\",\"description\":\"d\"}}", "{}"))
      val () = checkBool "description next to $ref is kept" (true,
                 #description (hd (#parameters (getOf msib))) = SOME "d"
                 andalso #description (#2 (hd (#responses (getOf msib)))) = "d")
      val () = roundTrips "references with siblings" msib
      val outr = O.toJson mr
      fun times sub =
        let fun go (s, n) =
              let val (_, rest) = Substring.position sub s
              in if Substring.isEmpty rest then n
                 else go (Substring.triml (String.size sub) rest, n + 1) end
        in go (Substring.full outr, 0) end
      val () = checkInt "only the inline response has a description" (1, times "\"description\"")
      val () = checkInt "only the inline parameter has a name" (1, times "\"name\"")
      val () = raises "a parameter without $ref still needs a name"
                 "missing required field 'name'"
                 (fn () => O.parseJson (docWith ("\"parameters\":[{\"in\":\"query\"}]", "{}")))

      val () = section "YAML document markers"
      val body = "openapi: '3.0.0'\ninfo:\n  title: T\n  version: '1'\npaths: {}\n"
      val plain = O.parseYaml body
      fun sameAsPlain name src =
        checkBool name (true, O.equal (O.parseYaml src, plain) handle O.OpenApiError _ => false)
      val () = sameAsPlain "leading ---" ("---\n" ^ body)
      val () = sameAsPlain "comment above ---" ("# generated\n---\n" ^ body)
      val () = sameAsPlain "trailing ---" (body ^ "---\n")
      val () = raises "two documents" "expected a single YAML document"
                 (fn () => O.parseYaml (body ^ "---\n" ^ body))
      val () = raises "no document" "empty YAML document" (fn () => O.parseYaml "")

      val () = section "enum members keep their type"
      fun enumOf (m : O.openapi) =
        case #components m of
            SOME { schemas = [ (_, O.Schema { enum, ... }) ] } => enum
          | _ => []
      val me = O.parseJson (docWith
                 ("", "{\"enum\":[1,\"1\",true,\"true\",null,0.5,2.0,[1,\"a\"],{\"k\":false}]}"))
      val () = check "typed members"
                 (case enumOf me of
                      [ O.VInt 1, O.VStr "1", O.VBool true, O.VStr "true", O.VNull
                      , O.VReal _, O.VReal "2.0"
                      , O.VArr [O.VInt 1, O.VStr "a"], O.VObj [("k", O.VBool false)] ] => true
                    | _ => false)
      val () = checkBool "all of them survive JSON" (true, O.equal (O.parseJson (O.toJson me), me))
      val () = roundTrips "enum" me
      val () = checkBool "JSON and YAML numbers agree" (true,
                 enumOf (O.parseJson (docWith ("", "{\"enum\":[0.5,5e-1,1.25]}")))
                   = enumOf (O.parseYaml (body ^
                       "components:\n  schemas:\n    S:\n      enum: [0.5, 0.50, 1.25]\n")))
      val mn = O.parseJson (docWith ("", "{\"enum\":[-3,-0.5]}"))
      val () = checkString "negative integer as text" ("-3", O.valueToString (hd (enumOf mn)))
      val () = roundTrips "negative numbers" mn
      fun withEnum vs : O.openapi =
        { openapi = #openapi me, info = #info me, servers = #servers me, paths = #paths me
        , components = SOME { schemas = [ ("S", O.Schema
            { sref = NONE, stype = NONE, sformat = NONE, properties = [], items = NONE
            , required = [], enum = vs }) ] } }
      val () = raises "toJson refuses a VReal that is not a number" "not a JSON number: x"
                 (fn () => O.toJson (withEnum [O.VReal "x"]))

      val () = section "YAML output"
      fun enumLines m =
        List.mapPartial
          (fn l => if String.isPrefix "        - " l then SOME (String.extract (l, 10, NONE)) else NONE)
          (String.fields (fn c => c = #"\n") (O.toYaml m))
      val () = checkStringList "numbers" (["-3", "2.0", "-2.0", "-0.5"],
                 enumLines (withEnum [O.VInt ~3, O.VReal "2.0", O.VReal "-2.0", O.VReal "-0.5"]))
      val () = checkBool "ends with a newline" (true, String.isSuffix "\n" (O.toYaml me))
      val () = roundTrips "tiny and huge reals"
                 (O.parseJson (docWith ("", "{\"enum\":[1e-20,-2.5e-7,1.5e300]}")))
      val () = roundTrips "strings that look like something else"
                 (withEnum (List.map O.VStr
                   ["True", "NULL", "false", "~", "-3", "2.0", "*/*", "&a", "!t", "%d", "@x", "`",
                    "|", ">=1", "?", "? a", "a\\b", "*\\", "a\rb", "", " x ", "a: b", "#", "\"q\""]))
      val () = checkStringList "quoted where YAML needs it"
                 (["\"True\"", "\"*/*\"", "\"@x\"", "plain", "a*b"],
                  enumLines (withEnum (List.map O.VStr ["True", "*/*", "@x", "plain", "a*b"])))
      val () = checkStringList "hexadecimal and octal look-alikes are quoted"
                 (["\"0x1F\"", "\"0o17\""],
                  enumLines (withEnum (List.map O.VStr ["0x1F", "0o17"])))
      (* the whole document, not only enum members *)
      val odd = O.parseJson
        "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"Null\",\"version\":\"1.0\"},\
        \\"paths\":{\"/a\":{\"get\":{\"summary\":\"True\",\"responses\":{\"200\":\
        \{\"description\":\"FALSE\",\"content\":{\"*/*\":{\"schema\":{\"type\":\"string\"}}}}}}}}}"
      val () = roundTrips "True, Null, FALSE, 1.0 and */* in other fields" odd

      val () = section "unquoted versions in YAML"
      fun versions v info =
        let val m = O.parseYaml ("openapi: " ^ v ^ "\ninfo:\n  title: T\n  version: "
                                 ^ info ^ "\npaths: {}\n")
        in [#openapi m, #version (#info m)] end
        handle O.OpenApiError e => [e]
      val () = checkStringList "3.0.0, 1.0.0" (["3.0.0", "1.0.0"], versions "3.0.0" "1.0.0")
      val () = checkStringList "3.0.3, 2024-01-02"
                 (["3.0.3", "2024-01-02"], versions "3.0.3" "2024-01-02")
      val () = checkStringList "with comments" (["3.0.3", "1.2.3"],
                 versions "3.0.3 # spec" "1.2.3 # ours")
      val () = checkStringList "1.0 is a number and must be quoted"
                 (["field 'version' must be a string"], versions "3.0.0" "1.0")
    in
      Harness.run ()
    end

  val run = runAll
end
