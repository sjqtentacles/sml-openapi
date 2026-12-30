(* openapi.sml -- a typed OpenAPI 3.0 model with YAML + JSON parsers and
   serializers. Both syntaxes are funnelled through the vendored sml-json
   `Json.json` AST: JSON input is parsed directly by sml-json, YAML input is
   parsed by sml-yaml and adapted to `Json.json`. Serialization goes the other
   way (model -> Json.json -> JSON text or YAML text). *)

structure OpenApi :> OPENAPI =
struct
  (* ===================== model ===================== *)
  datatype value =
      VNull
    | VBool of bool
    | VInt  of IntInf.int
    | VReal of string
    | VStr  of string
    | VArr  of value list
    | VObj  of (string * value) list

  datatype schema = Schema of
    { sref       : string option
    , stype      : string option
    , sformat    : string option
    , properties : (string * schema) list
    , items      : schema option
    , required   : string list
    , enum       : value list }

  type info =
    { title : string, version : string, description : string option }
  type server = { url : string, description : string option }
  type parameter =
    { name : string, location : string, required : bool
    , description : string option, schema : schema option }
  type mediaType = string * schema
  type response = { description : string, content : mediaType list }
  type requestBody =
    { description : string option, required : bool, content : mediaType list }
  type operation =
    { operationId : string option, summary : string option
    , description : string option, parameters : parameter list
    , requestBody : requestBody option, responses : (string * response) list }
  type pathItem =
    { get : operation option, put : operation option, post : operation option
    , delete : operation option, patch : operation option }
  type components = { schemas : (string * schema) list }
  type openapi =
    { openapi : string, info : info, servers : server list
    , paths : (string * pathItem) list, components : components option }

  exception OpenApiError of string
  fun oerr m = raise OpenApiError m

  val emptySchema =
      Schema { sref = NONE, stype = NONE, sformat = NONE, properties = [],
               items = NONE, required = [], enum = [] }

  (* ===================== references ===================== *)
  (* "$ref" is neither a parameter location nor a media type, so it marks a
     reference without a field of its own (see openapi.sig). *)
  val refKey = "$ref"

  fun refEntry target =
      (refKey, Schema { sref = SOME target, stype = NONE, sformat = NONE,
                        properties = [], items = NONE, required = [], enum = [] })
  fun contentRef content =
      case List.find (fn (k, _) => k = refKey) content of
          SOME (_, Schema { sref, ... }) => sref
        | NONE => NONE

  fun parameterRef ({ name, location, ... } : parameter) =
      if location = refKey then SOME name else NONE
  fun responseRef ({ content, ... } : response) = contentRef content
  fun requestBodyRef ({ content, ... } : requestBody) = contentRef content

  fun refParameter target : parameter =
      { name = target, location = refKey, required = false,
        description = NONE, schema = NONE }
  fun refResponse target : response =
      { description = "", content = [refEntry target] }
  fun refRequestBody target : requestBody =
      { description = NONE, required = false, content = [refEntry target] }

  (* ===================== Json.json helpers ===================== *)
  fun asObj (Json.JObj kvs) = kvs
    | asObj _ = oerr "expected a JSON/YAML object"
  fun asArr (Json.JArr xs) = xs
    | asArr _ = oerr "expected a JSON/YAML array"
  fun find kvs k = Option.map #2 (List.find (fn (k2, _) => k2 = k) kvs)

  (* Render any scalar to a string (used for `required` members). *)
  fun scalarStr (Json.JStr s)  = s
    (* `JInt` is arbitrary-precision (`IntInf.int`); render it directly with
       `IntInf.toString` so large integers survive losslessly and print
       identically under MLton (fixed-width default `int`) and Poly/ML. *)
    | scalarStr (Json.JInt n)  = IntInf.toString n
    | scalarStr (Json.JBool b) = Bool.toString b
    | scalarStr Json.JNull     = "null"
    | scalarStr (Json.JReal _) = oerr "unexpected real scalar"
    | scalarStr _              = oerr "expected a scalar"

  fun strField kvs k =
      case find kvs k of
          SOME (Json.JStr s) => s
        | SOME _ => oerr ("field '" ^ k ^ "' must be a string")
        | NONE => oerr ("missing required field '" ^ k ^ "'")
  fun optStr kvs k =
      case find kvs k of
          SOME (Json.JStr s) => SOME s
        | SOME Json.JNull => NONE
        | SOME _ => oerr ("field '" ^ k ^ "' must be a string")
        | NONE => NONE
  fun boolField kvs k =
      case find kvs k of SOME (Json.JBool b) => b | _ => false

  (* ===================== value <-> Json.json ===================== *)
  fun valueOf j =
      case j of
          Json.JNull    => VNull
        | Json.JBool b  => VBool b
        | Json.JInt n   => VInt n
        | Json.JReal r  =>
            if Real.isFinite r then VReal (JsonPretty.toString j)
            else oerr "number is not finite"
        | Json.JStr s   => VStr s
        | Json.JArr xs  => VArr (List.map valueOf xs)
        | Json.JObj kvs => VObj (List.map (fn (k, v) => (k, valueOf v)) kvs)

  fun valueToJson v =
      case v of
          VNull    => Json.JNull
        | VBool b  => Json.JBool b
        | VInt n   => Json.JInt n
        | VReal s  =>
            (case Json.parseJson s of
                 CharParsec.Ok (j as Json.JReal _) => j
               | CharParsec.Ok (j as Json.JInt _)  => j
               | _ => oerr ("not a JSON number: " ^ s))
        | VStr s   => Json.JStr s
        | VArr xs  => Json.JArr (List.map valueToJson xs)
        | VObj kvs => Json.JObj (List.map (fn (k, v) => (k, valueToJson v)) kvs)

  fun valueToString (VStr s) = s
    | valueToString v = JsonPretty.toString (valueToJson v)

  (* ===================== model <- Json.json ===================== *)
  fun schemaOf j =
      let
        val kvs = asObj j
        val properties =
            case find kvs "properties" of
                SOME p => List.map (fn (k, v) => (k, schemaOf v)) (asObj p)
              | NONE => []
        val items =
            case find kvs "items" of SOME it => SOME (schemaOf it) | NONE => NONE
        val required =
            case find kvs "required" of
                SOME r => List.map scalarStr (asArr r) | NONE => []
        val enum =
            case find kvs "enum" of
                SOME e => List.map valueOf (asArr e) | NONE => []
      in
        Schema { sref = optStr kvs "$ref", stype = optStr kvs "type",
                 sformat = optStr kvs "format", properties = properties,
                 items = items, required = required, enum = enum }
      end

  fun contentOf j =
      List.map
        (fn (mt, mtobj) =>
            let val mkvs = asObj mtobj
            in (mt, case find mkvs "schema" of
                        SOME s => schemaOf s | NONE => emptySchema)
            end)
        (asObj j)
  (* The "content" of an object that may be a reference. *)
  fun contentOrRef kvs =
      (case optStr kvs refKey of SOME r => [refEntry r] | NONE => [])
      @ (case find kvs "content" of SOME c => contentOf c | NONE => [])

  fun responseOf j =
      let val kvs = asObj j
      in { description = (case find kvs "description" of
                              SOME (Json.JStr s) => s | _ => ""),
           content = contentOrRef kvs }
      end

  fun parameterOf j =
      let
        val kvs = asObj j
        (* a name or location next to a "$ref" is ignored, as OpenAPI says *)
        val (name, location) =
            case optStr kvs refKey of
                SOME r => (r, refKey)
              | NONE => (strField kvs "name", strField kvs "in")
      in { name = name, location = location,
           required = boolField kvs "required",
           description = optStr kvs "description",
           schema = (case find kvs "schema" of
                         SOME s => SOME (schemaOf s) | NONE => NONE) }
      end

  fun requestBodyOf j =
      let val kvs = asObj j
      in { description = optStr kvs "description",
           required = boolField kvs "required", content = contentOrRef kvs }
      end

  fun operationOf j =
      let val kvs = asObj j
      in { operationId = optStr kvs "operationId",
           summary = optStr kvs "summary",
           description = optStr kvs "description",
           parameters = (case find kvs "parameters" of
                             SOME ps => List.map parameterOf (asArr ps) | NONE => []),
           requestBody = (case find kvs "requestBody" of
                              SOME rb => SOME (requestBodyOf rb) | NONE => NONE),
           responses = (case find kvs "responses" of
                            SOME r => List.map (fn (c, ro) => (c, responseOf ro)) (asObj r)
                          | NONE => []) }
      end

  fun pathItemOf j =
      let
        val kvs = asObj j
        fun m name = case find kvs name of SOME ob => SOME (operationOf ob) | NONE => NONE
      in
        { get = m "get", put = m "put", post = m "post",
          delete = m "delete", patch = m "patch" }
      end

  fun componentsOf j =
      let val kvs = asObj j
      in { schemas = (case find kvs "schemas" of
                          SOME s => List.map (fn (k, v) => (k, schemaOf v)) (asObj s)
                        | NONE => []) }
      end

  fun serverOf j =
      let val kvs = asObj j
      in { url = strField kvs "url", description = optStr kvs "description" } end

  fun infoOf j =
      let val kvs = asObj j
      in { title = strField kvs "title", version = strField kvs "version",
           description = optStr kvs "description" }
      end

  fun modelFromJson j =
      let val kvs = asObj j
      in { openapi = strField kvs "openapi",
           info = (case find kvs "info" of
                       SOME i => infoOf i | NONE => oerr "missing 'info'"),
           servers = (case find kvs "servers" of
                          SOME ss => List.map serverOf (asArr ss) | NONE => []),
           paths = (case find kvs "paths" of
                        SOME p => List.map (fn (k, v) => (k, pathItemOf v)) (asObj p)
                      | NONE => []),
           components = (case find kvs "components" of
                             SOME c => SOME (componentsOf c) | NONE => NONE) }
      end

  (* ===================== Yaml.t -> Json.json ===================== *)
  fun yamlToJson y =
      case y of
          Yaml.Null    => Json.JNull
        | Yaml.Bool b  => Json.JBool b
          (* Both carry `IntInf.int`, so the bridge is the identity -- no
             conversion. The old `IntInf.toInt` narrowed to a machine `int` and
             would raise `Overflow` on integers past this compiler's `Int`
             range (e.g. large ids/timestamps past ~2^31 under MLton). *)
        | Yaml.Int i   => Json.JInt i
        | Yaml.Float r => Json.JReal r
        | Yaml.Str s   => Json.JStr s
        | Yaml.Seq xs  => Json.JArr (List.map yamlToJson xs)
        | Yaml.Map kvs => Json.JObj (List.map (fn (k, v) => (k, yamlToJson v)) kvs)

  (* ===================== parsing ===================== *)
  fun parseJson s =
      case Json.parseJson s of
          CharParsec.Ok j => modelFromJson j
        | CharParsec.Err e => raise OpenApiError (CharParsec.errorToString e)

  (* `parseAll` accepts `---` lines where `parse` does not. An empty document,
     such as the comments above a leading `---`, does not count. *)
  fun parseYaml s =
      (case List.filter (fn Yaml.Null => false | _ => true) (Yaml.parseAll s) of
           [doc] => modelFromJson (yamlToJson doc)
         | [] => oerr "empty YAML document"
         | _ => oerr "expected a single YAML document")
      handle Fail m => raise OpenApiError m

  fun looksLikeJson s =
      let
        fun skip i =
            if i >= String.size s then NONE
            else let val c = String.sub (s, i)
                 in if c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
                    then skip (i + 1) else SOME c
                 end
      in
        case skip 0 of SOME #"{" => true | SOME #"[" => true | _ => false
      end

  fun parse s = if looksLikeJson s then parseJson s else parseYaml s
  fun parseOpt s = SOME (parse s) handle OpenApiError _ => NONE

  (* ===================== model -> Json.json ===================== *)
  fun optField k NONE = []
    | optField k (SOME s) = [(k, Json.JStr s)]

  fun schemaToJson (Schema s) =
      Json.JObj (
        optField "$ref" (#sref s)
        @ optField "type" (#stype s)
        @ optField "format" (#sformat s)
        @ (case #required s of [] => []
             | r => [("required", Json.JArr (List.map Json.JStr r))])
        @ (case #enum s of [] => []
             | e => [("enum", Json.JArr (List.map valueToJson e))])
        @ (case #items s of NONE => []
             | SOME it => [("items", schemaToJson it)])
        @ (case #properties s of [] => []
             | ps => [("properties",
                       Json.JObj (List.map (fn (k, v) => (k, schemaToJson v)) ps))]))

  fun contentToJson content =
      Json.JObj (List.map (fn (mt, sch) =>
                    (mt, Json.JObj [("schema", schemaToJson sch)])) content)
  (* The members for `content`: a reference becomes "$ref". *)
  fun contentFields content =
      let
        val target = contentRef content
        val inline = if isSome target
                     then List.filter (fn (k, _) => k <> refKey) content
                     else content
      in
        optField refKey target
        @ (case inline of [] => [] | c => [("content", contentToJson c)])
      end

  fun responseToJson (r as { description, content } : response) =
      Json.JObj ((if isSome (responseRef r) andalso description = "" then []
                  else [("description", Json.JStr description)])
                 @ contentFields content)

  fun parameterToJson (p as { name, location, required, description, schema } : parameter) =
      Json.JObj ((case parameterRef p of
                      SOME r => [(refKey, Json.JStr r)]
                    | NONE => [("name", Json.JStr name), ("in", Json.JStr location)])
                 @ (if required then [("required", Json.JBool true)] else [])
                 @ optField "description" description
                 @ (case schema of NONE => [] | SOME sc => [("schema", schemaToJson sc)]))

  fun requestBodyToJson ({ description, required, content } : requestBody) =
      Json.JObj (optField "description" description
                 @ (if required then [("required", Json.JBool true)] else [])
                 @ contentFields content)

  fun operationToJson ({ operationId, summary, description, parameters,
                         requestBody, responses } : operation) =
      Json.JObj (
        optField "operationId" operationId
        @ optField "summary" summary
        @ optField "description" description
        @ (case parameters of [] => []
             | ps => [("parameters", Json.JArr (List.map parameterToJson ps))])
        @ (case requestBody of NONE => []
             | SOME rb => [("requestBody", requestBodyToJson rb)])
        @ (case responses of [] => []
             | rs => [("responses",
                       Json.JObj (List.map (fn (c, r) => (c, responseToJson r)) rs))]))

  fun pathItemToJson ({ get, put, post, delete, patch } : pathItem) =
      let fun op1 name NONE = []
            | op1 name (SOME ob) = [(name, operationToJson ob)]
      in
        Json.JObj (op1 "get" get @ op1 "post" post @ op1 "put" put
                   @ op1 "delete" delete @ op1 "patch" patch)
      end

  fun componentsToJson ({ schemas } : components) =
      Json.JObj (case schemas of [] => []
                   | s => [("schemas",
                            Json.JObj (List.map (fn (k, v) => (k, schemaToJson v)) s))])

  fun serverToJson ({ url, description } : server) =
      Json.JObj ([("url", Json.JStr url)] @ optField "description" description)

  fun infoToJson ({ title, version, description } : info) =
      Json.JObj ([("title", Json.JStr title), ("version", Json.JStr version)]
                 @ optField "description" description)

  fun modelToJson ({ openapi, info, servers, paths, components } : openapi) =
      Json.JObj (
        [("openapi", Json.JStr openapi), ("info", infoToJson info)]
        @ (case servers of [] => []
             | ss => [("servers", Json.JArr (List.map serverToJson ss))])
        @ [("paths", Json.JObj (List.map (fn (k, v) => (k, pathItemToJson v)) paths))]
        @ (case components of NONE => []
             | SOME c => [("components", componentsToJson c)]))

  (* ===================== serialization ===================== *)
  fun toJson m = JsonPretty.toStringIndent 2 (modelToJson m)

  (* YAML text of a string. sml-yaml quotes the strings that need it; the
     check here keeps the output safe for spellings of null/true/false and the
     characters that no plain scalar may start with, whatever it does. *)
  fun yamlStr s =
      let
        val text = Yaml.toString (Yaml.Str s)
        val lower = String.map Char.toLower s
        fun starts c = String.isPrefix (String.str c) s
        val special =
            List.exists (fn w => w = lower) ["null", "true", "false"]
            orelse List.exists starts (String.explode "&*!%@`|>")
            orelse s = "?" orelse String.isPrefix "? " s
            orelse CharVector.exists (fn c => c = #"\r") s
      in
        if special andalso not (String.isPrefix "\"" text)
        then "\"" ^ String.translate (fn #"\\" => "\\\\" | #"\r" => "\\r"
                                       | c => String.str c) s ^ "\""
        else text
      end

  (* YAML text of a real: "-" for SML's "~", and always a fraction or an
     exponent, so that it reads back as a real. *)
  fun yamlReal r =
      let val text = String.translate
                       (fn #"~" => "-" | #"E" => "e" | c => String.str c)
                       (Yaml.toString (Yaml.Float r))
      in if CharVector.exists (fn c => c = #"." orelse c = #"e") text
         then text else text ^ ".0"
      end

  (* Block-style YAML, laid out as `Yaml.toString` does. *)
  fun yamlOf json =
      let
        (* what fits on the line of its key or dash *)
        fun inline (Json.JStr s)  = SOME (yamlStr s)
          | inline (Json.JReal r) = SOME (yamlReal r)
          | inline (Json.JArr (_ :: _)) = NONE
          | inline (Json.JObj (_ :: _)) = NONE
          | inline j = SOME (JsonPretty.toString j)
        fun entry ind (head, sep, v) =
            case inline v of
                SOME text => [ind ^ head ^ sep ^ text]
              | NONE => (ind ^ head) :: block (ind ^ "  ") v
        and block ind (Json.JArr xs) =
              List.concat (List.map (fn x => entry ind ("-", " ", x)) xs)
          | block ind (Json.JObj kvs) =
              List.concat (List.map (fn (k, v) => entry ind (yamlStr k ^ ":", " ", v)) kvs)
          | block ind j = [ind ^ JsonPretty.toString j]
      in String.concat (List.map (fn line => line ^ "\n") (block "" json)) end

  fun toYaml m = yamlOf (modelToJson m)

  fun equal (a : openapi, b : openapi) = a = b
end
