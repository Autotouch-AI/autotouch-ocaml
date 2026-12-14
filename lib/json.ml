type t =
  [ `Null
  | `Bool of bool
  | `Int of int
  | `Float of float
  | `String of string
  | `Assoc of (string * t) list
  | `List of t list
  ]

let escape_string buf s =
  Buffer.add_char buf '"';
  let len = String.length s in
  for i = 0 to len - 1 do
    match s.[i] with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c when Char.code c < 0x20 ->
      Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  done;
  Buffer.add_char buf '"'

let encode_float f =
  if not (Float.is_finite f) then
    "null"
  else
    let s = Printf.sprintf "%.17g" f in
    if String.length s > 0 && s.[String.length s - 1] = '.' then
      s ^ "0"
    else
      s

let rec to_buffer buf = function
  | `Null -> Buffer.add_string buf "null"
  | `Bool true -> Buffer.add_string buf "true"
  | `Bool false -> Buffer.add_string buf "false"
  | `Int n -> Buffer.add_string buf (string_of_int n)
  | `Float f -> Buffer.add_string buf (encode_float f)
  | `String s -> escape_string buf s
  | `List items ->
    Buffer.add_char buf '[';
    List.iteri
      (fun i item ->
        if i > 0 then Buffer.add_char buf ',';
        to_buffer buf item)
      items;
    Buffer.add_char buf ']'
  | `Assoc fields ->
    Buffer.add_char buf '{';
    List.iteri
      (fun i (k, v) ->
        if i > 0 then Buffer.add_char buf ',';
        escape_string buf k;
        Buffer.add_char buf ':';
        to_buffer buf v)
      fields;
    Buffer.add_char buf '}'

let to_string v =
  let buf = Buffer.create 128 in
  to_buffer buf v;
  Buffer.contents buf

exception Parse_error of string

type parser_state = {
  src : string;
  len : int;
  mutable pos : int;
}

let fail st msg =
  raise (Parse_error (Printf.sprintf "%s at offset %d" msg st.pos))

let skip_ws st =
  while
    st.pos < st.len
    &&
    match st.src.[st.pos] with
    | ' ' | '\t' | '\r' | '\n' -> true
    | _ -> false
  do
    st.pos <- st.pos + 1
  done

let peek st =
  if st.pos < st.len then Some st.src.[st.pos] else None

let consume_literal st lit =
  let n = String.length lit in
  if st.pos + n > st.len then
    fail st ("unexpected end of input while expecting " ^ lit);
  for i = 0 to n - 1 do
    if st.src.[st.pos + i] <> lit.[i] then
      fail st ("expected " ^ lit)
  done;
  st.pos <- st.pos + n

let hex_digit c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> 10 + (Char.code c - Char.code 'a')
  | 'A' .. 'F' -> 10 + (Char.code c - Char.code 'A')
  | _ -> -1

let parse_hex4 st =
  if st.pos + 4 > st.len then
    fail st "incomplete \\u escape";
  let acc = ref 0 in
  for i = 0 to 3 do
    let d = hex_digit st.src.[st.pos + i] in
    if d < 0 then fail st "invalid hex digit in \\u escape";
    acc := (!acc lsl 4) lor d
  done;
  st.pos <- st.pos + 4;
  !acc

let parse_string st =
  if peek st <> Some '"' then fail st "expected '\"'";
  st.pos <- st.pos + 1;
  let buf = Buffer.create 32 in
  let rec loop () =
    if st.pos >= st.len then fail st "unterminated string";
    let c = st.src.[st.pos] in
    st.pos <- st.pos + 1;
    match c with
    | '"' -> Buffer.contents buf
    | '\\' ->
      if st.pos >= st.len then fail st "unterminated escape sequence";
      let esc = st.src.[st.pos] in
      st.pos <- st.pos + 1;
      (match esc with
       | '"' -> Buffer.add_char buf '"'
       | '\\' -> Buffer.add_char buf '\\'
       | '/' -> Buffer.add_char buf '/'
       | 'b' -> Buffer.add_char buf '\b'
       | 'f' -> Buffer.add_char buf '\012'
       | 'n' -> Buffer.add_char buf '\n'
       | 'r' -> Buffer.add_char buf '\r'
       | 't' -> Buffer.add_char buf '\t'
       | 'u' ->
         let code = parse_hex4 st in
         let cp =
           if code >= 0xD800 && code <= 0xDBFF then (
             if st.pos + 2 > st.len || st.src.[st.pos] <> '\\' || st.src.[st.pos + 1] <> 'u'
             then
               fail st "missing low surrogate after high surrogate";
             st.pos <- st.pos + 2;
             let low = parse_hex4 st in
             if low < 0xDC00 || low > 0xDFFF then
               fail st "invalid low surrogate";
             0x10000 + ((code - 0xD800) lsl 10) + (low - 0xDC00))
           else if code >= 0xDC00 && code <= 0xDFFF then
             fail st "unexpected unpaired low surrogate"
           else
             code
         in
         if not (Uchar.is_valid cp) then fail st "invalid unicode scalar value";
         Buffer.add_utf_8_uchar buf (Uchar.of_int cp)
       | _ -> fail st "invalid escape sequence");
      loop ()
    | c when Char.code c < 0x20 ->
      fail st "unescaped control character in string"
    | c ->
      Buffer.add_char buf c;
      loop ()
  in
  loop ()

let is_digit c = c >= '0' && c <= '9'

let parse_number st =
  let start = st.pos in
  let is_float = ref false in
  if peek st = Some '-' then st.pos <- st.pos + 1;
  (match peek st with
   | Some '0' -> st.pos <- st.pos + 1
   | Some c when c >= '1' && c <= '9' ->
     st.pos <- st.pos + 1;
     while st.pos < st.len && is_digit st.src.[st.pos] do
       st.pos <- st.pos + 1
     done
   | _ -> fail st "invalid number");
  if peek st = Some '.' then (
    is_float := true;
    st.pos <- st.pos + 1;
    if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
      fail st "expected digit after decimal point";
    while st.pos < st.len && is_digit st.src.[st.pos] do
      st.pos <- st.pos + 1
    done);
  (match peek st with
   | Some ('e' | 'E') ->
     is_float := true;
     st.pos <- st.pos + 1;
     (match peek st with
      | Some ('+' | '-') -> st.pos <- st.pos + 1
      | _ -> ());
     if st.pos >= st.len || not (is_digit st.src.[st.pos]) then
       fail st "expected digit in exponent";
     while st.pos < st.len && is_digit st.src.[st.pos] do
       st.pos <- st.pos + 1
     done
   | _ -> ());
  let raw = String.sub st.src start (st.pos - start) in
  if not !is_float then
    match int_of_string_opt raw with
    | Some n -> `Int n
    | None ->
      (match float_of_string_opt raw with
       | Some f -> `Float f
       | None -> fail st ("invalid number: " ^ raw))
  else
    match float_of_string_opt raw with
    | Some f -> `Float f
    | None -> fail st ("invalid float: " ^ raw)

let rec parse_value st : t =
  skip_ws st;
  match peek st with
  | None -> fail st "unexpected end of input"
  | Some 'n' ->
    consume_literal st "null";
    `Null
  | Some 't' ->
    consume_literal st "true";
    `Bool true
  | Some 'f' ->
    consume_literal st "false";
    `Bool false
  | Some '"' -> `String (parse_string st)
  | Some '[' -> parse_array st
  | Some '{' -> parse_object st
  | Some c when c = '-' || is_digit c -> parse_number st
  | Some c -> fail st (Printf.sprintf "unexpected character '%c'" c)

and parse_array st : t =
  st.pos <- st.pos + 1;
  skip_ws st;
  if peek st = Some ']' then (
    st.pos <- st.pos + 1;
    `List [])
  else
    let rec loop acc =
      let v = parse_value st in
      skip_ws st;
      match peek st with
      | Some ',' ->
        st.pos <- st.pos + 1;
        loop (v :: acc)
      | Some ']' ->
        st.pos <- st.pos + 1;
        `List (List.rev (v :: acc))
      | _ -> fail st "expected ',' or ']' in array"
    in
    loop []

and parse_object st : t =
  st.pos <- st.pos + 1;
  skip_ws st;
  if peek st = Some '}' then (
    st.pos <- st.pos + 1;
    `Assoc [])
  else
    let rec loop acc =
      skip_ws st;
      let key = parse_string st in
      skip_ws st;
      if peek st <> Some ':' then fail st "expected ':' after object key";
      st.pos <- st.pos + 1;
      let v = parse_value st in
      skip_ws st;
      match peek st with
      | Some ',' ->
        st.pos <- st.pos + 1;
        loop ((key, v) :: acc)
      | Some '}' ->
        st.pos <- st.pos + 1;
        `Assoc (List.rev ((key, v) :: acc))
      | _ -> fail st "expected ',' or '}' in object"
    in
    loop []

let of_string src =
  let st = { src; len = String.length src; pos = 0 } in
  try
    let v = parse_value st in
    skip_ws st;
    if st.pos < st.len then
      fail st "unexpected trailing content"
    else
      Ok v
  with Parse_error msg -> Error msg

let member key = function
  | `Assoc fields ->
    (match List.assoc_opt key fields with
     | Some v -> v
     | None -> `Null)
  | _ -> `Null

let to_string_opt = function
  | `String s -> Some s
  | _ -> None

let to_bool_opt = function
  | `Bool b -> Some b
  | _ -> None

let to_int_opt = function
  | `Int n -> Some n
  | _ -> None

let to_list_opt = function
  | `List xs -> Some xs
  | _ -> None

let to_assoc_opt = function
  | `Assoc kvs -> Some kvs
  | _ -> None
