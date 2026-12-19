(* Test stub for Sqlite_store: an in-memory row store that
   interprets exactly the SQL shapes lib/kv.ml generates
   (CAST(x'..' AS TEXT) literals, kv upsert/conditional lease
   update/delete, prefix range scan). Used only by the kv
   differential oracle so the real Kv code runs unmodified. *)

type error = Stub_error of string

type t = {
  rows : (string * string) list ref;
  last_sql : string ref;
}

let make () = { rows = ref []; last_sql = ref "" }

let clock = ref 0L

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.contents buf

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"

let now_ms () = !clock

let hex_decode h =
  let buf = Buffer.create (String.length h / 2) in
  let digit c =
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ -> 0
  in
  let i = ref 0 in
  while !i + 1 < String.length h do
    Buffer.add_char buf (Char.chr (digit h.[!i] * 16 + digit h.[!i + 1]));
    i := !i + 2
  done;
  Buffer.contents buf

(* Extract all CAST(x'..' AS TEXT) literal values in order. *)
let cast_literals sql =
  let out = ref [] in
  let n = String.length sql in
  let i = ref 0 in
  while !i < n do
    if
      !i + 7 < n
      && String.sub sql !i 7 = "CAST(x'"
    then begin
      let j = ref (!i + 7) in
      while !j < n && sql.[!j] <> '\'' do
        incr j
      done;
      out := hex_decode (String.sub sql (!i + 7) (!j - !i - 7)) :: !out;
      i := !j
    end
    else incr i
  done;
  List.rev !out

let contains hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i =
    if i + m > n then false
    else if String.sub hay i m = needle then true
    else go (i + 1)
  in
  go 0

let extract_owner value =
  match Json.parse value with
  | Ok v -> (
      match Json.find "owner" v with
      | Some (Json.String s) -> Some s
      | _ -> None)
  | Error _ -> None

let extract_until value =
  match Json.parse value with
  | Ok v -> (
      match Json.find "until" v with
      | Some (Json.Number raw) -> float_of_string_opt raw
      | _ -> None)
  | Error _ -> None

let upsert t key value =
  t.rows :=
    (key, value)
    :: List.filter (fun (k, _) -> k <> key) !(t.rows)

let exec t script =
  t.last_sql := script;
  let lits = cast_literals script in
  if contains script "INSERT INTO kv" then begin
    match lits with
    | key :: value :: _ ->
        if contains script "RETURNING key" then begin
          (* lease claim: conditional update *)
          let owner = List.nth lits 2 in
          let now =
            let marker = "json_extract(kv.value, '$.until') <= " in
            let i = ref 0 in
            while
              !i + String.length marker < String.length script
              && String.sub script !i (String.length marker) <> marker
            do
              incr i
            done;
            let j = ref (!i + String.length marker) in
            let num = Buffer.create 8 in
            while
              !j < String.length script
              && script.[!j] >= '0' && script.[!j] <= '9'
            do
              Buffer.add_char num script.[!j];
              incr j
            done;
            float_of_string (Buffer.contents num)
          in
          match List.assoc_opt key !(t.rows) with
          | None ->
              upsert t key value;
              Ok [ key ]
          | Some existing ->
              let owner_match = extract_owner existing = Some owner in
              let expired =
                match extract_until existing with
                | Some u -> u <= now
                | None -> false
              in
              if owner_match || expired then begin
                upsert t key value;
                Ok [ key ]
              end
              else Ok []
        end
        else begin
          upsert t key value;
          Ok []
        end
    | _ -> Ok []
  end
  else if contains script "DELETE FROM kv" then begin
    match lits with
    | key :: rest ->
        let do_delete =
          match rest with
          | owner :: _ -> (
              match List.assoc_opt key !(t.rows) with
              | Some existing -> extract_owner existing = Some owner
              | None -> false)
          | [] -> true
        in
        if do_delete then
          t.rows := List.filter (fun (k, _) -> k <> key) !(t.rows);
        Ok []
    | [] -> Ok []
  end
  else Ok []

let sorted_rows t =
  List.sort (fun (a, _) (b, _) -> String.compare a b) !(t.rows)

let query t _columns rest =
  t.last_sql := rest;
  let lits = cast_literals rest in
  if contains rest "ORDER BY key ASC LIMIT" then begin
    let limit =
      let marker = "LIMIT " in
      let i = ref 0 in
      while
        !i + String.length marker < String.length rest
        && String.sub rest !i (String.length marker) <> marker
      do
        incr i
      done;
      int_of_string
        (String.trim
           (String.sub rest
              (!i + String.length marker)
              (String.length rest - !i - String.length marker)))
    in
    let ge = if contains rest "key >= " then List.nth_opt lits 0 else None in
    let lt =
      if contains rest "key < " then
        List.nth_opt lits (if ge <> None then 1 else 0)
      else None
    in
    let gt =
      if contains rest "key > " then
        List.nth_opt lits
          ((if ge <> None then 1 else 0) + if lt <> None then 1 else 0)
      else None
    in
    let rows =
      sorted_rows t
      |> List.filter (fun (k, _) ->
             (match ge with None -> true | Some g -> k >= g)
             && (match lt with None -> true | Some l -> k < l)
             && (match gt with None -> true | Some g -> k > g))
    in
    let rec take n = function
      | [] -> []
      | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
    in
    Ok (List.map (fun (k, v) -> [ Some k; Some v ]) (take limit rows))
  end
  else if contains rest "WHERE key = " then begin
    match lits with
    | key :: _ -> (
        match List.assoc_opt key !(t.rows) with
        | Some v -> Ok [ [ Some v ] ]
        | None -> Ok [])
    | [] -> Ok []
  end
  else Ok []

let query_one t columns rest =
  match query t columns rest with
  | Ok (row :: _) -> Ok (Some row)
  | Ok [] -> Ok None
  | Error e -> Error e
