(* Copyright (c) 2014-2017 David Kaloper Meršinjak. All rights reserved.
   See LICENSE.md. *)

open Asn_core

module Writer = Asn_writer

module type Prim = sig
  type t
  val of_octets  : strict:bool -> string -> t
  val to_writer  : t -> Writer.t
  val random     : unit -> t
end

module type Prim_s = sig
  include Prim
  val random : ?size:int -> unit -> t
  val concat : t list -> t
  val length : t -> int
end

let rec replicate_l n f =
  if n < 1 then [] else f () :: replicate_l (pred n) f

let max_r_int = (1 lsl 30) - 1

let random_int () = Random.int max_r_int

let random_int_r a b = a + Random.int (b - a)

let random_size = function
  | Some size -> size
  | None      -> Random.int 20

let random_string ?size ~chars:(lo, hi) () =
  String.init (random_size size)
    (fun _ -> Char.chr (random_int_r lo hi))

module Int64 = struct

  include Int64

  let ( + )  = add
  and ( - )  = sub
  and ( * )  = mul
  and ( / )  = div
  and (lsl)  = shift_left
  and (lsr)  = shift_right_logical
  and (asr)  = shift_right
  and (lor)  = logor
  and (land) = logand

  let max_p_int = Int64.of_int Stdlib.max_int

  let to_nat_checked i64 =
    if i64 < 0L || i64 > max_p_int then None else Some (to_int i64)

end

module Boolean : Prim with type t = bool = struct

  type t = bool

  let of_octets ~strict buf =
    if String.length buf = 1 then
      let v = String.get_uint8 buf 0 in
      if strict && (v = 0xFF || v = 0x00) then
        v = 0xFF
      else if strict then
        parse_error "BOOLEAN (DER): %u" v
      else
        v <> 0x00
    else parse_error "BOOLEAN: %a" pp_octets buf

  let to_writer b = Writer.of_byte (if b then 0xff else 0x00)

  let random = Random.bool
end

module Null : Prim with type t = unit = struct

  type t = unit

  let of_octets ~strict:_ buf =
    if String.length buf <> 0 then
      parse_error "NULL: %a" pp_octets buf

  let to_writer () = Writer.empty

  let random () = ()
end

module Integer : Prim_s with type t = string = struct

  type t = string

  let of_octets ~strict:_ buf =
    match String.length buf with
    | 0 -> parse_error "INTEGER: length 0"
    | 1 -> buf
    | _ ->
        let w0 = String.get_uint16_be buf 0 in
        match w0 land 0xff80 with
        | 0x0000 | 0xff80 -> parse_error "INTEGER: redundant form"
        | _ -> buf

  let to_writer = Writer.of_octets

  (* we produce integers that fit into an int *)
  let random ?size () =
    let rec one () =
      let buf = random_string ?size ~chars:(0, 256) () in
      match String.length buf with
      | 0 -> one ()
      | 1 -> buf
      | _ ->
        match String.get_uint16_be buf 0 land 0xff80 with
        | 0x0000 | 0xff80 -> one ()
        | _ -> buf
    in
    one ()

  let concat = String.concat ""

  let length = String.length

end

module Gen_string : Prim_s with type t = string = struct

  type t = string

  let of_octets ~strict:_ x = x

  let to_writer = Writer.of_octets

  let random ?size () =
    random_string ?size ~chars:(32, 127) ()

  let (concat, length) = String.(concat "", length)
end

module Octets : Prim_s with type t = string = struct

  type t = string

  let of_octets ~strict:_ buf = buf

  let to_writer = Writer.of_octets

  let random ?size () =
    random_string ?size ~chars:(0, 256) ()

  let concat = String.concat ""

  let length = String.length

end

module Bits : sig

  include Prim_s with type t = bits

  val to_array : t -> bool array
  val of_array : bool array -> t

end =
struct

  type t = int * string

  let of_octets ~strict buf =
    let n = String.length buf in
    if n = 0 then parse_error "BITS" else
    let unused = String.get_uint8 buf 0 in
    if n = 1 && unused > 0 || unused > 7 then
      parse_error "BITS"
    else if strict && String.get_uint8 buf (String.length buf - 1) land (1 lsl unused - 1) <> 0 then
      parse_error "BITS"
    else
      unused, Octets.of_octets ~strict (String.sub buf 1 (String.length buf - 1))

  let to_writer (unused, buf) =
    let size = String.length buf in
    let write off buf' =
      Bytes.set_uint8 buf' off unused;
      Bytes.blit_string buf 0 buf' (off + 1) size in
    Writer.immediate (size + 1) write

  let to_array (unused, cs) =
    Array.init (String.length cs * 8 - unused) @@ fun i ->
      let byte = (String.get_uint8 cs (i / 8)) lsl (i mod 8) in
      byte land 0x80 = 0x80

  let (|<) n = function
    | true  -> (n lsl 1) lor 1
    | false -> (n lsl 1)

  let of_array arr =
    let buf = Bytes.create ((Array.length arr + 7) / 8) in
    match
      Array.fold_left
        (fun (n, acc, i) bit ->
          if n = 8 then
            ( Bytes.set_uint8 buf i acc ; (1, 0 |< bit, i + 1) )
          else (n + 1, acc |< bit, i))
        (0, 0, 0)
        arr
    with
    | (0, _acc, _) -> (0, Bytes.unsafe_to_string buf)
    | (n, acc, i) ->
        Bytes.set_uint8 buf i (acc lsl (8 - n));
        (8 - n, Bytes.unsafe_to_string buf)

  let random ?size () = (0, Octets.random ?size ())

  let concat bufs =
    let (unused, bufs') =
      let rec go = function
        | []           -> (0, [])
        | [(u, buf)]    -> (u, [buf])
        | (_, buf)::bufs -> let (u, bufs') = go bufs in (u, buf::bufs') in
      go bufs in
    (unused, String.concat "" bufs')

  and length (unused, buf) = String.length buf - unused

end

module OID = struct

  open Asn_oid

  let uint64_chain buf i n =
    let rec go acc buf i = function
      0 -> parse_error "OID: unterminated component"
    | n ->
        match String.get_uint8 buf i with
          0x80 when acc = 0L -> parse_error "OID: redundant form"
        | b ->
            let lo  = b land 0x7f in
            let acc = Int64.(logor (shift_left acc 7) (of_int lo)) in
            if b < 0x80 then (acc, i + 1) else go acc buf (i + 1) (n - 1) in
    if n < 1 then parse_error "OID: 0 length component" else
      go 0L buf i (min n 8)

  let int_chain buf i n =
    let (n, i) = uint64_chain buf i n in
    match Int64.to_nat_checked n with
      Some n -> (n, i) | _ -> parse_error "OID: component out of range"

  let of_octets ~strict:_ buf =
    let[@tail_mod_cons] rec components buf i = function
      0 -> []
    | n -> let (c, i') = int_chain buf i n in
           c :: (components[@tailcall]) buf i' (n + i - i') in
    match String.length buf with
      0 -> parse_error "OID: 0 length"
    | n ->
        let (b1, i) = int_chain buf 0 n in
        let v1 = b1 / 40 and v2 = b1 mod 40 in
        match base_opt v1 v2 with
          Some b -> b <|| components buf i (n - i)
        | None -> parse_error "OID: invalid base"

  let to_writer = fun (Oid (v1, v2, vs)) ->
    let cons x = function [] -> [x] | xs -> x lor 0x80 :: xs in
    let rec component xs x =
      if x < 0x80 then cons x xs
      else component (cons (x land 0x7f) xs) (x lsr 7)
    and values = function
      | []    -> Writer.empty
      | v::vs -> Writer.(of_list (component [] v) <+> values vs) in
    Writer.(of_byte (v1 * 40 + v2) <+> values vs)

  let random () =
    Random.( base (int 3) (int 40) <|| replicate_l (int 10) random_int )
end

module Time = struct

  let pp_tz ppf = function
    | 0  -> pf ppf "Z"
    | tz -> pf ppf "%c%02d%02d"
      (if tz < 0 then '+' else '-')
      (abs tz / 3600) ((abs tz mod 3600) / 60)

  (* DER-times must be UTC-normalised. If TZ comes this way, a DER flag must too. *)

  let pp_utc_time ppf t =
    let ((y, m, d), ((hh, mm, ss), tz)) = Ptime.to_date_time ~tz_offset_s:0 t in
    pf ppf "%02d%02d%02d%02d%02d%02d%a" (y mod 100) m d hh mm ss pp_tz tz

  let pp_gen_time ppf t =
    let ((y, m, d), ((hh, mm, ss), tz)) =
      Ptime.to_date_time ~tz_offset_s:0 t in
    let pp_frac ppf t = match Ptime.(frac_s t |> Span.to_d_ps) with
      | (_, 0L) -> ()
      | (_, f)  ->
        let ps = Format.sprintf "%012Lu" f in
        let rec first_0 x =
          if x = 1 then 1
          else if String.get ps (x - 1) = '0' then first_0 (pred x)
          else x
        in
        let zero = first_0 12 in
        pf ppf ".%s" (String.sub ps 0 zero)
    in
    pf ppf "%04d%02d%02d%02d%02d%02d%a%a" y m d hh mm ss pp_frac t pp_tz tz

  let of_utc_time = Format.asprintf "%a" pp_utc_time
  and of_gen_time = Format.asprintf "%a" pp_gen_time

  let string_to_int s ~off ~len =
    let rec go acc idx =
      if idx - len = off then
        acc
      else
        let v =
          match String.get s idx with
          | '0' .. '9' as c -> Char.code c - 0x30
          | _ -> parse_error "Expected a decimal character at offset %u: %S" idx s
        in
        go (acc * 10 + v) (succ idx)
    in
    go 0 off

  let two_digits ?(from = 0) ~range ~ctx s off =
    if String.length s - off >= 2 then
      let n = string_to_int s ~off ~len:2 in
      if n >= from && n <= range then
        n
      else
        parse_error "%s %d (0 - %d) out of range" ctx n range
    else
      parse_error "expected DD, got %S"
        (String.sub s off (String.length s - off))

  let hh_mm s off =
    let h = two_digits ~range:23 ~ctx:"hours" s off
    and m = two_digits ~range:59 ~ctx:"minutes" s (off + 2)
    in
    h, m

  let hh_mm_ss s off =
    let h, m = hh_mm s off
    and s = two_digits ~range:60 ~ctx:"seconds" s (off + 4)
    in
    h, m, s

  let m_d s off =
    let m = two_digits ~from:1 ~range:12 ~ctx:"month" s off
    and d = two_digits ~from:1 ~range:31 ~ctx:"day" s (off + 2)
    in
    m, d

  let y2_m_d s off =
    let y = two_digits ~range:99 ~ctx:"year" s off
    and m, d = m_d s (off + 2)
    in
    let y = (if y >= 50 then 1900 else 2000) + y in
    y, m, d

  let year s off =
    if String.length s - off >= 4 then
      string_to_int s ~off ~len:4
    else
      parse_error "expected YYYY, got %S"
        (String.sub s off (String.length s - off))

  let y4_m_d s off =
    let y = year s off
    and m, d = m_d s (off + 4)
    in
    y, m, d

  let tz s off =
    let all_consumed n =
      if not (String.length s - off = n) then
        parse_error "trailing bytes after timezone"
    in
    if String.length s - off > 0 then
      match String.get s off with
      | 'Z' -> all_consumed 1; 0
      | '-' ->
        all_consumed 5;
        let h, m = hh_mm s (off + 1) in
        -1 * ((3600 * h) + (60 * m))
      | '+' ->
        all_consumed 5;
        let h, m = hh_mm s (off + 1) in
        (3600 * h) + (60 * m)
      | c ->
        parse_error "unknown timezone offset character %C %S %u" c s off
    else
      parse_error "missing timezone"

  let tz_char s off =
    match
      String.index_from_opt s off 'Z',
      String.index_from_opt s off '+',
      String.index_from_opt s off '-'
    with
    | None, None, None ->
      parse_error "couldn't find tz char in %S (from %d)" s off
    | Some a, None, None
    | None, Some a, None
    | None, None, Some a -> a
    | _ ->
      parse_error "multiple tz chars in %S (from %d)" s off

  let frac_char s off =
    match
      String.index_from_opt s off ',',
      String.index_from_opt s off '.'
    with
    | None, None -> Int.max_int
    | Some a, None
    | None, Some a -> a
    | _ ->
      parse_error "multiple fractional chars in %S (from %d)" s off

  let utc_time_of_string strict s =
    let date = y2_m_d s 0 in
    let tz_start = tz_char s 6 in
    let time =
      if tz_start = 10 then
        if strict then
          parse_error "UTCTime: missing seconds"
        else
          let h, m = hh_mm s 6 in
          h, m, 0
      else if tz_start = 12 then
        hh_mm_ss s 6
      else
        parse_error "UTCTime: tz start not at 10 or 12 %S" s
    in
    if strict && String.get s tz_start <> 'Z' then
      parse_error "UTCTime: tz must be Z";
    let tz = tz s tz_start in
    match Ptime.of_date_time (date, (time, tz)) with
    | Some p -> p
    | None -> parse_error "UTCTime: out of range %S" s

  let gen_time_of_string strict s =
    let date = y4_m_d s 0 in
    let tz_start = try tz_char s 8 with Parse_error _ -> String.length s in
    let frac_char = frac_char s 8 in
    let time_end = Int.min tz_start frac_char in
    let time =
      if time_end = 10 then
        if strict then
          parse_error "GeneralizedTime: minutes and seconds must be provided"
        else
          let hh = two_digits ~range:23 ~ctx:"hours" s 8 in
          hh, 0, 0
      else if time_end = 12 then
        if strict then
          parse_error "GeneralizedTime: seconds must be provided"
        else
          let hh, mm = hh_mm s 8 in
          hh, mm, 0
      else if time_end = 14 then
        hh_mm_ss s 8
      else
        parse_error "GeneralizedTime: bad time end %u: %S" time_end s
    in
    let ps =
      if frac_char < Int.max_int then begin
        let frac_start = frac_char + 1 in
        if tz_start > frac_start + 12 then
          parse_error "GeneralizedTime: more than 12 digits for fraction";
        if tz_start <= frac_start then
          parse_error "GeneralizedTime: fraction character after time zone";
        let ps = String.sub s frac_start (tz_start - frac_start) in
        if strict && String.get ps (String.length ps - 1) = '0' then
          parse_error "GeneralizedTime: fractions have a trailing 0";
        let ps =
          let l = String.length ps in
          if l < 12 then ps ^ String.make (12 - l) '0' else ps
        in
        match Int64.of_string_opt ps with
        | Some ps -> ps
        | None ->
          parse_error "GeneralizedTime: fractions %S not an integer" ps
      end else
        0L
    in
    if strict && (String.length s = tz_start || String.get s tz_start <> 'Z') then
      parse_error "GeneralizedTime: tz must be Z";
    let tz = if tz_start = String.length s then 0 else tz s tz_start in
    match Ptime.of_date_time (date, (time, tz)) with
    | None -> parse_error "GeneralizedTime: out of range: %S" s
    | Some p ->
      match Ptime.(Span.v (0, ps) |> add_span p) with
      | None -> parse_error "GeneralizedTime: unable to add fractions %S" s
      | Some p -> p

  let date y m d = Ptime.of_date (y, m, d) |> Option.get

  let r_date ~start ~fin =
    let dd, dps = match Ptime.(diff fin start |> Span.to_d_ps) with
      | (dd, 0L)  -> Random.(int dd, int64 86_400_000_000_000_000L)
      | (dd, dps) -> Random.(int (dd + 1), int64 dps) in
    Ptime.(Span.(v Random.(int (dd + 1), int64 dps)) |> add_span start) |> Option.get

  let utc_random () =
    Ptime.truncate ~frac_s:0 @@
      r_date ~start:(date 1950 1 1) ~fin:(date 2049 12 31)

  let gen_random () =
    Ptime.truncate ~frac_s:12 @@
      r_date ~start:(date 0000 1 1) ~fin:(date 9999 12 31)
end
