let interv_map (ab) (cd) f =
  let a, b = (ab) in
  let c, d = (cd) in
  let ab_dff = (b -. a) in
  let cd_dff = (d -. c) in
  let s = (f -. a) in
  ((s *. cd_dff) /. ab_dff) +. c

let split_on c s =
  let n = String.length s in
  let rec aux d acc prv =
    if d >= n then let sub = String.sub s prv (d-prv) in List.rev(sub::acc) else
    match String.get s d with
    | dc when dc = c -> let sub = String.sub s prv (d-prv) in aux (d+1) (sub::acc) (d+1)
    | _ -> aux (d+1) (acc) prv
  in
  aux 0 [] 0

(** serialize ascii *)
let srl ar =
  let f_min = ref max_float in
  let f_max = ref min_float in
  Array.iter (fun fv ->
    if fv < !f_min
    then f_min := fv;
    if fv > !f_max
    then f_max := fv;
  ) ar;
  let head = Printf.sprintf "%g:%g" !f_min !f_max in
  let map =
    Array.map (fun fv ->
      Printf.sprintf ":%.2g" fv
    ) ar
  in
  let srl = String.concat "" (Array.to_list map) in
  head ^ srl
;;
(*
 ('-2.4:5.6:-2.4:2.1:4:5.6')
*)

let rng s =
  let spt = split_on ':' s in
  match spt with
  | f1::f2::_ -> let f = (fun sp -> float_of_string (Printf.sprintf "%.2g" (float_of_string sp))) in (f f1, f f2)
  | _ -> failwith "rng"

(*
  let s = "-2.4:5.6:-2.4:2.1:4:5.6" in
*)
let urd s =
  let spt = split_on ':' s in
  match spt with
  | _::_::spt -> Array.map (fun sp -> float_of_string (Printf.sprintf "%.2g" (float_of_string sp))) (Array.of_list spt)
  | _ -> failwith "urd"

(** serialize on one octet *)
let srl1 ar =
  let f_min = ref max_float in
  let f_max = ref min_float in
  Array.iter (fun fv ->
    if fv < !f_min
    then f_min := fv;
    if fv > !f_max
    then f_max := fv;
  ) ar;
  let head = Printf.sprintf "%g:%g:" !f_min !f_max in
  let map =
    Array.map (fun fv ->
      interv_map (!f_min, !f_max) (0.0, 1.0) fv
    ) ar
  in
  let map3 =
    Array.map (fun fv ->
      let dv = int_of_float (255. *. fv) in
      Printf.sprintf "%c" (char_of_int dv)
    ) map
  in
  let srl = String.concat "" (Array.to_list map3) in
  head ^ srl
;;
(*
  [| -2.4; 2.1; 4.0; 5.6 |]

 ('-2.4:5.6:\000\143\204\255')
*)

let rng2 s =
  let sp = split_on ':' s in
  let f1, f2 =
    match sp with
    | f1::f2::_::[] -> (f1, f2)
    | f1::f2::_ -> (f1, f2)
    | _ -> assert false
  in
  (float_of_string f1,
   float_of_string f2)

(** un-serialize, serialized on two octets *)
let urd2 s =
  let sp = split_on ':' s in
  let f1, f2, srl =
    match sp with
    | f1::f2::srl::[] -> (f1, f2, srl)
    | f1::f2::srl -> (f1, f2, String.concat ":" srl)
    | _ -> assert false
  in
  let v1 = float_of_string f1 in
  let v2 = float_of_string f2 in
  let n = String.length srl in
  if (n mod 2) = 1 then failwith "urd2:odd-size" else
  Array.init (n/2) (fun d ->
    let d = d*2 in
    let c0 = String.get srl d in
    let c1 = String.get srl (d+1) in
    let i0 = int_of_char c0 in
    let i1 = int_of_char c1 in
    let i2 = (i0 lsl 8) lor i1 in
    let fd = interv_map (0., 65535.) (v1, v2) (float_of_int i2) in
    float_of_string (Printf.sprintf "%.2g" fd)
  )
;;

let rng1 s =
  let sp = split_on ':' s in
  let f1, f2, srl =
    match sp with
    | f1::f2::srl::[] -> (f1, f2, srl)
    | f1::f2::srl -> (f1, f2, String.concat ":" srl)
    | _ -> assert false
  in
  (float_of_string f1,
   float_of_string f2)

(** un-serialize, serialized on one octet *)
let urd1 s =
  let sp = split_on ':' s in
  let f1, f2, srl =
    match sp with
    | f1::f2::srl::[] -> (f1, f2, srl)
    | f1::f2::srl -> (f1, f2, String.concat ":" srl)
    | _ -> assert false
  in
  let v1 = float_of_string f1 in
  let v2 = float_of_string f2 in
  let n = String.length srl in
  Array.init (n) (fun d ->
    let c0 = String.get srl d in
    let i0 = int_of_char c0 in
    let fd = interv_map (0., 255.) (v1, v2) (float_of_int i0) in
    float_of_string (Printf.sprintf "%.2g" fd)
  )
;;

(** serialize on two octets *)
let srl2 ar =
  let f_min = ref max_float in
  let f_max = ref min_float in
  Array.iter (fun fv ->
    if fv < !f_min
    then f_min := fv;
    if fv > !f_max
    then f_max := fv;
  ) ar;
  let head = Printf.sprintf "%g:%g:" !f_min !f_max in
  let map =
    Array.map (fun fv ->
      interv_map (!f_min, !f_max) (0.0, 1.0) fv
    ) ar
  in
  let map4 =
    Array.map (fun fv ->
      let dv = int_of_float (65535. *. fv) in
      let dv0 = (dv land 0xff) in
      let dv1 = ((dv lsr 8) land 0xff) in
      Printf.sprintf "%c%c"
       (char_of_int dv1)
       (char_of_int dv0)
    ) map
  in
  let srl = String.concat "" (Array.to_list map4) in
  head ^ srl
;;

type t = string
type t1 = string
type t2 = string

module Srl = struct
  let srl = srl
  let srl1 = srl1
  let srl2 = srl2
end

module Urd = struct
  let urd = urd
  let urd1 = urd1
  let urd2 = urd2
end

module Bck = struct
  let bck s = s
  let bck1 s = s
  let bck2 s = s
end

module Rvt = struct
  let t_o_str r = r
  let t1_o_str r = r
  let t2_o_str r = r
end

module Rng = struct
  let rng s = rng s
  let rng1 s = rng1 s
  let rng2 s = rng2 s
end

