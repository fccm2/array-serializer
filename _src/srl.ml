let interv_map (ab) (cd) f =
  let a, b = (ab) in
  let c, d = (cd) in
  let ab_dff = (b -. a) in
  let cd_dff = (d -. c) in
  let s = (f -. a) in
  ((s *. cd_dff) /. ab_dff) +. c
let srl4 ar =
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
let srl3 ar =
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
let srl2 ar =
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
      interv_map (!f_min, !f_max) (0.0, 1.0) fv
    ) ar
  in
  let map2 =
    Array.map (fun fv ->
      Printf.sprintf ":%g" fv
    ) map
  in
  let srl = String.concat "" (Array.to_list map2) in
  head ^ srl
;;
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
      Printf.sprintf ":%g" fv
    ) ar
  in
  let srl = String.concat "" (Array.to_list map) in
  head ^ srl
;;
let ar =
  [| -2.4; 2.1; 4.0; 5.6 |]
let m1 () =
  let sr = srl ar in
  Printf.printf " ('%s')\n%!" sr;
;;
let m2 () =
  let sr = srl2 ar in
  Printf.printf " ('%s')\n%!" sr;
;;
let m3 () =
  let sr = srl3 ar in
  Printf.printf " ('%s')\n%!" (String.escaped sr);
;;
let m4 () =
  let sr = srl4 ar in
  Printf.printf " ('%s')\n%!" (String.escaped sr);
;;
let () = m4 ()
