### normalized

```
let interv_map (ab) (cd) f =
  let a, b = (ab) in
  let c, d = (cd) in
  let ab_dff = (b -. a) in
  let cd_dff = (d -. c) in
  let s = (f -. a) in
  ((s *. cd_dff) /. ab_dff) +. c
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
let ar =
  [| -2.4; 2.1; 4.0; 5.6 |]
let () =
  let sr = srl2 ar in
  Printf.printf " ('%s')\n%!" sr;
;;
```

```
 ('-2.4:5.6:0:0.5625:0.8:1')
```

