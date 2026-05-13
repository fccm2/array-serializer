### interval extraction

```
let interv_xtrt ar =
  let f_min = ref max_float in
  let f_max = ref min_float in
  Array.iter (fun fv ->
    if fv < !f_min
    then f_min := fv;
    if fv > !f_max
    then f_max := fv;
  ) ar;
  (!f_min, !f_max)
;;
let ar =
  [| -2.4; 2.1; 4.0; 5.6 |]
let () =
  Printf.printf " ['" ;
  Array.iteri (fun i ai -> Printf.printf " .%d|%g," i ai) ar ;
  Printf.printf " ']\n%!" ;
  let v_min, v_max = interv_xtrt ar in
  Printf.printf " ('%g', '%g')\n%!" v_min v_max;
;;
```

```
$ \ocaml ntrv.ml
 [' .0|-2.4, .1|2.1, .2|4, .3|5.6, ']
 ('-2.4', '5.6')
```

