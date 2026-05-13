### serialize

```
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
let () =
  let sr = srl ar in
  Printf.printf " ('%s')\n%!" sr;
;;
```

```
$ \ocaml srl.ml
 ('-2.4:5.6:-2.4:2.1:4:5.6')
```

