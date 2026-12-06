let () =
  let module Matrix = Owl.Dense.Matrix.D in
  let left = Matrix.of_array [| 1.; 2.; 3.; 4. |] 2 2 in
  let right = Matrix.of_array [| 5.; 6.; 7.; 8. |] 2 2 in
  let product = Matrix.dot left right |> Matrix.to_array in
  if product <> [| 19.; 22.; 43.; 50. |] then failwith "unexpected BLAS result";
  let inverse = Owl.Linalg.D.inv left |> Matrix.to_array in
  Array.iter2
    (fun actual expected ->
       if (not (Float.is_finite actual)) || Float.abs (actual -. expected) > 1e-12
       then failwith "unexpected LAPACKE result")
    inverse
    [| -2.; 1.; 1.5; -0.5 |];
  print_endline "Owl native BLAS and LAPACKE OK"
;;
