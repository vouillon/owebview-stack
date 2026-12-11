let split_once s sep =
  let n = String.length s and m = String.length sep in
  let rec go i = if i + m > n then None
    else if String.sub s i m = sep then Some (String.sub s 0 i, String.sub s (i + m) (n - i - m))
    else go (i + 1) in
  go 0
