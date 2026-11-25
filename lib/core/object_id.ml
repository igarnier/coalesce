let is_valid s =
  (String.length s = 40 || String.length s = 64) && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s
