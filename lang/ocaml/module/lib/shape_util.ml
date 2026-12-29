(* functor *)

module Make (S : Shape.S) = struct
  let print_area shape = Printf.printf "%f\n" (S.area shape)
end

(* 1st class module *)
let print_area_m (type a) (module S : Shape.S with type t = a) (shape : a) =
  Printf.printf "%f\n" (S.area shape)
