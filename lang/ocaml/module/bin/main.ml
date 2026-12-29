open Shapes
module CircleUtil = Shape_util.Make (Circle)
module RectangleUtil = Shape_util.Make (Rectangle)

let () =
  CircleUtil.print_area 2.0;
  RectangleUtil.print_area (5.0, 8.0);
  Shape_util.print_area_m (module Circle) 2.0;
  Shape_util.print_area_m (module Rectangle) (5.0, 8.0)
