package body Advent.Vector_Math is

   function To_Vector (Dir : Direction) return Vec2 is
   begin
      --!format off
      return
        (case Dir is
           when North      => (-1,  0),
           when North_East => (-1,  1),
           when East       => ( 0,  1),
           when South_East => ( 1,  1),
           when South      => ( 1,  0),
           when South_West => ( 1, -1),
           when West       => ( 0, -1),
           when North_West => (-1, -1));
      --!format on
   end To_Vector;

end Advent.Vector_Math;
