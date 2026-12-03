with Advent.Integer_Vector_Math; use Advent.Integer_Vector_Math;
with Advent.Testing;             use Advent.Testing;

procedure Test_Vector_Math is
   V : Vec2 := (1, 0);
begin
   V := Rotate_CW_90 (V);
   Assert (V = (0, -1));
   V := Rotate_CW_90 (V);
   Assert (V = (-1, 0));
   V := Rotate_CW_90 (V);
   Assert (V = (0, 1));
   V := Rotate_CW_90 (V);
   Assert (V = (1, 0));

   V := Rotate_CCW_90 (V);
   Assert (V = (0, 1));
   V := Rotate_CCW_90 (V);
   Assert (V = (-1, 0));
   V := Rotate_CCW_90 (V);
   Assert (V = (0, -1));
   V := Rotate_CCW_90 (V);
   Assert (V = (1, 0));

   Assert (Is_Axis_Aligned ((1, 0)));
   Assert (Is_Axis_Aligned ((0, 1)));
   Assert (Is_Axis_Aligned ((-1, 0)));
   Assert (Is_Axis_Aligned ((0, -1)));
   Assert (not Is_Axis_Aligned ((1, -1)));
   Assert (not Is_Axis_Aligned ((5, 3)));
end Test_Vector_Math;
