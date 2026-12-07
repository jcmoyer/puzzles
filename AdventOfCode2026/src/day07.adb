with Advent.IO;               use Advent.IO;
with Advent.Strings;          use Advent.Strings;
with Advent.Containers.String_Vectors;
with Advent.Z3;
with Advent.Z3.Thick;
with Advent.Z3.Thick.Vectors; use Advent.Z3.Thick.Vectors;
with Ada.Command_Line;
with Ada.Strings;             use Ada.Strings;
with Ada.Strings.Fixed;       use Ada.Strings.Fixed;

procedure Day07 is
   package Z3 renames Advent.Z3.Thick;
   use type Advent.Z3.Z3_lbool;

   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   Lines   : constant String_Vector := Read_All_Lines (Ada.Command_Line.Argument (1));
   Context : Z3.Context;
   Solver  : constant Z3.Solvers.Solver := Z3.Create_Solver (Context);

   procedure Parse_Is_From (Line : String) is
      --  HTGMGK is +122,+151 from BTNKD
      Parts   : constant String_Vector := Split_Any (Line, Delims => " ,");
      A, B, C : Vector (2);
   begin
      A := Real_Consts (Context, Parts (1), 2);
      B := Zeroes (Context, 2);
      B.Reference (1) := Z3.Int (Context, Integer'Value (Parts (3)));
      B.Reference (2) := Z3.Int (Context, Integer'Value (Parts (4)));
      C := Real_Consts (Context, Parts (6), 2);
      Solver.Assert (A = B + C);
   end Parse_Is_From;

   procedure Parse_Is_At (Line : String) is
      --  S is at 11266,15156
      Parts : constant String_Vector := Split_Any (Line, Delims => " ,");
      A, B  : Vector (2);
   begin
      A := Real_Consts (Context, Parts (1), 2);
      B := Zeroes (Context, 2);
      B.Reference (1) := Z3.Int (Context, Integer'Value (Parts (4)));
      B.Reference (2) := Z3.Int (Context, Integer'Value (Parts (5)));
      Solver.Assert (A = B);
   end Parse_Is_At;

   procedure Parse_Is_Between (Line : String) is
      --  WMPV is between PGDNWP and HNWMTF
      Parts   : constant String_Vector := Split_Any (Line, Delims => " ");
      A, B, C : Vector (2);
   begin
      A := Real_Consts (Context, Parts (1), 2);
      B := Real_Consts (Context, Parts (4), 2);
      C := Real_Consts (Context, Parts (6), 2);
      Solver.Assert (A = ((B + C) / Z3.Int (Context, 2)));
   end Parse_Is_Between;

   function To_Integer_Trim (M : Z3.Model; A : Z3.Ast) return String is
   begin
      return Trim (Z3.To_Integer (M.Eval (A))'Image, Left);
   end To_Integer_Trim;

   function Model_Vector_String (Name : String) return String is
      Model : constant Z3.Model := Solver.Get_Model;
      V     : constant Vector := Real_Consts (Context, Name, 2);
   begin
      return To_Integer_Trim (Model, V (1)) & ',' & To_Integer_Trim (Model, V (2));
   end Model_Vector_String;

begin
   for Line of Lines loop
      if Index (Line, "from") /= 0 then
         Parse_Is_From (Line);
      elsif Index (Line, "is at") /= 0 then
         Parse_Is_At (Line);
      elsif Index (Line, "is between") /= 0 then
         Parse_Is_Between (Line);
      end if;
   end loop;

   if Solver.Check = Advent.Z3.Z3_L_TRUE then
      Solution (Model_Vector_String ("SHOVEL"));
      Solution (Model_Vector_String ("X"));
   else
      Solution ("no solution");
   end if;
end Day07;
