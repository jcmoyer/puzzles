package body Advent.Z3.Thick.Matrices is

   function "*" (Mat : Matrix; Vec : Vectors.Vector) return Vectors.Vector is
      Result : Vectors.Vector (Mat.Rows);
   begin
      Result.Ctx := Mat.Ctx;
      for I in 1 .. Mat.Rows loop
         Result (I) := Vectors.Dot (Row (Mat, I), Vec);
      end loop;
      return Result;
   end "*";

   function Row (Mat : Matrix; I : Positive) return Vectors.Vector is
      Result : Vectors.Vector (Mat.Cols);
   begin
      Result.Ctx := Mat.Ctx;
      for J in 1 .. Mat.Cols loop
         Result.Elements (J) := Mat.Elements (I, J);
      end loop;
      return Result;
   end Row;

   function Col (Mat : Matrix; J : Positive) return Vectors.Vector is
      Result : Vectors.Vector (Mat.Rows);
   begin
      Result.Ctx := Mat.Ctx;
      for I in 1 .. Mat.Rows loop
         Result.Elements (I) := Mat.Elements (I, J);
      end loop;
      return Result;
   end Col;

   function Zeroes (Ctx : aliased in out Context; Rows, Cols : Positive) return Matrix is
      Result : Matrix (Rows, Cols);
   begin
      Result.Ctx := Ctx'Unchecked_Access;
      for I in 1 .. Rows loop
         for J in 1 .. Cols loop
            --  TODO: support bvs
            Result.Elements (I, J) := Ctx.Int (0);
         end loop;
      end loop;
      return Result;
   end Zeroes;

end Advent.Z3.Thick.Matrices;
