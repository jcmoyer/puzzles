with Advent.Z3.Thick.Vectors;

package Advent.Z3.Thick.Matrices is

   package Vectors renames Advent.Z3.Thick.Vectors;

   subtype Element_Type is Ast;

   type Array_Type is array (Positive range <>, Positive range <>) of aliased Ast;

   type Matrix (Rows, Cols : Positive) is record
      Ctx      : Context_Ptr;
      Elements : Array_Type (1 .. Rows, 1 .. Cols);
   end record;

   --  Extracts a row of the matrix as a vector.
   function Row (Mat : Matrix; I : Positive) return Vectors.Vector;

   --  Extracts a column of the matrix as a vector.
   function Col (Mat : Matrix; J : Positive) return Vectors.Vector;

   --  Performs post-multiplication.
   function "*" (Mat : Matrix; Vec : Vectors.Vector) return Vectors.Vector
   with Pre => Mat.Cols = Vec.Count, Post => "*"'Result.Count = Mat.Rows;

   function Zeroes (Ctx : aliased in out Context; Rows, Cols : Positive) return Matrix;

end Advent.Z3.Thick.Matrices;
