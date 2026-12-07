with Ada.Strings;
with Ada.Strings.Fixed;

package body Advent.Z3.Thick.Vectors is

   function "+" (A, B : Vector) return Vector is
      Result : Vector (A.Count);
   begin
      Result.Ctx := A.Ctx;
      for I in 1 .. A.Count loop
         Result (I) := A (I) + B (I);
      end loop;
      return Result;
   end "+";

   function "-" (A, B : Vector) return Vector is
      Result : Vector (A.Count);
   begin
      Result.Ctx := A.Ctx;
      for I in 1 .. A.Count loop
         Result (I) := A (I) - B (I);
      end loop;
      return Result;
   end "-";

   function "*" (A : Vector; B : Ast) return Vector is
      Result : Vector (A.Count);
   begin
      Result.Ctx := A.Ctx;
      for I in 1 .. A.Count loop
         Result (I) := A (I) * B;
      end loop;
      return Result;
   end "*";

   function "*" (A : Ast; B : Vector) return Vector
   is (B * A);

   function "=" (A, B : Vector) return Ast is
      Result : Ast := A (1) = B (1);
   begin
      for I in 2 .. A.Count loop
         Result := Result and (A (I) = B (I));
      end loop;
      return Result;
   end "=";

   function "/" (A : Vector; B : Ast) return Vector is
      Result : Vector (A.Count);
   begin
      Result.Ctx := A.Ctx;
      for I in 1 .. A.Count loop
         Result (I) := A (I) / B;
      end loop;
      return Result;
   end "/";

   function ">" (A, B : Vector) return Ast is
      Result : Ast := A (1) > B (1);
   begin
      for I in 2 .. A.Count loop
         Result := Result and (A (I) > B (I));
      end loop;
      return Result;
   end ">";

   function ">=" (A, B : Vector) return Ast is
      Result : Ast := A (1) >= B (1);
   begin
      for I in 2 .. A.Count loop
         Result := Result and (A (I) >= B (I));
      end loop;
      return Result;
   end ">=";

   function Dot (A, B : Vector) return Ast is
      --  we lift this out of loop so that we don't assume the sort
      Result : Ast := A (1) * B (1);
   begin
      for I in 2 .. A.Count loop
         Result := Result + A (I) * B (I);
      end loop;
      return Result;
   end Dot;

   function Consts (Ctx : aliased in out Context; Name : String; Count : Natural) return Vector is
      use Ada.Strings;
      use Ada.Strings.Fixed;

      Result : Vector (Count);

   begin
      Result.Ctx := Ctx'Unchecked_Access;

      for I in 1 .. Count loop
         Result.Elements (I) := Ctx.Int (Name & Trim (I'Image, Left));
      end loop;

      return Result;
   end Consts;

   function Real_Consts (Ctx : aliased in out Context; Name : String; Count : Natural) return Vector is
      use Ada.Strings;
      use Ada.Strings.Fixed;

      Result : Vector (Count);

   begin
      Result.Ctx := Ctx'Unchecked_Access;

      for I in 1 .. Count loop
         Result.Elements (I) := Ctx.Real (Name & Trim (I'Image, Left));
      end loop;

      return Result;
   end Real_Consts;

   function Sum (Vec : Vector) return Ast is
   begin
      return Add (Vec.Elements);
   end Sum;

   function Product (Vec : Vector) return Ast is
   begin
      return Mul (Vec.Elements);
   end Product;

   function Element (Vec : Vector; Index : Positive) return Element_Type
   is (Vec.Elements (Index));

   function Reference (Vec : aliased in out Vector; Index : Positive) return Reference_Type is
   begin
      return (Data => Vec.Elements (Index)'Access);
   end Reference;

   function Zeroes (Ctx : aliased in out Context; Count : Natural) return Vector is
      Result : Vector (Count);
   begin
      Result.Ctx := Ctx'Unchecked_Access;
      for I in 1 .. Count loop
         --  TODO: support bvs
         Result.Elements (I) := Ctx.Int (0);
      end loop;
      return Result;
   end Zeroes;

end Advent.Z3.Thick.Vectors;
