package Advent.Z3.Thick.Vectors is

   ----------------------------------------------------------------------------
   --  Vectors
   --
   --  Vectors are arrays of Z3 ast nodes overloaded to work like vectors from
   --  linear algebra.
   --
   --  This is not to be confused with `Z3_ast_vector`, which provides
   --  resizable arrays of constants without linear algebra functionality.
   --

   subtype Element_Type is Ast;

   type Reference_Type (Data : not null access Ast) is null record
   with Implicit_Dereference => Data;

   type Vector (Count : Natural) is tagged record
      Ctx      : Context_Ptr;
      Elements : ast_array (1 .. Count);
   end record
   with Variable_Indexing => Reference, Constant_Indexing => Element;

   ----------------------------------------------------------------------------
   --  Constructors
   --

   --  Returns a Vector of named constants.
   --
   --  For example, if `Name` is "a" and `Count` is 3, this will return a
   --  vector containing the constants `a1`, `a2`, and `a3`. These constants
   --  may then be constrained by the caller.
   function Consts (Ctx : aliased in out Context; Name : String; Count : Natural) return Vector;

   --  Like Consts, but the elements will have sort Real.
   function Real_Consts
     (Ctx : aliased in out Context; Name : String; Count : Natural) return Vector;

   --  Returns a Vector whose values are all 0 with sort [TODO: only int]
   function Zeroes (Ctx : aliased in out Context; Count : Natural) return Vector;

   ----------------------------------------------------------------------------
   --  Accessors
   --
   function Element (Vec : Vector; Index : Positive) return Element_Type;
   function Reference (Vec : aliased in out Vector; Index : Positive) return Reference_Type;

   ----------------------------------------------------------------------------
   --  Reductions
   --

   --  Returns the Ast representing A1 + A2 + ... + An
   function Sum (Vec : Vector) return Ast;

   --  Returns the Ast representing A1 * A2 * ... * An
   function Product (Vec : Vector) return Ast;

   --  Returns the Ast representing A1B1 + A2B2 + ... + AnBn
   function Dot (A, B : Vector) return Ast
   with Pre => A.Count = B.Count;

   ----------------------------------------------------------------------------
   --  Operators
   --
   function "+" (A, B : Vector) return Vector
   with Pre => A.Count = B.Count;

   function "-" (A, B : Vector) return Vector
   with Pre => A.Count = B.Count;

   function "*" (A : Vector; B : Ast) return Vector;
   function "*" (A : Ast; B : Vector) return Vector;

   function "/" (A : Vector; B : Ast) return Vector;

   --  TODO: do we want to return vector of bool or an ast representing AND over that vector?
   function "=" (A, B : Vector) return Ast
   with Pre => A.Count = B.Count;

   function ">" (A, B : Vector) return Ast
   with Pre => A.Count = B.Count;

   function ">=" (A, B : Vector) return Ast
   with Pre => A.Count = B.Count;

private

   pragma Inline (Reference);
   pragma Inline (Element);

end Advent.Z3.Thick.Vectors;
