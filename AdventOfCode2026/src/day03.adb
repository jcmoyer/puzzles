with Advent.IO;                  use Advent.IO;
with Advent.Integer_Vector_Math; use Advent.Integer_Vector_Math;
with Ada.Command_Line;
with Ada.Containers.Vectors;
with Ada.Containers.Hashed_Sets;
with Ada.Containers;
with Ada.Containers.Generic_Array_Sort;

procedure Day03 is
   package Vec2_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Vec2);

   subtype Vec2_Vector is Vec2_Vectors.Vector;

   package Vec2_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Vec2,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   subtype Vec2_Set is Vec2_Sets.Set;

   type Vec2_Array is array (Positive range <>) of Vec2;

   subtype Tree_Square is Vec2_Array (1 .. 4);

   function Hash (S : Tree_Square) return Ada.Containers.Hash_Type is
      use type Ada.Containers.Hash_Type;
      Result : Ada.Containers.Hash_Type := 0;
   begin
      for V of S loop
         Result := Result xor Hash (V);
      end loop;
      return Result;
   end Hash;

   package Tree_Square_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Tree_Square,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   subtype Tree_Square_Set is Tree_Square_Sets.Set;

   procedure Sort is new
     Ada.Containers.Generic_Array_Sort
       (Index_Type   => Positive,
        Element_Type => Vec2,
        Array_Type   => Vec2_Array,
        "<"          => Lexicographic_Less);

   function Count_Squares
     (Trees : Vec2_Vector; Tree_Set : Vec2_Set; Allow_Rotation : Boolean) return Natural
   is
      function Find_Corners (From, To : Vec2; Square : out Tree_Square) return Boolean is
         Pos : Vec2 := From;
         Dir : Vec2 := To - From;
      begin
         if not (Allow_Rotation or else Is_Axis_Aligned (Dir)) then
            return False;
         end if;
         for K in 1 .. 4 loop
            if not Tree_Set.Contains (Pos) then
               return False;
            end if;
            Square (K) := Pos;
            Pos := Pos + Dir;
            Dir := Rotate_CW_90 (Dir);
         end loop;
         return True;
      end Find_Corners;

      Square      : Tree_Square;
      All_Squares : Tree_Square_Set;
   begin
      for I in Trees.First_Index .. Trees.Last_Index loop
         for J in I + 1 .. Trees.Last_Index loop
            if Find_Corners (Trees (I), Trees (J), Square) then
               Sort (Square);
               All_Squares.Include (Square);
            end if;
         end loop;
      end loop;
      return Natural (All_Squares.Length);
   end Count_Squares;

   Map      : constant Char_Matrix := Read_Tilemap (Ada.Command_Line.Argument (1));
   Trees    : Vec2_Vector;
   Tree_Set : Vec2_Set;

begin
   for I in 1 .. Rows (Map) loop
      for J in 1 .. Cols (Map) loop
         if Map (I, J) = '#' then
            Trees.Append (Vec2'(I, J));
            Tree_Set.Include (Vec2'(I, J));
         end if;
      end loop;
   end loop;

   Solution (Count_Squares (Trees, Tree_Set, Allow_Rotation => False));
   Solution (Count_Squares (Trees, Tree_Set, Allow_Rotation => True));
end Day03;
