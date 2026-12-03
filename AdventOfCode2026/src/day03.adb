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

   package Vec2_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Vec2,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   type Vec2_Array is array (Positive range <>) of Vec2;

   subtype Tree_Rect is Vec2_Array (1 .. 4);

   function Hash (R : Tree_Rect) return Ada.Containers.Hash_Type is
      use type Ada.Containers.Hash_Type;
      Result : Ada.Containers.Hash_Type := 0;
   begin
      for V of R loop
         Result := Result xor Hash (V);
      end loop;
      return Result;
   end Hash;

   package Tree_Rect_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Tree_Rect,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   function Lexicographic_Less (A, B : Vec2) return Boolean is
   begin
      if A (X) /= B (X) then
         return A (X) < B (X);
      else
         return A (Y) < B (Y);
      end if;
   end Lexicographic_Less;

   procedure Sort is new
     Ada.Containers.Generic_Array_Sort
       (Index_Type   => Positive,
        Element_Type => Vec2,
        Array_Type   => Vec2_Array,
        "<"          => Lexicographic_Less);

   function Rotate_Right (V : Vec2) return Vec2
   is (Vec2'(V (Y), -V (X)));

   function Is_Straight (V : Vec2) return Boolean
   is ((V (X) = 0 and then V (Y) /= 0) or else (V (Y) = 0 and then V (X) /= 0));

   function Count_Rects
     (Trees : Vec2_Vectors.Vector; Tree_Set : Vec2_Sets.Set; Allow_Rotation : Boolean)
      return Natural
   is
      Considered      : Tree_Rect;
      Considered_Sets : Tree_Rect_Sets.Set;
      Result          : Natural := 0;

      function Find_Corners (From, To : Vec2) return Boolean is
         Pos : Vec2 := From;
         Ref : Vec2 := To - From;
      begin
         if not (Allow_Rotation or else Is_Straight (Ref)) then
            return False;
         end if;
         for K in 1 .. 4 loop
            if not Tree_Set.Contains (Pos + Ref) then
               return False;
            end if;
            Pos := Pos + Ref;
            Considered (K) := Pos;
            Ref := Rotate_Right (Ref);
         end loop;
         return True;
      end Find_Corners;
   begin
      for I in Trees.First_Index .. Trees.Last_Index loop
         for J in I + 1 .. Trees.Last_Index loop
            if Find_Corners (Trees (I), Trees (J)) then
               Sort (Considered);
               if not Considered_Sets.Contains (Considered) then
                  Considered_Sets.Include (Considered);
                  Result := Result + 1;
               end if;
            end if;
         end loop;
      end loop;
      return Result;
   end Count_Rects;

   Map      : constant Char_Matrix := Read_Tilemap (Ada.Command_Line.Argument (1));
   Trees    : Vec2_Vectors.Vector;
   Tree_Set : Vec2_Sets.Set;

begin
   for I in 1 .. Rows (Map) loop
      for J in 1 .. Cols (Map) loop
         if Map (I, J) = '#' then
            Trees.Append (Vec2'(I, J));
            Tree_Set.Include (Vec2'(I, J));
         end if;
      end loop;
   end loop;

   Solution (Count_Rects (Trees, Tree_Set, Allow_Rotation => False));
   Solution (Count_Rects (Trees, Tree_Set, Allow_Rotation => True));
end Day03;
