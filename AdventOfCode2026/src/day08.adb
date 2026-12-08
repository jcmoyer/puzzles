with Advent.IO;             use Advent.IO;
with Advent.Strings;        use Advent.Strings;
with Advent.Containers.String_Vectors;
with Ada.Command_Line;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.Fixed;     use Ada.Strings.Fixed;

procedure Day08 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   function Triangle (N : Long_Long_Integer) return Long_Long_Integer
   is (N * (N + 1) / 2);

   function Get_Chunk_Index (Length, Chunk : Long_Long_Integer) return Long_Long_Integer
   is (1 + Length + Triangle (Chunk));

   function Chunk_Contains (Length, Chunk, I : Long_Long_Integer) return Boolean
   is (I >= Get_Chunk_Index (Length, Chunk) and then I < Get_Chunk_Index (Length, Chunk + 1));

   function Find_Chunk_Start (Length, I : Long_Long_Integer) return Long_Long_Integer is
      C : Long_Long_Integer := 0;
   begin
      while not Chunk_Contains (Length, C, I) loop
         C := C + 1;
      end loop;
      return C;
   end Find_Chunk_Start;

   function Get_Password (Seed : String; Start, Length : Long_Long_Integer) return String is
      function Get_Char (I : Long_Long_Integer) return Character is
         C : Long_Long_Integer;
      begin
         if I in Long_Long_Integer (Seed'First) .. Long_Long_Integer (Seed'Last) then
            return Seed (Positive (I));
         end if;
         C := Find_Chunk_Start (Seed'Length, I);
         return Get_Char (1 + (2 * C) - (I - Get_Chunk_Index (Seed'Length, C)));
      end Get_Char;

      Result : String (1 .. Positive (Length));
   begin
      for I in Start .. Start + Length - 1 loop
         Result (Positive (I - Start + 1)) := Get_Char (I);
      end loop;
      return Result;
   end Get_Password;

   Lines       : constant String_Vector := Read_All_Lines (Ada.Command_Line.Argument (1));
   Seed        : Unbounded_String;
   Pass_Start  : Long_Long_Integer;
   Pass_Length : Long_Long_Integer;
begin
   for Line of Lines loop
      if Starts_With (Line, "Seed: ") then
         Seed := To_Unbounded_String (Line (2 + Index (Line, ":") .. Line'Last));
      elsif Starts_With (Line, "Password start: ") then
         Pass_Start := Long_Long_Integer'Value (Line (2 + Index (Line, ":") .. Line'Last));
      elsif Starts_With (Line, "Password length: ") then
         Pass_Length := Long_Long_Integer'Value (Line (2 + Index (Line, ":") .. Line'Last));
      end if;
   end loop;

   Solution (Get_Password (To_String (Seed), Pass_Start, Pass_Length));
   Solution (Get_Password (To_String (Seed), Pass_Start + 100000000000000, Pass_Length));
end Day08;
