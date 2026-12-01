with Advent.Containers.String_Vectors;
with Advent.Containers.Integer_Vectors;
with Advent.IO;
with Ada.Command_Line;
with Ada.Containers.Hashed_Maps;
with Ada.Containers;

procedure Day01 is
   function Hash (Key : Integer) return Ada.Containers.Hash_Type is
      use Ada.Containers;
   begin
      return Hash_Type (Key) * 73_856_093;
   end Hash;

   package Integer_Maps is new
     Ada.Containers.Hashed_Maps
       (Key_Type        => Integer,
        Element_Type    => Integer,
        Equivalent_Keys => "=",
        "="             => "=",
        Hash            => Hash);

   procedure Increment (Key : Integer; Value : in out Integer) is
      pragma Unreferenced (Key);
   begin
      Value := Value + 1;
   end Increment;

   Lines : constant Advent.Containers.String_Vectors.Vector :=
     Advent.IO.Read_All_Lines (Ada.Command_Line.Argument (1));

   Frequencies : Integer_Maps.Map;
   Cursor      : Integer_Maps.Cursor;
   Inserted    : Boolean;

   Integers : Advent.Containers.Integer_Vectors.Vector;

   function Less_By_Frequency (A, B : Integer) return Boolean is
   begin
      return Frequencies.Element (A) < Frequencies.Element (B);
   end Less_By_Frequency;

   package Frequency_Sorting is new
     Advent.Containers.Integer_Vectors.Generic_Sorting ("<" => Less_By_Frequency);

begin
   Frequencies.Reserve_Capacity (Lines.Length);
   for Line of Lines loop
      Frequencies.Insert (Integer'Value (Line), 0, Cursor, Inserted);
      Integer_Maps.Update_Element (Frequencies, Cursor, Increment'Access);
   end loop;

   Integers.Reserve_Capacity (Frequencies.Length);
   for C in Frequencies.Iterate loop
      Integers.Append (Integer_Maps.Key (C));
   end loop;
   Frequency_Sorting.Sort (Integers);

   Advent.IO.Solution
     (Integers (Integers.Last_Index)
      * Integers (Integers.Last_Index - 1)
      * Integers (Integers.Last_Index - 2));
   Advent.IO.Solution
     (Integers (Integers.First_Index)
      * Integers (Integers.First_Index + 1)
      * Integers (Integers.First_Index + 2));
end Day01;
