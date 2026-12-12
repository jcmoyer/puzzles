with Ada.Containers;

package body Advent.Intervals is
   ----------------------------------------------------------------------------
   --  Interval
   ----------------------------------------------------------------------------

   function "=" (A, B : Interval) return Boolean
   is (A.Min = B.Min and then A.Max = B.Max);

   function Image (R : Interval) return String
   is (R.Min'Image & ".." & R.Max'Image);

   function Singleton (Value : Element_Type) return Interval
   is (Min => Value, Max => Value);

   function First (R : Interval) return Element_Type
   is (R.Min);
   function Last (R : Interval) return Element_Type
   is (R.Max);
   function Length (R : Interval) return Element_Type
   is (R.Max - R.Min + 1);

   function Contains (R : Interval; Val : Element_Type) return Boolean
   is (Val in First (R) .. Last (R));

   function Contains (R, Enclosed : Interval) return Boolean
   is (Contains (R, Enclosed.Min) and then Contains (R, Enclosed.Max));

   function Overlaps (A, B : Interval) return Boolean
   is (Contains (A, First (B))
       or else Contains (A, Last (B))
       or else Contains (B, First (A))
       or else Contains (B, Last (A)));

   function Adjacent (A, B : Interval) return Boolean
   is (A.Max + 1 = B.Min or else B.Max + 1 = A.Min);

   function Merge (A, B : Interval) return Interval
   is (Min => Element_Type'Min (A.Min, B.Min), Max => Element_Type'Max (A.Max, B.Max));

   function Intersect (A, B : Interval) return Interval is
   begin
      if Overlaps (A, B) then
         return (Min => Element_Type'Max (A.Min, B.Min), Max => Element_Type'Min (A.Max, B.Max));
      else
         return Empty_Interval;
      end if;
   end Intersect;

   ----------------------------------------------------------------------------
   --  Multi_Interval
   ----------------------------------------------------------------------------

   procedure Clear (M : in out Multi_Interval) is
   begin
      M.Children.Clear;
   end Clear;

   function Copy (M : Multi_Interval) return Multi_Interval is
   begin
      return N : Multi_Interval do
         N.Children := M.Children.Copy;
      end return;
   end Copy;

   procedure Reduce (M : in out Multi_Interval) is
      use type Ada.Containers.Count_Type;

      function Less_By_Min (A, B : Interval) return Boolean
      is (A.Min < B.Min);

      package Interval_Sorting is new Interval_Vectors.Generic_Sorting ("<" => Less_By_Min);

      I            : Integer;
      Current      : Interval;
      New_Interval : Multi_Interval;
   begin
      Interval_Sorting.Sort (M.Children);

      --  often new length will be 0 or 1 less
      New_Interval.Children.Reserve_Capacity (M.Children.Capacity);

      Current := M.Children.First_Element;
      I := M.Children.First_Index + 1;
      while I <= M.Children.Last_Index loop
         if Overlaps (Current, M.Children (I)) or else Adjacent (Current, M.Children (I)) then
            Current := Merge (Current, M.Children (I));
         else
            New_Interval.Children.Append (Current);
            Current := M.Children (I);
         end if;
         I := I + 1;
      end loop;
      New_Interval.Children.Append (Current);
      M := New_Interval;
   end Reduce;

   procedure Insert (M : in out Multi_Interval; R : Interval) is
   begin
      M.Children.Append (R);
      Reduce (M);
   end Insert;

   procedure Insert (M : in out Multi_Interval; R : Multi_Interval) is
   begin
      for C of R.Children loop
         M.Children.Append (C);
      end loop;
      Reduce (M);
   end Insert;

   procedure Delete_Impl
     (M                : in out Multi_Interval;
      R                : Interval;
      Deleted          : out Multi_Interval;
      Preserve_Deleted : Boolean)
   is
      I : Integer := M.Children.First_Index;
   begin
      while I <= M.Children.Last_Index loop
         if Contains (R, M.Children (I)) then
            --  Child is entirely contained within R; swap-remove and look for
            --  others since R might have been larger than this interval.
            if Preserve_Deleted then
               Insert (Deleted, M.Children (I));
            end if;
            M.Children.Swap (I, M.Children.Last_Index);
            M.Children.Delete_Last;
         elsif Contains (M.Children (I), R) then
            --  The deletion is entirely contained within this Interval, so we
            --  have to split it in two. One of the new intervals may be zero
            --  sized. Since we perform reduction on insert, there's no way any
            --  other interval could be affected, so we can safely return after
            --  performing the split.
            declare
               Left  : constant Interval := (Min => M.Children (I).Min, Max => First (R) - 1);
               Right : constant Interval := (Min => Last (R) + 1, Max => M.Children (I).Max);
            begin
               if Preserve_Deleted then
                  Insert (Deleted, R);
               end if;
               M.Children.Swap (I, M.Children.Last_Index);
               M.Children.Delete_Last;
               if Length (Left) > 0 then
                  M.Children.Append (Left);
               end if;
               if Length (Right) > 0 then
                  M.Children.Append (Right);
               end if;
            end;
            return;
         elsif Overlaps (R, M.Children (I)) then
            --  R chops off one side of the interval.
            if Preserve_Deleted then
               Insert (Deleted, Intersect (R, M.Children (I)));
            end if;
            if Contains (R, M.Children (I).Min) then
               --  Left side
               M.Children.Replace_Element (I, (Min => R.Max + 1, Max => M.Children (I).Max));
            else
               --  Right side
               M.Children.Replace_Element (I, (Min => M.Children (I).Min, Max => R.Min - 1));
            end if;
            I := I + 1;
         else
            --  These intervals do not touch.
            I := I + 1;
         end if;
      end loop;
   end Delete_Impl;

   procedure Delete (M : in out Multi_Interval; R : Interval) is
      Unused : Multi_Interval;
   begin
      Delete_Impl (M, R, Unused, Preserve_Deleted => False);
   end Delete;

   procedure Delete (M : in out Multi_Interval; R : Interval; Deleted : out Multi_Interval) is
      I : Integer := M.Children.First_Index;
   begin
      Delete_Impl (M, R, Deleted, Preserve_Deleted => True);
   end Delete;

   procedure Translate (M : in out Multi_Interval; Amount : Element_Type) is
   begin
      for C of M.Children loop
         C.Min := C.Min + Amount;
         C.Max := C.Max + Amount;
      end loop;
   end Translate;

   procedure Translate (M : in out Multi_Interval; Span : Interval; Amount : Element_Type) is
      I : Integer := M.Children.First_Index;

      --  Deleting from M while mutating it is pretty complicated, so we'll
      --  just use a temporary Multi_Interval
      New_Children : Multi_Interval;
      Deleted      : Multi_Interval;
   begin
      while I <= M.Children.Last_Index loop
         if Overlaps (Span, M.Children (I)) then
            declare
               Translate_Part : Interval := Intersect (Span, M.Children (I));
            begin
               Delete (M, Translate_Part, Deleted);
               Translate_Part.Min := Translate_Part.Min + Amount;
               Translate_Part.Max := Translate_Part.Max + Amount;
               Insert (New_Children, Translate_Part);
            end;
         else
            I := I + 1;
         end if;
      end loop;
      Insert (M, New_Children);
   end Translate;

   procedure Negate (M : in out Multi_Interval) is
   begin
      for C of M.Children loop
         --  important to do this assignment all at once since the
         --  fields depend on each other
         C := Interval'(Min => -C.Max, Max => -C.Min);
      end loop;
   end Negate;

   function First (M : Multi_Interval) return Element_Type is
      Result : Element_Type := Element_Type'Last;
   begin
      for Child of M.Children loop
         Result := Element_Type'Min (Result, Child.Min);
      end loop;
      return Result;
   end First;

   function Contains (M : Multi_Interval; Value : Element_Type) return Boolean is
   begin
      for Child of M.Children loop
         if Contains (Child, Value) then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   function Count (M : Multi_Interval) return Element_Type is
      Result : Element_Type := 0;
   begin
      for Child of M.Children loop
         Result := Result + Length (Child);
      end loop;
      return Result;
   end Count;

   function First_Index (M : Multi_Interval) return Positive
   is (M.Children.First_Index);
   function Last_Index (M : Multi_Interval) return Natural
   is (Natural (M.Children.Last_Index));
   function Element (M : Multi_Interval; I : Positive) return Interval
   is (M.Children.Element (I));

end Advent.Intervals;
