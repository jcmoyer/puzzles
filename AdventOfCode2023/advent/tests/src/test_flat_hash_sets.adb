with Advent.Containers.Flat_Hash_Sets;
with Advent.Testing; use Advent.Testing;
with Ada.Containers; use Ada.Containers;

procedure Test_Flat_Hash_Sets is

   function Hash (N : Natural) return Ada.Containers.Hash_Type
   is (Ada.Containers.Hash_Type (N) * 73_856_093);

   package Natural_Sets is new
     Advent.Containers.Flat_Hash_Sets (Natural, "=" => "=", Hash => Hash);

   A, B, C : Natural_Sets.Set;

begin

   Assert (not A.Contains (123));
   A.Include (1);
   Assert (A.Contains (1));
   A.Include (2);
   A.Include (3);
   Assert (A.Contains (2));
   Assert (A.Contains (3));

   B.Include (4);
   B.Include (5);
   B.Include (6);
   Assert (B.Length = 3);

   A.Union (B);
   Assert (A.Length = 6);
   Assert (for all I in 1 .. 6 => A.Contains (I));

   for V of A loop
      C.Include (V);
   end loop;

   Assert (for all I in 1 .. 6 => C.Contains (I));

   A.Clear;
   Assert (A.Length = 0);
   Assert (for all I in 1 .. 3 => not A.Contains (I));

end Test_Flat_Hash_Sets;
