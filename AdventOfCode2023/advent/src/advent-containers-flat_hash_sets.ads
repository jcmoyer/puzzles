with Ada.Containers;
with Ada.Finalization;
with Ada.Iterator_Interfaces;

--  Implements a linear probing hash set with contiguous
--  storage.

generic
   type Element_Type is private;

   with function Hash (A : Element_Type) return Ada.Containers.Hash_Type;
   with function "=" (A, B : Element_Type) return Boolean;

package Advent.Containers.Flat_Hash_Sets
is

   pragma Pure;

   type Set is tagged private
   with
     Constant_Indexing => Constant_Reference,
     Default_Iterator  => Iterate,
     Iterator_Element  => Element_Type;

   procedure Include (Container : in out Set; Value : Element_Type)
   with Post => Contains (Container, Value);

   procedure Clear (Container : in out Set)
   with Post => Container.Length = 0;

   function Contains (Container : Set; Value : Element_Type) return Boolean;

   function Length (Container : Set) return Natural;

   procedure Union (Target : in out Set; Source : Set);

   --  Iterators

   type Cursor is private;

   function Has_Element (Position : Cursor) return Boolean;

   type Constant_Reference_Type (Element : not null access constant Element_Type) is
     limited private
   with Implicit_Dereference => Element;

   function Constant_Reference
     (Container : aliased Set; Position : Cursor) return Constant_Reference_Type;

   package Set_Iterator_Interfaces is new Ada.Iterator_Interfaces (Cursor, Has_Element);

   function Iterate (Container : Set) return Set_Iterator_Interfaces.Forward_Iterator'Class;

private

   type Element_Array is array (Natural range <>) of aliased Element_Type;
   type Element_Array_Ptr is access all Element_Array;

   type Liveness_Array is array (Natural range <>) of Boolean;
   type Liveness_Array_Ptr is access all Liveness_Array;

   type Set is new Ada.Finalization.Controlled with record
      Xs       : Element_Array_Ptr := null;
      Live     : Liveness_Array_Ptr := null;
      Capacity : Natural := 0;
      Length   : Natural := 0;
   end record;

   type Set_Ptr is access all Set;

   type Cursor is record
      Container : Set_Ptr;
      Index     : Natural;
   end record;

   type Constant_Reference_Type (Element : not null access constant Element_Type) is null record;

   type Iterator is new Set_Iterator_Interfaces.Forward_Iterator with record
      Container : Set_Ptr;
   end record;

   overriding
   function First (Object : Iterator) return Cursor;
   overriding
   function Next (Object : Iterator; Position : Cursor) return Cursor;

   overriding
   procedure Initialize (Obj : in out Set);
   overriding
   procedure Adjust (Obj : in out Set);
   overriding
   procedure Finalize (Obj : in out Set);

end Advent.Containers.Flat_Hash_Sets;
