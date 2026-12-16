with Ada.Unchecked_Deallocation;

package body Advent.Containers.Flat_Hash_Sets is

   subtype Hash_Type is Ada.Containers.Hash_Type;
   use type Hash_Type;

   overriding
   procedure Initialize (Obj : in out Set) is
   begin
      null;
   end Initialize;

   overriding
   procedure Adjust (Obj : in out Set) is
      Xs   : constant Element_Array_Ptr := new Element_Array (0 .. Obj.Capacity - 1);
      Live : constant Liveness_Array_Ptr := new Liveness_Array (0 .. Obj.Capacity - 1);
   begin
      --  no rehash required for copy
      Xs.all := Obj.Xs.all;
      Live.all := Obj.Live.all;
      Obj.Xs := Xs;
      Obj.Live := Live;
   end Adjust;

   overriding
   procedure Finalize (Obj : in out Set) is
      procedure Free is new Ada.Unchecked_Deallocation (Element_Array, Element_Array_Ptr);
      procedure Free is new Ada.Unchecked_Deallocation (Liveness_Array, Liveness_Array_Ptr);
   begin
      Free (Obj.Xs);
      Free (Obj.Live);
      Obj.Capacity := 0;
      Obj.Length := 0;
   end Finalize;

   type Probe_Result is (Key_Equal, Empty_Slot, Max_Occupancy);

   function Probe
     (Xs    : Element_Array_Ptr;
      Live  : Liveness_Array_Ptr;
      Val   : Element_Type;
      Start : Natural;
      Found : out Natural) return Probe_Result
   is
      Cap : constant Natural := Xs'Length;

      I : Natural := Start;
   begin
      if not Live (I) then
         Found := I;
         return Empty_Slot;
      elsif Xs (I) = Val then
         Found := I;
         return Key_Equal;
      end if;

      I := (I + 1) rem Cap;
      while I /= Start loop
         if not Live (I) then
            Found := I;
            return Empty_Slot;
         elsif Xs (I) = Val then
            Found := I;
            return Key_Equal;
         end if;
         I := (I + 1) rem Cap;
      end loop;

      return Max_Occupancy;
   end Probe;

   function Length (Container : Set) return Natural
   is (Container.Length);

   procedure Resize_For_Capacity (Container : in out Set; New_Capacity : Natural) is
      procedure Free is new Ada.Unchecked_Deallocation (Element_Array, Element_Array_Ptr);
      procedure Free is new Ada.Unchecked_Deallocation (Liveness_Array, Liveness_Array_Ptr);

      New_Xs   : Element_Array_Ptr := null;
      New_Live : Liveness_Array_Ptr := null;

      H : Natural;
      D : Natural;
      P : Probe_Result;
   begin
      pragma Assert (New_Capacity >= Container.Length);

      New_Xs := new Element_Array (0 .. New_Capacity - 1);
      New_Live := new Liveness_Array (0 .. New_Capacity - 1);
      New_Live.all := (others => False);

      for I in 0 .. Container.Capacity - 1 loop
         if Container.Live (I) then
            H := Natural (Hash (Container.Xs (I)) rem Hash_Type (New_Capacity));
            P := Probe (New_Xs, New_Live, Container.Xs (I), H, D);
            pragma Assert (P = Empty_Slot);
            New_Xs (D) := Container.Xs (I);
            New_Live (D) := True;
         end if;
      end loop;

      Free (Container.Xs);
      Free (Container.Live);
      Container.Xs := New_Xs;
      Container.Live := New_Live;
      Container.Capacity := New_Capacity;
   end Resize_For_Capacity;

   procedure Ensure_Capacity_For_Length (Container : in out Set; Length : Natural) is
      Default_Capacity : constant Natural := 64;
   begin
      --  TODO configurable load factor?
      if Length > Natural (Float (Container.Capacity) * 0.80) then
         Resize_For_Capacity (Container, Natural'Max (Default_Capacity, 2 * Length));
      end if;
   end Ensure_Capacity_For_Length;

   procedure Include (Container : in out Set; Value : Element_Type) is
      H : Natural;
      D : Natural;
      P : Probe_Result;
   begin
      --  Assume value is not already in set.
      Ensure_Capacity_For_Length (Container, Container.Length + 1);

      H := Natural (Hash (Value) rem Hash_Type (Container.Capacity));
      P := Probe (Container.Xs, Container.Live, Value, H, D);
      if P = Empty_Slot then
         Container.Xs (D) := Value;
         Container.Live (D) := True;
         Container.Length := Container.Length + 1;
      end if;
   end Include;

   procedure Clear (Container : in out Set) is
   begin
      if Container.Capacity = 0 then
         return;
      end if;
      Container.Live.all := (others => False);
      Container.Length := 0;
   end Clear;

   procedure Union (Target : in out Set; Source : Set) is
   begin
      for I in Source.Xs'Range loop
         if Source.Live (I) then
            Include (Target, Source.Xs (I));
         end if;
      end loop;
   end Union;

   function Contains (Container : Set; Value : Element_Type) return Boolean is
      H : Natural;
      D : Natural;
      P : Probe_Result;
   begin
      if Container.Capacity = 0 then
         return False;
      end if;
      H := Natural (Hash (Value) rem Hash_Type (Container.Capacity));
      P := Probe (Container.Xs, Container.Live, Value, H, D);
      return P = Key_Equal;
   end Contains;

   --  Iterators

   function Has_Element (Position : Cursor) return Boolean is
   begin
      return Position.Index in 0 .. Position.Container.Capacity - 1;
   end Has_Element;

   function Iterate (Container : Set) return Set_Iterator_Interfaces.Forward_Iterator'Class is
   begin
      return Iterator'(Container => Container'Unrestricted_Access);
   end Iterate;

   function Constant_Reference
     (Container : aliased Set; Position : Cursor) return Constant_Reference_Type is
   begin
      return Constant_Reference_Type'(Element => Container.Xs (Position.Index)'Access);
   end Constant_Reference;

   overriding
   function First (Object : Iterator) return Cursor is
   begin
      for I in 0 .. Object.Container.Capacity - 1 loop
         if Object.Container.Live (I) then
            return (Cursor'(Object.Container, I));
         end if;
      end loop;
      return (Cursor'(Object.Container, Object.Container.Capacity));
   end First;

   overriding
   function Next (Object : Iterator; Position : Cursor) return Cursor is
   begin
      for I in Position.Index + 1 .. Position.Container.Capacity - 1 loop
         if Position.Container.Live (I) then
            return Cursor'(Container => Position.Container, Index => I);
         end if;
      end loop;
      return Cursor'(Container => Position.Container, Index => Position.Container.Capacity);
   end Next;

end Advent.Containers.Flat_Hash_Sets;
