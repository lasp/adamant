--------------------------------------------------------------------------------
-- Double_Buffer_Store Tests Body
--------------------------------------------------------------------------------

with Basic_Types; use Basic_Types;
with Basic_Assertions; use Basic_Assertions;
with Crc_16;
with Double_Buffer_Store_Prover;
with Double_Buffer_Store_Prover_Copy;
with Double_Buffer_Store_Prover_Record;
with Interfaces; use Interfaces;
with Packed_U32;
with Packed_U32.Assertion; use Packed_U32.Assertion;
with Smart_Assert;
with Sys_Time;
with Sys_Time.Assertion; use Sys_Time.Assertion;
with Time_Store;
with Time_Store_Copy;
with Time_Store_Record;

package body Double_Buffer_Store_Tests.Implementation is

   -------------------------------------------------------------------------
   -- Stores under test. The buffers stand in for persistent memory and the
   -- instances for the bookkeeping a component would keep.
   -------------------------------------------------------------------------

   package Layout renames Double_Buffer_Store_Prover;
   use Layout.Store;
   subtype Copy is Double_Buffer_Store_Prover_Copy.T;
   use type Double_Buffer_Store_Prover_Copy.T;
   Memory : aliased Double_Buffer_Store_Prover_Record.Volatile_T;
   Store : Layout.Store.Instance;

   -- A second buffer and instance, for the two instance test:
   Other_Memory : aliased Double_Buffer_Store_Prover_Record.Volatile_T;
   Other_Store : Layout.Store.Instance;

   -- A second store over a larger record, Sys_Time.T:
   Time_Memory : aliased Time_Store_Record.Volatile_T;
   Time_Instance : Time_Store.Store.Instance;

   -------------------------------------------------------------------------
   -- Assertion packages:
   -------------------------------------------------------------------------

   package Restore_Status_Assert is new Smart_Assert.Basic (Restore_Status, Restore_Status'Image);

   -------------------------------------------------------------------------
   -- Test helpers:
   -------------------------------------------------------------------------

   -- Save times, in increasing order:
   Time_1 : constant Sys_Time.T := (Seconds => 1_234, Subseconds => 5_678);
   Time_2 : constant Sys_Time.T := (Seconds => 1_234, Subseconds => 5_679);
   Time_3 : constant Sys_Time.T := (Seconds => 1_235, Subseconds => 0);
   Time_4 : constant Sys_Time.T := (Seconds => 2_000, Subseconds => 0);
   Zero_Time : constant Sys_Time.T := (Seconds => 0, Subseconds => 0);

   -- Copy contents that are not a valid store:
   Garbage : constant Copy := (Crc => [16#DE#, 16#AD#], Save_Time => (Seconds => 16#BEEF#, Subseconds => 7), Data => (Value => 16#0BAD_F00D#));
   Zeros : constant Copy := (Crc => [0, 0], Save_Time => Zero_Time, Data => (Value => 0));
   Ones : constant Copy := (Crc => [16#FF#, 16#FF#], Save_Time => (Seconds => 16#FFFF_FFFF#, Subseconds => Sys_Time.Subseconds_Type'Last), Data => (Value => 16#FFFF_FFFF#));

   -- The CRC the store writes: the CRC-16 over the serialized save time followed by
   -- the serialized data.
   function Expected_Crc (Value : in Unsigned_32; Save_Time : in Sys_Time.T) return Crc_16.Crc_16_Type is
      (Crc_16.Compute_Crc_16 (Sys_Time.Serialization.To_Byte_Array (Save_Time) & Packed_U32.Serialization.To_Byte_Array ((Value => Value))));

   -- The contents a save of Value at Save_Time writes, for loading copies and for
   -- emulating interrupted saves:
   function Encode (Value : in Unsigned_32; Save_Time : in Sys_Time.T) return Copy is
      (Crc => Expected_Crc (Value, Save_Time), Save_Time => Save_Time, Data => (Value => Value));

   -- Read a copy out of memory for inspection. The result is not volatile, so it can
   -- be compared and passed to assertions.
   function Copy_A return Copy is
      Contents : constant Copy := Memory.Copy_A;
   begin
      return Contents;
   end Copy_A;

   function Copy_B return Copy is
      Contents : constant Copy := Memory.Copy_B;
   begin
      return Contents;
   end Copy_B;

   function Other_Copy_A return Copy is
      Contents : constant Copy := Other_Memory.Copy_A;
   begin
      return Contents;
   end Other_Copy_A;

   function Other_Copy_B return Copy is
      Contents : constant Copy := Other_Memory.Copy_B;
   begin
      return Contents;
   end Other_Copy_B;

   -- Check that Init of the main store returns the expected status and value:
   procedure Check_Init (Expected_Status : in Restore_Status; Expected_Value : in Unsigned_32) is
      Value : Packed_U32.T;
      Status : Restore_Status;
   begin
      Store.Init (Layout.To_Buffer_Access (Memory'Access), Value, Status);
      Restore_Status_Assert.Eq (Status, Expected_Status);
      Packed_U32_Assert.Eq (Value, (Value => Expected_Value));
   end Check_Init;

   -- Check that Restore of the main store returns the expected status and value:
   procedure Check_Restore (Expected_Status : in Restore_Status; Expected_Value : in Unsigned_32) is
      Value : Packed_U32.T;
      Status : Restore_Status;
   begin
      Store.Restore (Value, Status);
      Restore_Status_Assert.Eq (Status, Expected_Status);
      Packed_U32_Assert.Eq (Value, (Value => Expected_Value));
   end Check_Restore;

   -- Check that a copy holds exactly the contents a save would write:
   procedure Check_Copy (Contents : in Copy; Value : in Unsigned_32; Save_Time : in Sys_Time.T) is
   begin
      Sys_Time_Assert.Eq (Contents.Save_Time, Save_Time);
      Packed_U32_Assert.Eq (Contents.Data, (Value => Value));
      Byte_Array_Assert.Eq (Contents.Crc, Expected_Crc (Value, Save_Time));
   end Check_Copy;

   -- Check that a copy holds a save that Init has invalidated: the save time and data
   -- are intact and the CRC is the complement of the one the save wrote.
   procedure Check_Invalidated (Contents : in Copy; Value : in Unsigned_32; Save_Time : in Sys_Time.T) is
      Crc : constant Crc_16.Crc_16_Type := Expected_Crc (Value, Save_Time);
   begin
      Sys_Time_Assert.Eq (Contents.Save_Time, Save_Time);
      Packed_U32_Assert.Eq (Contents.Data, (Value => Value));
      Byte_Array_Assert.Eq (Contents.Crc, [not Crc (0), not Crc (1)]);
   end Check_Invalidated;

   -------------------------------------------------------------------------
   -- Fixtures:
   -------------------------------------------------------------------------

   overriding procedure Set_Up_Test (Self : in out Instance) is
      Ignore : Instance renames Self;
   begin
      -- Every test starts with copies holding no valid save:
      Memory.Copy_A := Garbage;
      Memory.Copy_B := Garbage;
      Other_Memory.Copy_A := Garbage;
      Other_Memory.Copy_B := Garbage;
      Time_Memory.Copy_A := (Crc => [16#DE#, 16#AD#], Save_Time => Garbage.Save_Time, Data => Garbage.Save_Time);
      Time_Memory.Copy_B := (Crc => [16#DE#, 16#AD#], Save_Time => Garbage.Save_Time, Data => Garbage.Save_Time);
   end Set_Up_Test;

   overriding procedure Tear_Down_Test (Self : in out Instance) is
   begin
      null;
   end Tear_Down_Test;

   -------------------------------------------------------------------------
   -- Tests:
   -------------------------------------------------------------------------

   overriding procedure Test_No_Valid_Copy_On_First_Boot (Self : in out Instance) is
      Ignore : Instance renames Self;
   begin
      -- Garbage in both copies:
      Check_Init (No_Valid_Copy, 0);
      Check_Restore (No_Valid_Copy, 0);
      Boolean_Assert.Eq (Copy_A = Garbage, True);
      Boolean_Assert.Eq (Copy_B = Garbage, True);

      -- All zeros in both copies is also not a valid store, since the CRC of zeroed
      -- contents is not zero:
      Memory.Copy_A := Zeros;
      Memory.Copy_B := Zeros;
      Check_Restore (No_Valid_Copy, 0);
      Check_Init (No_Valid_Copy, 0);

      -- All ones, the erased state of many nonvolatile memories, is not valid either:
      Memory.Copy_A := Ones;
      Memory.Copy_B := Ones;
      Check_Restore (No_Valid_Copy, 0);
      Check_Init (No_Valid_Copy, 0);
      Boolean_Assert.Eq (Copy_A = Ones, True);
      Boolean_Assert.Eq (Copy_B = Ones, True);

      -- The first save goes to copy A and leaves copy B alone:
      Store.Save ((Value => 1), Time_1);
      Check_Copy (Copy_A, 1, Time_1);
      Boolean_Assert.Eq (Copy_B = Ones, True);
      Check_Restore (Restored, 1);
   end Test_No_Valid_Copy_On_First_Boot;

   overriding procedure Test_Save_Alternates (Self : in out Instance) is
      Ignore : Instance renames Self;
   begin
      Check_Init (No_Valid_Copy, 0);

      -- First save goes to copy A:
      Store.Save ((Value => 1), Time_1);
      Check_Copy (Copy_A, 1, Time_1);
      Boolean_Assert.Eq (Copy_B = Garbage, True);
      Check_Restore (Restored, 1);

      -- Second save goes to copy B. Copy A is left intact.
      Store.Save ((Value => 2), Time_2);
      Check_Copy (Copy_A, 1, Time_1);
      Check_Copy (Copy_B, 2, Time_2);
      Check_Restore (Restored, 2);

      -- Third save goes back to copy A:
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 2, Time_2);
      Check_Restore (Restored, 3);

      -- Fourth save goes to copy B:
      Store.Save ((Value => 16#1234_5678#), Time_4);
      Check_Copy (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 16#1234_5678#, Time_4);
      Check_Restore (Restored, 16#1234_5678#);

      -- A reboot finds the newest save in copy B and invalidates A. The next save
      -- rewrites A.
      Check_Init (Restored, 16#1234_5678#);
      Check_Invalidated (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 16#1234_5678#, Time_4);
      Store.Save ((Value => 5), Time_4);
      Check_Copy (Copy_A, 5, Time_4);
      Check_Copy (Copy_B, 16#1234_5678#, Time_4);
   end Test_Save_Alternates;

   overriding procedure Test_Init_Picks_Newest_And_Invalidates_Other (Self : in out Instance) is
      Ignore : Instance renames Self;
   begin
      -- Bind the store first, on copies holding nothing valid, so that Restore can be
      -- checked before each Init below:
      Check_Init (No_Valid_Copy, 0);

      -- Both valid, B newer. Restore returns B and touches nothing. Init returns B,
      -- complements A's CRC and leaves the rest of A, and the next save rewrites A.
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Encode (2, Time_2);
      Check_Restore (Restored, 2);
      Check_Copy (Copy_A, 1, Time_1);
      Check_Copy (Copy_B, 2, Time_2);
      Check_Init (Restored, 2);
      Check_Invalidated (Copy_A, 1, Time_1);
      Check_Copy (Copy_B, 2, Time_2);
      Check_Restore (Restored, 2);
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 2, Time_2);

      -- Both valid, A newer:
      Memory.Copy_A := Encode (2, Time_2);
      Memory.Copy_B := Encode (1, Time_1);
      Check_Restore (Restored, 2);
      Check_Init (Restored, 2);
      Check_Copy (Copy_A, 2, Time_2);
      Check_Invalidated (Copy_B, 1, Time_1);
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 2, Time_2);
      Check_Copy (Copy_B, 3, Time_3);

      -- Equal save times fall back to copy A:
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Encode (2, Time_1);
      Check_Restore (Restored, 1);
      Check_Init (Restored, 1);
      Check_Copy (Copy_A, 1, Time_1);
      Check_Invalidated (Copy_B, 2, Time_1);

      -- A copy saved at time zero is invalidated like any other, since the CRC and not
      -- the save time is what changes:
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Encode (2, Zero_Time);
      Check_Init (Restored, 1);
      Check_Invalidated (Copy_B, 2, Zero_Time);
      Check_Restore (Restored, 1);

      -- Only B valid, even though A carries a later time. A's CRC is complemented and
      -- the rest of it is left alone.
      Memory.Copy_A := Garbage;
      Memory.Copy_B := Encode (2, Time_1);
      Check_Restore (Restored, 2);
      Check_Init (Restored, 2);
      Byte_Array_Assert.Eq (Copy_A.Crc, [not Garbage.Crc (0), not Garbage.Crc (1)]);
      Sys_Time_Assert.Eq (Copy_A.Save_Time, Garbage.Save_Time);
      Packed_U32_Assert.Eq (Copy_A.Data, Garbage.Data);
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 2, Time_1);

      -- Only A valid:
      Memory.Copy_A := Encode (1, Time_4);
      Memory.Copy_B := Garbage;
      Check_Restore (Restored, 1);
      Check_Init (Restored, 1);
      Check_Copy (Copy_A, 1, Time_4);
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 1, Time_4);
      Check_Copy (Copy_B, 3, Time_3);
   end Test_Init_Picks_Newest_And_Invalidates_Other;

   overriding procedure Test_Interrupted_Save (Self : in out Instance) is
      Ignore : Instance renames Self;
      Next : constant Copy := Encode (2, Time_2);
   begin
      -- Start from a store holding one save in copy A. The next save goes to copy B
      -- and the reboot can land at each point of that save.
      Memory.Copy_A := Encode (1, Time_1);

      -- Reboot after the save time and data reach copy B but before its CRC. Copy B is
      -- not valid and Init returns copy A.
      Memory.Copy_B.Save_Time := Next.Save_Time;
      Memory.Copy_B.Data := Next.Data;
      Check_Init (Restored, 1);
      Check_Restore (Restored, 1);

      -- Reboot after the CRC reaches copy B. Both are valid and the later save time
      -- wins.
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Next;
      Check_Restore (Restored, 2);
      Check_Init (Restored, 2);
      Check_Invalidated (Copy_A, 1, Time_1);

      -- Reboot during the very first save, before its CRC. Nothing is valid.
      Memory.Copy_A := Garbage;
      Memory.Copy_B := Garbage;
      Memory.Copy_A.Save_Time := Next.Save_Time;
      Memory.Copy_A.Data := Next.Data;
      Check_Restore (No_Valid_Copy, 0);
      Check_Init (No_Valid_Copy, 0);
   end Test_Interrupted_Save;

   overriding procedure Test_Corrupt_Copy (Self : in out Instance) is
      Ignore : Instance renames Self;
   begin
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Encode (2, Time_2);
      Check_Init (Restored, 2);
      Check_Copy (Copy_B, 2, Time_2);

      -- Flip a data bit in the newest copy. Copy A was invalidated by Init, so nothing
      -- is valid.
      Memory.Copy_B.Data := (Value => 2 xor 16#0000_0100#);
      Check_Restore (No_Valid_Copy, 0);

      -- Repair copy A's CRC and the restore falls back to it:
      Memory.Copy_A := Encode (1, Time_1);
      Check_Restore (Restored, 1);

      -- Flip a CRC bit in copy A too. Nothing is valid, and after Init the next save
      -- starts over in copy A.
      Memory.Copy_A.Crc := [Copy_A.Crc (0) xor 16#10#, Copy_A.Crc (1)];
      Check_Restore (No_Valid_Copy, 0);
      Check_Init (No_Valid_Copy, 0);
      Store.Save ((Value => 3), Time_3);
      Check_Copy (Copy_A, 3, Time_3);
      Check_Restore (Restored, 3);

      -- A flipped save time bit invalidates a copy as well:
      Memory.Copy_A.Save_Time := (Seconds => Time_3.Seconds xor 16#8000_0000#, Subseconds => Time_3.Subseconds);
      Check_Restore (No_Valid_Copy, 0);
   end Test_Corrupt_Copy;

   overriding procedure Test_Two_Instances (Self : in out Instance) is
      Ignore : Instance renames Self;
      Ignore_Value : Packed_U32.T;
      Value : Packed_U32.T;
      Status : Restore_Status;
   begin
      -- The main store restores from B and so targets A. The other store starts fresh
      -- and targets A too, then each alternates over its own buffer.
      Memory.Copy_A := Encode (1, Time_1);
      Memory.Copy_B := Encode (2, Time_2);
      Check_Init (Restored, 2);
      Other_Store.Init (Layout.To_Buffer_Access (Other_Memory'Access), Ignore_Value, Status);
      Restore_Status_Assert.Eq (Status, No_Valid_Copy);

      Store.Save ((Value => 3), Time_3);
      Other_Store.Save ((Value => 10), Time_3);
      Other_Store.Save ((Value => 11), Time_4);
      Store.Save ((Value => 4), Time_4);

      Check_Copy (Copy_A, 3, Time_3);
      Check_Copy (Copy_B, 4, Time_4);
      Check_Copy (Other_Copy_A, 10, Time_3);
      Check_Copy (Other_Copy_B, 11, Time_4);
      Check_Restore (Restored, 4);
      Other_Store.Restore (Value, Status);
      Restore_Status_Assert.Eq (Status, Restored);
      Packed_U32_Assert.Eq (Value, (Value => 11));
   end Test_Two_Instances;

   overriding procedure Test_Larger_Record (Self : in out Instance) is
      Ignore : Instance renames Self;
      package Time_Status_Assert is new Smart_Assert.Basic (Time_Store.Store.Restore_Status, Time_Store.Store.Restore_Status'Image);
      Stored : constant Sys_Time.T := (Seconds => 16#A5A5_5A5A#, Subseconds => 16#0F0F#);
      Value : Sys_Time.T;
      Status : Time_Store.Store.Restore_Status;
   begin
      -- Nothing valid at first, and the zero value comes back:
      Time_Instance.Init (Time_Store.To_Buffer_Access (Time_Memory'Access), Value, Status);
      Time_Status_Assert.Eq (Status, Time_Store.Store.No_Valid_Copy);
      Sys_Time_Assert.Eq (Value, Zero_Time);

      -- Save and Restore round trip every field:
      Time_Instance.Save (Stored, Time_1);
      Time_Instance.Restore (Value, Status);
      Time_Status_Assert.Eq (Status, Time_Store.Store.Restored);
      Sys_Time_Assert.Eq (Value, Stored);

      -- The CRC covers every data byte, and flipping one bit invalidates the copy:
      declare
         Contents : constant Time_Store_Copy.T := Time_Memory.Copy_A;
      begin
         Byte_Array_Assert.Eq (Contents.Crc, Crc_16.Compute_Crc_16 (Sys_Time.Serialization.To_Byte_Array (Time_1) & Sys_Time.Serialization.To_Byte_Array (Stored)));
         Sys_Time_Assert.Eq (Contents.Data, Stored);
      end;
      Time_Memory.Copy_A.Data := (Seconds => Stored.Seconds, Subseconds => Stored.Subseconds xor 1);
      Time_Instance.Restore (Value, Status);
      Time_Status_Assert.Eq (Status, Time_Store.Store.No_Valid_Copy);

      -- Two saves later, Init picks the newer copy A and invalidates copy B, whose
      -- save time and data stay in place:
      Time_Instance.Save (Stored, Time_2);
      Time_Instance.Save (Zero_Time, Time_3);
      Time_Instance.Init (Time_Store.To_Buffer_Access (Time_Memory'Access), Value, Status);
      Time_Status_Assert.Eq (Status, Time_Store.Store.Restored);
      Sys_Time_Assert.Eq (Value, Zero_Time);
      declare
         Contents_B : constant Time_Store_Copy.T := Time_Memory.Copy_B;
      begin
         Sys_Time_Assert.Eq (Contents_B.Data, Stored);
      end;

      -- A save then lands in copy B, and with copy A corrupted a reboot restores from
      -- copy B alone:
      Time_Instance.Save (Stored, Time_4);
      Time_Memory.Copy_A.Data := (Seconds => 0, Subseconds => 1);
      Time_Instance.Init (Time_Store.To_Buffer_Access (Time_Memory'Access), Value, Status);
      Time_Status_Assert.Eq (Status, Time_Store.Store.Restored);
      Sys_Time_Assert.Eq (Value, Stored);
   end Test_Larger_Record;

   overriding procedure Test_Stored_Layout (Self : in out Instance) is
      Ignore : Instance renames Self;
      Time_Bytes : constant Byte_Array := Sys_Time.Serialization.To_Byte_Array (Time_2);
      Data_Bytes : constant Byte_Array := Packed_U32.Serialization.To_Byte_Array ((Value => 16#1234_5678#));
      Saved : constant Copy := Encode (16#1234_5678#, Time_2);
      Other : constant Copy := Encode (16#9ABC_DEF0#, Time_3);
   begin
      -- A copy is its CRC, then its save time, then its data, and nothing else:
      Natural_Assert.Eq (Double_Buffer_Store_Prover_Copy.Size_In_Bytes, Saved.Crc'Length + Time_Bytes'Length + Data_Bytes'Length);
      Byte_Array_Assert.Eq (Double_Buffer_Store_Prover_Copy.Serialization.To_Byte_Array (Saved), Saved.Crc & Time_Bytes & Data_Bytes);

      -- The buffer is copy A followed by copy B, and nothing else:
      Natural_Assert.Eq (Double_Buffer_Store_Prover_Record.Size_In_Bytes, 2 * Double_Buffer_Store_Prover_Copy.Size_In_Bytes);
      Byte_Array_Assert.Eq (
         Double_Buffer_Store_Prover_Record.Serialization.To_Byte_Array ((Copy_A => Saved, Copy_B => Other)),
         Double_Buffer_Store_Prover_Copy.Serialization.To_Byte_Array (Saved) & Double_Buffer_Store_Prover_Copy.Serialization.To_Byte_Array (Other)
      );

      -- The store writes that layout: a save of the same value at the same time leaves
      -- copy A holding exactly those bytes.
      Check_Init (No_Valid_Copy, 0);
      Store.Save ((Value => 16#1234_5678#), Time_2);
      Byte_Array_Assert.Eq (Double_Buffer_Store_Prover_Copy.Serialization.To_Byte_Array (Copy_A), Saved.Crc & Time_Bytes & Data_Bytes);
   end Test_Stored_Layout;

end Double_Buffer_Store_Tests.Implementation;
