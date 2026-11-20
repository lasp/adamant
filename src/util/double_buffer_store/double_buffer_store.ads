with Crc_16;
with Double_Buffer_Store_Types; use Double_Buffer_Store_Types;
with Sys_Time;

-- A store for a record that must survive a reboot, such as counters kept in MRAM.
--
-- The store keeps two copies of the record in memory that persists across a reboot,
-- each with its save time and a CRC. Save writes the older copy, data first and CRC
-- last, so a reboot in the middle of a save leaves the other copy intact. Restore
-- returns the newest valid copy.
--
-- The two copies are one object of a packed type, which a double buffered model
-- generates together with an instantiation of this package. Declare an object of that
-- type over the persistent memory and hand an access to it to Init once at boot. That
-- memory must be uncached, or writes must otherwise reach it in program order, for
-- CRC last to protect a save.
generic
   -- Every bit pattern of T must be a valid value, as in a packed record of unsigned
   -- integers. The CRC is computed over an unchecked conversion of T, and GNATprove
   -- rejects the instantiation otherwise. GNATprove cannot check a generic instantiated
   -- as a library unit, so instantiate inside a package.
   type T is private;
   -- Both copies of the store as they sit in memory:
   type Buffer_T is limited private;
   type Buffer_Access is access all Buffer_T;
   -- Read one copy out of the buffer:
   with procedure Read_Copy (Buffer : in Buffer_T; Copy : in Copy_Type; Crc : out Crc_16.Crc_16_Type; Save_Time : out Sys_Time.T; Data : out T);
   -- Write the save time and data of one copy, leaving its CRC alone:
   with procedure Write_Payload (Buffer : in out Buffer_T; Copy : in Copy_Type; Save_Time : in Sys_Time.T; Data : in T);
   -- Write the CRC of one copy, leaving its save time and data alone:
   with procedure Write_Crc (Buffer : in out Buffer_T; Copy : in Copy_Type; Crc : in Crc_16.Crc_16_Type);
package Double_Buffer_Store with SPARK_Mode => On is

   -- The contracts and ghost code below are for GNATprove only. They are ignored at
   -- run time, so the compiled code is the same as without them.
   pragma Assertion_Policy
      (Pre => Ignore,
       Pre'Class => Ignore,
       Post => Ignore,
       Post'Class => Ignore,
       Ghost => Ignore);

   type Restore_Status is (Restored, No_Valid_Copy);

   -- A store bound to a buffer. Keep one per buffer.
   type Instance is tagged private;

   -- True once Init has bound the store. For the contracts below.
   function Is_Initialized (Self : in Instance) return Boolean
      with Ghost, Global => null;

   -- Return the newest valid copy: the valid one, or the one with the later save time
   -- if both are valid, with Status Restored. If neither is valid, Status is
   -- No_Valid_Copy and Value is all zero bits, which is a valid T since every bit
   -- pattern is. Restore does not change memory.
   procedure Restore (Self : in Instance; Value : out T; Status : out Restore_Status)
      with Global => null,
           Pre'Class => Is_Initialized (Self);
   pragma Annotate (GNATSAS, False_Positive, "validity check",
      "The precondition is a ghost predicate ignored at run time by the Assertion_Policy above, so Restore always assigns Status.");

   -- Bind the store to its buffer and restore, as Restore does. Then make the other
   -- copy the target of the next save, invalidating it if it was valid, or copy A when
   -- neither copy was valid. Call once at boot, before Save or Restore.
   procedure Init (
      Self : out Instance;
      Buffer : in not null Buffer_Access;
      Value : out T;
      Status : out Restore_Status
   )
      with Global => null,
           Post'Class => Is_Initialized (Self);

   -- Write Value and Save_Time to the target copy, CRC last, then make the other copy
   -- the target.
   procedure Save (Self : in out Instance; Value : in T; Save_Time : in Sys_Time.T)
      with Global => null,
           Pre'Class => Is_Initialized (Self),
           Post'Class => Is_Initialized (Self);

private

   -- SPARK only allows an access value to volatile memory inside a volatile record,
   -- so the Instance carries the same aspects as the memory:
   type Instance is tagged record
      Buffer : Buffer_Access := null;
      -- The copy the next save writes:
      Target : Copy_Type := Copy_A;
   end record
      with Volatile, Async_Readers => True, Async_Writers => False, Effective_Reads => False, Effective_Writes => True;

   function Is_Initialized (Self : in Instance) return Boolean is
      (Self.Buffer /= null);

end Double_Buffer_Store;
