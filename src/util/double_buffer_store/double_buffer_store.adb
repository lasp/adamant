with Ada.Unchecked_Conversion;
with Basic_Types;
with Interfaces; use Interfaces;

package body Double_Buffer_Store with SPARK_Mode => On is

   -- The same policy as the spec, so the contracts here are proof only too:
   pragma Assertion_Policy
      (Pre => Ignore,
       Pre'Class => Ignore,
       Post => Ignore,
       Post'Class => Ignore,
       Ghost => Ignore);

   use type Basic_Types.Byte_Array;

   -- A plain copy of what one copy in the buffer holds. Reading a copy into one of
   -- these touches the volatile memory once, and everything else works on it.
   type Copy_Contents is record
      Crc : Crc_16.Crc_16_Type;
      Save_Time : Sys_Time.T;
      Data : T;
   end record;

   -- The bytes of a T, for the CRC and for the zero value. The unchecked conversions
   -- are legal in SPARK because every bit pattern of T is valid, which GNATprove checks
   -- at each instantiation. Universal_Aliasing lets the compiler convert without a
   -- copy. GNATprove does not model it and says so, which is harmless, so that message
   -- is silenced.
   pragma Warnings (GNATprove, Off, "*Universal_Aliasing*");
   type Data_Bytes is new Basic_Types.Byte_Array (0 .. T'Object_Size / Basic_Types.Byte'Object_Size - 1)
      with Universal_Aliasing;
   pragma Warnings (GNATprove, On, "*Universal_Aliasing*");
   function To_Bytes is new Ada.Unchecked_Conversion (Source => T, Target => Data_Bytes);

   -- The CRC covers the serialized save time followed by the bytes of the data:
   function Compute_Crc (Save_Time : in Sys_Time.T; Data : in T) return Crc_16.Crc_16_Type is
      (Crc_16.Compute_Crc_16 (Sys_Time.Serialization.To_Byte_Array (Save_Time) & Basic_Types.Byte_Array (To_Bytes (Data))))
      with Global => null;

   -------------------------------------------------------------------------
   -- Memory access. These are the only subprograms that touch the buffer.
   -------------------------------------------------------------------------

   -- Bind the store to its buffer. This is the one operation outside SPARK, which
   -- forbids copying an access value to volatile memory. Its postcondition is what the
   -- rest of the store is proved against.
   procedure Bind (Self : out Instance; Buffer : in not null Buffer_Access)
      with Global => null,
           Post => Is_Initialized (Self);

   procedure Bind (Self : out Instance; Buffer : in not null Buffer_Access)
      with SPARK_Mode => Off
   is
   begin
      Self := (Buffer => Buffer, Target => Copy_A);
   end Bind;

   procedure Read (Self : in Instance; Copy : in Copy_Type; Contents : out Copy_Contents)
      with Global => null,
           Pre => Is_Initialized (Self)
   is
   begin
      Read_Copy (Buffer => Self.Buffer.all, Copy => Copy, Crc => Contents.Crc, Save_Time => Contents.Save_Time, Data => Contents.Data);
   end Read;

   -- Save time and data first and CRC last, as two writes, so the CRC reaches memory
   -- only after the data it covers:
   procedure Write (Self : in out Instance; Copy : in Copy_Type; Contents : in Copy_Contents)
      with Global => null,
           Pre => Is_Initialized (Self),
           Post => Is_Initialized (Self)
   is
   begin
      Write_Payload (Buffer => Self.Buffer.all, Copy => Copy, Save_Time => Contents.Save_Time, Data => Contents.Data);
      Write_Crc (Buffer => Self.Buffer.all, Copy => Copy, Crc => Contents.Crc);
   end Write;

   -- Complement the CRC so the copy cannot read as valid until it is written again:
   procedure Invalidate (Self : in out Instance; Copy : in Copy_Type)
      with Global => null,
           Pre => Is_Initialized (Self),
           Post => Is_Initialized (Self)
   is
      Contents : Copy_Contents;
   begin
      Read (Self => Self, Copy => Copy, Contents => Contents);
      Write_Crc (Buffer => Self.Buffer.all, Copy => Copy, Crc => [not Contents.Crc (0), not Contents.Crc (1)]);
   end Invalidate;

   -------------------------------------------------------------------------
   -- Copy selection:
   -------------------------------------------------------------------------

   -- Read both copies and return the data of the newest valid one. Found says whether
   -- a copy is valid and Source names it. If none is, Value is all zero bits.
   procedure Try_Restore (Self : in Instance; Value : out T; Found : out Boolean; Source : out Copy_Type)
      with Global => null,
           Pre => Is_Initialized (Self)
   is
      function From_Bytes is new Ada.Unchecked_Conversion (Source => Data_Bytes, Target => T);

      function Is_Valid (Contents : in Copy_Contents) return Boolean is
         (Contents.Crc = Compute_Crc (Save_Time => Contents.Save_Time, Data => Contents.Data));

      function Is_Later (Time : in Sys_Time.T; Than : in Sys_Time.T) return Boolean is
         (Time.Seconds > Than.Seconds or else (Time.Seconds = Than.Seconds and then Time.Subseconds > Than.Subseconds));

      Current_A : Copy_Contents;
      Current_B : Copy_Contents;
      A_Valid : Boolean;
      B_Valid : Boolean;
   begin
      Read (Self => Self, Copy => Copy_A, Contents => Current_A);
      Read (Self => Self, Copy => Copy_B, Contents => Current_B);
      A_Valid := Is_Valid (Current_A);
      B_Valid := Is_Valid (Current_B);

      -- Copy A wins a tie:
      Found := A_Valid or else B_Valid;
      if A_Valid and then B_Valid then
         Source := (if Is_Later (Current_B.Save_Time, Than => Current_A.Save_Time) then Copy_B else Copy_A);
      elsif B_Valid then
         Source := Copy_B;
      else
         Source := Copy_A;
      end if;

      if Found then
         case Source is
            when Copy_A =>
               Value := Current_A.Data;
            when Copy_B =>
               Value := Current_B.Data;
         end case;
      else
         Value := From_Bytes (Data_Bytes'[others => 0]);
      end if;
   end Try_Restore;

   -------------------------------------------------------------------------
   -- Public operations:
   -------------------------------------------------------------------------

   function Other_Copy (Copy : in Copy_Type) return Copy_Type is
      (case Copy is
         when Copy_A => Copy_B,
         when Copy_B => Copy_A);

   procedure Init (
      Self : out Instance;
      Buffer : in not null Buffer_Access;
      Value : out T;
      Status : out Restore_Status
   ) is
      Found : Boolean;
      Source : Copy_Type;
   begin
      Bind (Self => Self, Buffer => Buffer);
      Try_Restore (Self => Self, Value => Value, Found => Found, Source => Source);
      if Found then
         Status := Restored;
         -- The other copy is stale. Invalidate it and write it next.
         Invalidate (Self => Self, Copy => Other_Copy (Source));
         Self.Target := Other_Copy (Source);
      else
         Status := No_Valid_Copy;
         Self.Target := Copy_A;
      end if;
   end Init;

   procedure Restore (Self : in Instance; Value : out T; Status : out Restore_Status) is
      Found : Boolean;
      Ignore_Source : Copy_Type;
   begin
      Try_Restore (Self => Self, Value => Value, Found => Found, Source => Ignore_Source);
      Status := (if Found then Restored else No_Valid_Copy);
   end Restore;

   procedure Save (Self : in out Instance; Value : in T; Save_Time : in Sys_Time.T) is
      Target : constant Copy_Type := Self.Target;
   begin
      Write (Self => Self, Copy => Target, Contents => (Crc => Compute_Crc (Save_Time => Save_Time, Data => Value), Save_Time => Save_Time, Data => Value));
      Self.Target := Other_Copy (Target);
   end Save;

end Double_Buffer_Store;
