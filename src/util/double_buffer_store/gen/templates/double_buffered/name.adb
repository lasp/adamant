--------------------------------------------------------------------------------
-- {{ formatType(model_name) }} {{ formatType(model_type) }} Body
--
-- Generated from {{ filename }} on {{ time }}.
--------------------------------------------------------------------------------

with Ada.Unchecked_Conversion;

package body {{ name }} with SPARK_Mode => On is

   procedure Read_Copy (Memory : in Buffer; Copy : in Copy_Type; Crc : out Crc_16.Crc_16_Type; Save_Time : out Sys_Time.T; Data : out {{ type }}) is
   begin
      case Copy is
         when Copy_A =>
            Crc := Memory.Copy_A.Crc;
            Save_Time := Memory.Copy_A.Save_Time;
            Data := Memory.Copy_A.Data;
         when Copy_B =>
            Crc := Memory.Copy_B.Crc;
            Save_Time := Memory.Copy_B.Save_Time;
            Data := Memory.Copy_B.Data;
      end case;
   end Read_Copy;

   procedure Write_Payload (Memory : in out Buffer; Copy : in Copy_Type; Save_Time : in Sys_Time.T; Data : in {{ type }}) is
   begin
      case Copy is
         when Copy_A =>
            Memory.Copy_A.Save_Time := Save_Time;
            Memory.Copy_A.Data := Data;
         when Copy_B =>
            Memory.Copy_B.Save_Time := Save_Time;
            Memory.Copy_B.Data := Data;
      end case;
   end Write_Payload;

   procedure Write_Crc (Memory : in out Buffer; Copy : in Copy_Type; Crc : in Crc_16.Crc_16_Type) is
   begin
      case Copy is
         when Copy_A =>
            Memory.Copy_A.Crc := Crc;
         when Copy_B =>
            Memory.Copy_B.Crc := Crc;
      end case;
   end Write_Crc;

   function To_Buffer_Access (Memory : in not null {{ name }}_Record.Volatile_T_Access) return not null Buffer_Access
      with SPARK_Mode => Off
   is
      function Convert is new Ada.Unchecked_Conversion (Source => {{ name }}_Record.Volatile_T_Access, Target => Buffer_Access);
   begin
      return Convert (Memory);
   end To_Buffer_Access;

end {{ name }};
