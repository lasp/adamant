--------------------------------------------------------------------------------
-- {{ formatType(model_name) }} {{ formatType(model_type) }} Spec
--
-- Generated from {{ filename }} on {{ time }}.
--------------------------------------------------------------------------------

with Crc_16;
with Double_Buffer_Store;
with Double_Buffer_Store_Types; use Double_Buffer_Store_Types;
with {{ name }}_Record;
with Sys_Time;
with System;
{% if type_package not in ["Crc_16", "Sys_Time"] %}
with {{ type_package }};
{% endif %}

{% if description %}
{{ printMultiLine(description, '-- ') }}
{% endif %}
package {{ name }} with SPARK_Mode => On is

   -- Both copies of the store as they sit in memory. The aspects mark it as volatile
   -- memory that the next boot reads, so every write reaches it, in order, and none is
   -- dropped or merged.
   type Buffer is new {{ name }}_Record.T
      with Bit_Order => System.High_Order_First,
           Scalar_Storage_Order => System.High_Order_First,
           Size => {{ name }}_Record.Size,
           Object_Size => {{ name }}_Record.Size,
           Alignment => 1,
           Volatile, Async_Readers => True, Async_Writers => False, Effective_Reads => False, Effective_Writes => True;

   -- SPARK requires an access to volatile memory to carry the same aspects:
   type Buffer_Access is access all Buffer
      with Volatile, Async_Readers => True, Async_Writers => False, Effective_Reads => False, Effective_Writes => True;

   -- Read one copy out of the buffer:
   procedure Read_Copy (Memory : in Buffer; Copy : in Copy_Type; Crc : out Crc_16.Crc_16_Type; Save_Time : out Sys_Time.T; Data : out {{ type }})
      with Global => null;

   -- Write the save time and data of one copy, leaving its CRC alone:
   procedure Write_Payload (Memory : in out Buffer; Copy : in Copy_Type; Save_Time : in Sys_Time.T; Data : in {{ type }})
      with Global => null;

   -- Write the CRC of one copy, leaving its save time and data alone:
   procedure Write_Crc (Memory : in out Buffer; Copy : in Copy_Type; Crc : in Crc_16.Crc_16_Type)
      with Global => null;

   -- The store. Declare a Store.Instance for each buffer.
   package Store is new Double_Buffer_Store (
      T => {{ type }},
      Buffer_T => Buffer,
      Buffer_Access => Buffer_Access,
      Read_Copy => Read_Copy,
      Write_Payload => Write_Payload,
      Write_Crc => Write_Crc
   );

   -- The access to a {{ name }}_Record.Volatile_T object, as a memory map declares one,
   -- in the form Store.Init takes:
   function To_Buffer_Access (Memory : in not null {{ name }}_Record.Volatile_T_Access) return not null Buffer_Access
      with SPARK_Mode => Off;

end {{ name }};
