--------------------------------------------------------------------------------
-- Parameters Tests Body
--------------------------------------------------------------------------------

with AUnit.Assertions; use AUnit.Assertions;
with Test_Parameter_Table;
with Second_Parameter_Table;
with Parameters_Component_Types;
with Test_Parameter_Table_Record; use Test_Parameter_Table_Record;
with Basic_Assertions; use Basic_Assertions;
with Command_Response.Assertion; use Command_Response.Assertion;
with Command_Enums; use Command_Enums.Command_Response_Status;
with Command;
with Parameter_Table_Entry;
with Parameter_Table_Entry_Id.Assertion; use Parameter_Table_Entry_Id.Assertion;
with Invalid_Parameter_Table_Entry_Length.Assertion; use Invalid_Parameter_Table_Entry_Length.Assertion;
with Packet;
with Packed_U16;
with Component.Test_Component_1.Implementation;
with Packed_I32;
with Tick;
with Interfaces; use Interfaces;
with Serializer_Types; use Serializer_Types;
with Smart_Assert;
with Memory_Region.Assertion; use Memory_Region.Assertion;
with Parameters_Memory_Region.Assertion; use Parameters_Memory_Region.Assertion;
with Parameters_Memory_Region_Release.Assertion; use Parameters_Memory_Region_Release.Assertion;
with Parameter_Enums;
with Basic_Types;
with Parameter_Operation_Status.Assertion; use Parameter_Operation_Status.Assertion;
with Parameter_Component_Operation_Status.Assertion; use Parameter_Component_Operation_Status.Assertion;
with Invalid_Parameter_Length.Assertion; use Invalid_Parameter_Length.Assertion;
with Invalid_Command_Info.Assertion; use Invalid_Command_Info.Assertion;
with Command_Header.Assertion; use Command_Header.Assertion;
with Invalid_Parameters_Memory_Region_Length.Assertion; use Invalid_Parameters_Memory_Region_Length.Assertion;
with Invalid_Parameters_Memory_Region_Crc.Assertion; use Invalid_Parameters_Memory_Region_Crc.Assertion;
with Parameter_Types;
with Parameter_Table_Header;
with Crc_16;
with Packed_Table_Operation_Status.Assertion; use Packed_Table_Operation_Status.Assertion;
with System.Storage_Elements; use System.Storage_Elements;

package body Parameters_Tests.Implementation is

   -------------------------------------------------------------------------
   -- Fixtures:
   -------------------------------------------------------------------------

   overriding procedure Set_Up_Test (Self : in out Instance) is
   begin
      -- Allocate heap memory to component:
      Self.Tester.Init_Base (Queue_Size => Self.Tester.Component_Instance.Get_Max_Queue_Element_Size * 3, Parameter_Update_T_Provide_Count => 3);

      -- Make necessary connections between tester and component:
      Self.Tester.Connect;

      -- Call component init here.
      Self.Tester.Component_Instance.Init (Parameter_Table_Entries => Test_Parameter_Table.Parameter_Table_Entries'Access, Table_Id => Test_Parameter_Table.Parameter_Table_Id, Dump_Parameters_On_Change => True);
   end Set_Up_Test;

   overriding procedure Tear_Down_Test (Self : in out Instance) is
   begin
      -- Free component heap:
      Self.Tester.Final_Base;
   end Tear_Down_Test;

   -------------------------------------------------------------------------
   -- Tests:
   -------------------------------------------------------------------------

   package Ser_Status_Assert is new Smart_Assert.Discrete (Serializer_Types.Serialization_Status, Serializer_Types.Serialization_Status'Image);

   overriding procedure Test_Init (Self : in out Instance) is
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;

      procedure Init_Nominal is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 2, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
      exception
         -- Not expecting exception to be thrown:
         when others =>
            Assert (False, "Nominal init failed!");
      end Init_Nominal;

      procedure Init_Nonunique_Ids is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 2, Entry_Id => 4, Component_Id => 2, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Unique Id init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Nonunique_Ids;

      procedure Init_Bad_Component_Id is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 5, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Component Id init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Bad_Component_Id;

      procedure Init_Unconnected_Component_Id is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 4, Start_Index => 20, End_Index => 23)];
      begin
         Self.Tear_Down_Test;
         Self.Tester.Init_Base (Queue_Size => Self.Tester.Component_Instance.Get_Max_Queue_Element_Size * 3, Parameter_Update_T_Provide_Count => 4);
         Self.Tester.Connect;
         -- Now run the test, which is to call component init with a custom parameter
         -- table entry list that causes it to access index 4, which is unconnected.
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Unconnected Component Id init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Unconnected_Component_Id;

      procedure Init_Bad_Layout_1 is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 2, End_Index => 0), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 2, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Bad Layout 2 init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Bad_Layout_1;

      procedure Init_Bad_Layout_2 is
         -- A list of the parameter table entries for use by the component.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 2, Start_Index => 21, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Bad Layout 2 init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Bad_Layout_2;

      procedure Init_Bad_Entry_Id_Order is
         -- A list of the parameter table entries for use by the component.
         -- Entry_IDs skip from 0 to 2 (missing 1), which should fail the assertion on line 65.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 2, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 3, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 4, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 5, Component_Id => 2, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Bad Entry_ID order init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Bad_Entry_Id_Order;

      procedure Init_Component_Id_Out_Of_Range is
         -- A list of the parameter table entries for use by the component.
         -- Last entry has Component_Id => 10, which is above the valid range (1..3), should fail assertion on line 75.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 10, Start_Index => 20, End_Index => 23)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Component_ID out of range init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Component_Id_Out_Of_Range;

      procedure Init_Parameter_Too_Large is
         -- A list of the parameter table entries for use by the component.
         -- Last entry has End_Index much larger than Start_Index, exceeding Parameter_Buffer_Length_Type'Last, should fail assertion on line 92.
         Parameter_Table_Entries : aliased Parameters_Component_Types.Parameter_Table_Entry_List :=
            [(Id => 2, Entry_Id => 0, Component_Id => 1, Start_Index => 0, End_Index => 3), (Id => 5, Entry_Id => 1, Component_Id => 3, Start_Index => 4, End_Index => 15), (Id => 1, Entry_Id => 2, Component_Id => 1, Start_Index => 16, End_Index => 17),
             (Id => 3, Entry_Id => 3, Component_Id => 2, Start_Index => 18, End_Index => 19), (Id => 4, Entry_Id => 4, Component_Id => 2, Start_Index => 20, End_Index => 300)];
      begin
         T.Component_Instance.Init (Parameter_Table_Entries'Unchecked_Access, 1, False);
         Assert (False, "Parameter too large init failed!");
      exception
         -- Expecting exception to be thrown:
         when others =>
            null;
      end Init_Parameter_Too_Large;

      procedure Init_Set_Up_Data_Product is
         use Parameter_Enums.Parameter_Table_Update_Status;
      begin
         -- Call Set_Up on the component after a good initialization.
         -- This should produce a data product with initialization values.
         T.Component_Instance.Set_Up;

         -- Check that exactly one data product was sent:
         Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);

         -- Check that the data product contains the expected initialization values:
         Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
            Active_Table_Version_Number => 0.0,
            Active_Table_Update_Time => 0,
            Active_Table_Crc => [0, 0],
            Last_Table_Operation_Status => Uninitialized
         ));
      end Init_Set_Up_Data_Product;
   begin
      -- Test different start-up scenarios:
      Init_Nominal;
      Init_Nonunique_Ids;
      Init_Bad_Component_Id;
      Init_Unconnected_Component_Id;
      Init_Bad_Layout_1;
      Init_Bad_Layout_2;
      Init_Bad_Entry_Id_Order;
      Init_Component_Id_Out_Of_Range;
      Init_Parameter_Too_Large;
      Init_Set_Up_Data_Product;
   end Test_Init;

   overriding procedure Test_Nominal_Dump_Parameters (Self : in out Instance) is
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Pkt : Packet.T;
      Table_Bytes : Test_Parameter_Table_Record.Serialization.Byte_Array;
      Crc : Crc_16.Crc_16_Type;
   begin
      -- Make sure no packets thrown on startup:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Send the command to dump the parameters.
      T.Command_T_Send (T.Commands.Dump_Parameters);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Dump_Parameters_Id, Status => Success));

      -- Make sure a packet is produced.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 0);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
               Component_B_Parameter_I32 => (Value => -56)));
      Crc := Crc_16.Compute_Crc_16 (Table_Bytes (Table_Bytes'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table_Bytes'Last));
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => Crc, Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
               Component_B_Parameter_I32 => (Value => -56)));
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Table_Bytes);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);

      -- Send the command to dump the parameters again.
      T.Command_T_Send (T.Commands.Dump_Parameters);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Dump_Parameters_Id, Status => Success));

      -- Make sure a packet is produced.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 1);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Table_Bytes);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 2);
   end Test_Nominal_Dump_Parameters;

   overriding procedure Test_Parameter_Defaults (Self : in out Instance) is
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;

      -- Dump the parameter table and check that it holds the expected values for Component_B.
      procedure Check_Component_B (Dump_Number : in Positive; Parameter_U16 : in Packed_U16.T; Parameter_I32 : in Packed_I32.T) is
         Pkt : Packet.T;
         Table_Bytes : Test_Parameter_Table_Record.Serialization.Byte_Array;
         Crc : Crc_16.Crc_16_Type;
      begin
         T.Command_T_Send (T.Commands.Dump_Parameters);
         Natural_Assert.Eq (T.Dispatch_All, 1);
         Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, Dump_Number);
         Pkt := T.Packet_T_Recv_Sync_History.Get (Dump_Number);
         Table_Bytes :=
            Test_Parameter_Table_Record.Serialization.To_Byte_Array
               ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => Parameter_U16,
                  Component_B_Parameter_I32 => Parameter_I32));
         Crc := Crc_16.Compute_Crc_16 (Table_Bytes (Table_Bytes'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table_Bytes'Last));
         Table_Bytes (Table_Bytes'First .. Table_Bytes'First + Crc_16.Crc_16_Type'Length - 1) := Crc;
         Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Table_Bytes);
      end Check_Component_B;
   begin
      -- Replace one default. The other keeps the default from the model:
      T.Component_B.Set_Parameter_Defaults (Parameter_U16 => (Value => 33));
      Check_Component_B (Dump_Number => 1, Parameter_U16 => (Value => 33), Parameter_I32 => (Value => -56));

      -- Replace both defaults:
      T.Component_B.Set_Parameter_Defaults (Parameter_U16 => (Value => 34), Parameter_I32 => (Value => 77));
      Check_Component_B (Dump_Number => 2, Parameter_U16 => (Value => 34), Parameter_I32 => (Value => 77));

      -- A value that fails the component's parameter validation is rejected:
      declare
         Rejected : Boolean := False;
      begin
         begin
            T.Component_B.Set_Parameter_Defaults (Parameter_U16 => Component.Test_Component_1.Implementation.Invalid_U16_Value);
         exception
            when others =>
               Rejected := True;
         end;
         Assert (Rejected, "An invalid default parameter value was not rejected!");
      end;

      -- Providing no values restores the defaults from the model:
      T.Component_B.Set_Parameter_Defaults;
      Check_Component_B (Dump_Number => 3, Parameter_U16 => (Value => 15), Parameter_I32 => (Value => -56));
   end Test_Parameter_Defaults;

   overriding procedure Test_Nominal_Update_Parameters (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Pkt : Packet.T;
      Param_Entry : Parameter_Table_Entry.T := (Header => (Id => 3, Buffer_Length => 2), Buffer => [0 => 0, 1 => 17, others => 0]);
      Cmd : Command.T;
      Table_Bytes : Test_Parameter_Table_Record.Serialization.Byte_Array;
      Crc : Crc_16.Crc_16_Type;
   begin
      -- Send a command to update a parameter value:
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 3);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 3));

      -- A packet should have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 0);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
               Component_B_Parameter_I32 => (Value => -56)));
      Crc := Crc_16.Compute_Crc_16 (Table_Bytes (Table_Bytes'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table_Bytes'Last));
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => Crc, Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
               Component_B_Parameter_I32 => (Value => -56)));
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Table_Bytes);

      -- Check data product:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Individual_Parameter_Modified
      ));

      -- Send another command to update a parameter value (Entry_ID 0):
      Param_Entry := (Header => (Id => 0, Buffer_Length => 4), Buffer => [0 => 0, 1 => 0, 2 => 0, 3 => 99, others => 0]);
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 6);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 2);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (2), (Id => 0));

      -- A packet should have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 1);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
               Component_B_Parameter_I32 => (Value => -56)));
      Crc := Crc_16.Compute_Crc_16 (Table_Bytes (Table_Bytes'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table_Bytes'Last));
      Table_Bytes :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => Crc, Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
               Component_B_Parameter_I32 => (Value => -56)));
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Table_Bytes);

      -- Check data product:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 2);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (2), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Individual_Parameter_Modified
      ));
   end Test_Nominal_Update_Parameters;

   overriding procedure Test_Nominal_Table_Upload (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create a memory region that holds the parameter table data.
      Table : aliased Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address + Crc_16.Crc_16_Type'Length, Length => Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length);
      Pkt : Packet.T;
      Expected_Packet_Data : Test_Parameter_Table_Record.Serialization.Byte_Array := Table;
   begin
      -- Set the CRC:
      Table (Table'First + Crc_16.Crc_16_Type'Length .. Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));
      Table (Table'First .. Table'First + Crc_16.Crc_16_Type'Length - 1) := Crc;
      Expected_Packet_Data (Table'First + Crc_16.Crc_16_Type'Length .. Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));
      Expected_Packet_Data (Expected_Packet_Data'First .. Expected_Packet_Data'First + Crc_16.Crc_16_Type'Length - 1) := Crc;

      -- Send the memory region to the component:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (1), (Region, Success));

      -- A packet should have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 0);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Packet_Data);

      -- Check data products:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 1.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => Crc,
         Last_Table_Operation_Status => Success
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Success));
   end Test_Nominal_Table_Upload;

   overriding procedure Test_Nominal_Table_Validate (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create a memory region that holds the parameter table data.
      Table : aliased Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address + Crc_16.Crc_16_Type'Length, Length => Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length);
   begin
      -- Set the CRC:
      Table (Table'First + Crc_16.Crc_16_Type'Length .. Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));
      Table (Table'First .. Table'First + Crc_16.Crc_16_Type'Length - 1) := Crc;

      -- Send the memory region to the component:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get (1), Region);
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 0);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get (1), (Region, Success));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Check data products:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Success
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Success));
   end Test_Nominal_Table_Validate;

   overriding procedure Test_Nominal_Table_Fetch (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- A variable that contains the expected table values to compare against
      Dump : constant Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
               Component_B_Parameter_I32 => (Value => -56)));
      Table : Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Size_In_Bytes - Crc_16.Crc_16_Type'Length - 1) := Dump (Dump'First + Crc_16.Crc_16_Type'Length .. Dump'Last);
      -- Create a memory region that will hold the parameter table data.
      Memory : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length - 1) := [others => 0];
      Region : constant Memory_Region.T := (Address => Memory'Address, Length => Memory'Length);
   begin
      -- Set the CRC:
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => [0, 0], Version => 0.0));

      -- Send the memory region to the component with a get request:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Get_Copy));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get (1), (Region, Success));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Get operation should not send a data product:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Success));

      -- Check the memory region contents and make sure it is correct:
      Byte_Array_Assert.Eq (Memory, Table);
   end Test_Nominal_Table_Fetch;

   overriding procedure Test_Dump_Parameters_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Pkt : Packet.T;
   begin
      -- Make sure no packets thrown on startup:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0);

      -- Send the command to dump the parameters.
      T.Command_T_Send (T.Commands.Dump_Parameters);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Dump_Parameters_Id, Status => Failure));

      -- Make sure a packet is produced.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 0);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Byte_Array_Assert.Neq
         (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1),
          Test_Parameter_Table_Record.Serialization.To_Byte_Array
             ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
                Component_B_Parameter_I32 => (Value => -56))));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Fetch_Failed_History.Get_Count, 2);
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (1), (Operation => Fetch, Status => Validation_Error, Id => 2));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (2), (Operation => Fetch, Status => Validation_Error, Id => 1));

      -- Set A to return a bad length:
      T.Component_A.Override_Parameter_Return (Status => Success, Length => 0);

      -- Send the command to dump the parameters.
      T.Command_T_Send (T.Commands.Dump_Parameters);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Dump_Parameters_Id, Status => Failure));

      -- Make sure a packet is produced.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 1);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check packet contents:
      Byte_Array_Assert.Neq
         (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1),
          Test_Parameter_Table_Record.Serialization.To_Byte_Array
             ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
                Component_B_Parameter_I32 => (Value => -56))));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 8);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Parameter_Fetch_Failed_History.Get_Count, 2);
      Natural_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get_Count, 2);
      Invalid_Parameter_Length_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get (1), ((Id => 2, Buffer_Length => 0), Expected_Length => 4));
      Invalid_Parameter_Length_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get (2), ((Id => 1, Buffer_Length => 0), Expected_Length => 2));

      -- Turn off the override.
      T.Component_A.Disable_Parameter_Return_Override;
   end Test_Dump_Parameters_Error;

   -- Serialize a parameter table record with the CRC over its contents filled in, as the
   -- component produces in its parameter packet.
   function Expected_Table_Bytes (Table : in Test_Parameter_Table_Record.T) return Test_Parameter_Table_Record.Serialization.Byte_Array is
      Bytes : Test_Parameter_Table_Record.Serialization.Byte_Array := Test_Parameter_Table_Record.Serialization.To_Byte_Array (Table);
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Bytes (Bytes'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Bytes'Last));
   begin
      Bytes (Bytes'First .. Bytes'First + Crc_16.Crc_16_Type'Length - 1) := Crc;
      return Bytes;
   end Expected_Table_Bytes;

   overriding procedure Test_Update_Parameters_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      use Parameter_Enums.Parameter_Table_Update_Status;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Pkt : Packet.T;
      Param_Entry : Parameter_Table_Entry.T := (Header => (Id => 99, Buffer_Length => 2), Buffer => [0 => 0, 1 => 17, others => 0]);
      Cmd : Command.T;
   begin
      -- Send a command to update a parameter value with bad ID.
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Update_Id_Not_Recognized_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Id_Not_Recognized_History.Get (1), (Id => 99));

      -- Send a command to update a parameter value with bad length.
      Param_Entry.Header.Id := 3;
      Param_Entry.Header.Buffer_Length := 30;
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Parameter_Update_Length_Mismatch_History.Get_Count, 1);
      Invalid_Parameter_Table_Entry_Length_Assert.Eq (T.Parameter_Update_Length_Mismatch_History.Get (1), (Header => Param_Entry.Header, Expected_Length => 2));

      -- No packets should have been dumped as a result of the above:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- No data product.
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Send a command to update a parameter value with good values. This time we make a component return a bad status on stage:
      Param_Entry.Header.Id := 0;
      Param_Entry.Header.Buffer_Length := 4;
      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0);
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 3);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (3), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 3);
      Natural_Assert.Eq (T.Parameter_Stage_Failed_History.Get_Count, 1);
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Stage_Failed_History.Get (1), (Operation => Stage, Status => Validation_Error, Id => 2));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- No data product.
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Send a command to update a parameter value with good values. This time we make a component return a bad status on update:
      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Id_Error, Length => 0, Only_On_Update => True);
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 4);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (4), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Parameter_Update_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Update_Failed_History.Get (1), (Operation => Update, Status => Id_Error, Component_Id => 1));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- No data product.
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Update the other parameter of the same component. The value refused at update
      -- above must not come along with it.
      T.Component_A.Disable_Parameter_Return_Override;
      Param_Entry := (Header => (Id => 2, Buffer_Length => 2), Buffer => [0 => 0, 1 => 20, others => 0]);
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (Param_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 5);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (5), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 7);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 2));

      -- The dumped packet holds the new value only:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 20), Component_B_Parameter_U16 => (Value => 15),
         Component_B_Parameter_I32 => (Value => -56)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);

      -- Send a command to update a parameter value with good values. This time we make a component return a bad status on fetch:
      Param_Entry := (Header => (Id => 0, Buffer_Length => 4), Buffer => [0 => 0, 1 => 0, 2 => 0, 3 => 99, others => 0]);
      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Id_Error, Length => 0, Only_On_Fetch => True);
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 6);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (6), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 11);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 2);
      Natural_Assert.Eq (T.Parameter_Fetch_Failed_History.Get_Count, 2);
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (1), (Operation => Fetch, Status => Id_Error, Id => 2));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (2), (Operation => Fetch, Status => Id_Error, Id => 1));

      -- A packet should have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);

      -- Check packet length and contents:
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Natural_Assert.Eq (Natural (Pkt.Header.Sequence_Count), 1);
      Natural_Assert.Eq (Natural (Pkt.Header.Id), 0);

      -- Check data product.
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 2);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (2), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Individual_Parameter_Modified
      ));
   end Test_Update_Parameters_Error;

   overriding procedure Test_Table_Upload_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      use Parameter_Enums.Parameter_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Pkt : Packet.T;
      Cmd : Command.T;
      -- Create a memory region that holds the parameter table data.
      Dump : constant Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Table : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Size_In_Bytes - Crc_16.Crc_16_Type'Length - 1) := Dump (Dump'First + Crc_16.Crc_16_Type'Length .. Dump'Last);
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address, Length => Table'Length);
   begin
      -- Set the CRC:
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));

      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0);

      -- Send the memory region to the component:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 6);
      Natural_Assert.Eq (T.Parameter_Stage_Failed_History.Get_Count, 2);
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Stage_Failed_History.Get (1), (Operation => Stage, Status => Validation_Error, Id => 2));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Stage_Failed_History.Get (2), (Operation => Stage, Status => Validation_Error, Id => 1));
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (1), (Operation => Validate, Status => Validation_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Parameter_Discard_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Discard_Failed_History.Get (1), (Operation => Discard, Status => Validation_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (1), (Region, Parameter_Error));

      -- Failed update should not produce a table dump packet
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Check data products:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Parameter_Error
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Parameter_Error));

      --
      -- Send the memory region to the component with a get request, but with bad CRC:
      --
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => [6, 7], Version => 1.0));
      T.Parameters_Memory_Region_T_Send ((Region => (Address => Table'Address, Length => Table'Length), Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 7);
      Natural_Assert.Eq (T.Memory_Region_Crc_Invalid_History.Get_Count, 1);
      Invalid_Parameters_Memory_Region_Crc_Assert.Eq
         (T.Memory_Region_Crc_Invalid_History.Get (1), (Parameters_Region => (Region => (Address => Table'Address, Length => Table'Length), Operation => Set), Header => (Crc_Table => [6, 7], Version => 1.0), Computed_Crc => Crc));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Check data products (second one after CRC error):
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 2);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (2), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Crc_Error
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (2), ((Address => Table'Address, Length => Table'Length), Crc_Error));

      --
      -- Send a good table with Component_A refusing the update. The other components take
      -- the table and the refused one discards what was staged for it.
      --
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));
      T.Component_A.Override_Parameter_Return (Status => Id_Error, Length => 0, Only_On_Update => True);
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      T.Component_A.Disable_Parameter_Return_Override;

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 12);
      Natural_Assert.Eq (T.Parameter_Update_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Update_Failed_History.Get (1), (Operation => Update, Status => Id_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Parameter_Discard_Failed_History.Get_Count, 1);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (2), (Region, Parameter_Error));

      -- The dumped packet holds the table for the components that took it and defaults for Component_A:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => Crc, Version => 1.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 12),
         Component_B_Parameter_I32 => (Value => -22)
      )));

      -- Check data products:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 3);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 3);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (3), (
         Active_Table_Version_Number => 1.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => Crc,
         Last_Table_Operation_Status => Parameter_Error
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 3);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (3), (Region, Parameter_Error));

      -- Update one of Component_A's parameters by command. Its share of the refused table must not come along.
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter ((Header => (Id => 2, Buffer_Length => 2), Buffer => [0 => 0, 1 => 20, others => 0]), Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 15);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 2));
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => Crc, Version => 1.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 20), Component_B_Parameter_U16 => (Value => 12),
         Component_B_Parameter_I32 => (Value => -22)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 4);
   end Test_Table_Upload_Error;

   overriding procedure Test_Table_Validate_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      use Parameter_Enums.Parameter_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create a memory region that holds the parameter table data.
      Dump : constant Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Table : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Size_In_Bytes - Crc_16.Crc_16_Type'Length - 1) := Dump (Dump'First + Crc_16.Crc_16_Type'Length .. Dump'Last);
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address, Length => Table'Length);
   begin
      -- Set the CRC:
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));

      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0);

      -- Send the memory region to the component:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 6);
      Natural_Assert.Eq (T.Parameter_Stage_Failed_History.Get_Count, 2);
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Stage_Failed_History.Get (1), (Operation => Stage, Status => Validation_Error, Id => 2));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Stage_Failed_History.Get (2), (Operation => Stage, Status => Validation_Error, Id => 1));
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (1), (Operation => Validate, Status => Validation_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Parameter_Discard_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Discard_Failed_History.Get (1), (Operation => Discard, Status => Validation_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get (1), (Region, Parameter_Error));

      -- Check data products:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Parameter_Error
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Parameter_Error));

      --
      -- Send the memory region to the component with a get request, but with bad CRC:
      --
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => [6, 7], Version => 1.0));
      T.Parameters_Memory_Region_T_Send ((Region => (Address => Table'Address, Length => Table'Length), Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 7);
      Natural_Assert.Eq (T.Memory_Region_Crc_Invalid_History.Get_Count, 1);
      Invalid_Parameters_Memory_Region_Crc_Assert.Eq
         (T.Memory_Region_Crc_Invalid_History.Get (1), (Parameters_Region => (Region => (Address => Table'Address, Length => Table'Length), Operation => Validate), Header => (Crc_Table => [6, 7], Version => 1.0), Computed_Crc => Crc));
      Natural_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Validate_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get (1), (Region, Parameter_Error));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Check data products (second one after CRC error):
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 2);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (2), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Crc_Error
      ));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (2), ((Address => Table'Address, Length => Table'Length), Crc_Error));
   end Test_Table_Validate_Error;

   overriding procedure Test_Failure_Names_Component (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create a memory region that holds a valid parameter table.
      Table : aliased Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 21),
               Component_B_Parameter_I32 => (Value => -22)));
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address + Crc_16.Crc_16_Type'Length, Length => Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length);
   begin
      -- Set the CRC:
      Table (Table'First + Crc_16.Crc_16_Type'Length .. Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));

      -- Component_A is on index 1 of the parameter update connector and Component_B on index 2.
      -- Validate the table with Component_A refusing the validation. The event carries index 1.
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0, Only_On_Validate => True);
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      T.Component_A.Disable_Parameter_Return_Override;
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (1), (Operation => Validate, Status => Validation_Error, Component_Id => 1));

      -- With Component_B refusing the validation the event carries index 2.
      T.Component_B.Override_Parameter_Return (Status => Validation_Error, Length => 0, Only_On_Validate => True);
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      T.Component_B.Disable_Parameter_Return_Override;
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 2);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (2), (Operation => Validate, Status => Validation_Error, Component_Id => 2));

      -- The same holds for an update that Component_B refuses.
      T.Component_B.Override_Parameter_Return (Status => Id_Error, Length => 0, Only_On_Update => True);
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      T.Component_B.Disable_Parameter_Return_Override;
      Natural_Assert.Eq (T.Parameter_Update_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Update_Failed_History.Get (1), (Operation => Update, Status => Id_Error, Component_Id => 2));
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (1), (Region, Parameter_Error));
   end Test_Failure_Names_Component;

   overriding procedure Test_Table_Fetch_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- A variable that contains the expected table values to compare against
      Table : aliased Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
               Component_B_Parameter_I32 => (Value => -56)));
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      -- Create a memory region that will hold the parameter table data.
      Memory : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length - 1) := [others => 0];
      Region : constant Memory_Region.T := (Address => Memory'Address, Length => Memory'Length);
   begin
      -- Set the CRC:
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 0.0));

      -- Set A to return a bad status:
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0);

      --
      -- Send the memory region to the component with a get request:
      --
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Get_Copy));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Parameter_Fetch_Failed_History.Get_Count, 2);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get (1), (Region, Parameter_Error));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (1), (Operation => Fetch, Status => Validation_Error, Id => 2));
      Parameter_Operation_Status_Assert.Eq (T.Parameter_Fetch_Failed_History.Get (2), (Operation => Fetch, Status => Validation_Error, Id => 1));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Get operation should not send a data product even on error:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Parameter_Error));

      -- Check the memory region contents and make sure it is correct:
      Byte_Array_Assert.Neq (Memory, Table);

      -- Set A to return a bad length:
      T.Component_A.Override_Parameter_Return (Status => Success, Length => 0);

      -- Send the memory region to the component with a get request:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Get_Copy));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 8);
      Natural_Assert.Eq (T.Parameter_Fetch_Failed_History.Get_Count, 2);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get_Count, 2);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get (2), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get (2), (Region, Parameter_Error));
      Natural_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get_Count, 2);
      Invalid_Parameter_Length_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get (1), ((Id => 2, Buffer_Length => 0), Expected_Length => 4));
      Invalid_Parameter_Length_Assert.Eq (T.Parameter_Fetch_Length_Mismatch_History.Get (2), ((Id => 1, Buffer_Length => 0), Expected_Length => 2));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Get operations should not send data products even on error:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (2), (Region, Parameter_Error));

      -- Check the memory region contents and make sure it is correct:
      Byte_Array_Assert.Neq (Memory, Table);

      -- Turn off the override.
      T.Component_A.Disable_Parameter_Return_Override;

      --
      -- Send the memory region to the component with a get request, but with the wrong length:
      --
      T.Parameters_Memory_Region_T_Send ((Region => (Address => Memory'Address, Length => Memory'Length + 1), Operation => Get_Copy));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 9);
      Natural_Assert.Eq (T.Memory_Region_Length_Mismatch_History.Get_Count, 1);
      Invalid_Parameters_Memory_Region_Length_Assert.Eq (T.Memory_Region_Length_Mismatch_History.Get (1), (Parameters_Region => (Region => (Address => Memory'Address, Length => Memory'Length + 1), Operation => Get_Copy), Expected_Length => Memory'Length));

      -- A packet should not have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 3);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (3), ((Address => Memory'Address, Length => Memory'Length + 1), Length_Error));

      -- Check the memory region contents and make sure it is correct:
      Byte_Array_Assert.Neq (Memory, Table);
   end Test_Table_Fetch_Error;

   overriding procedure Test_Table_Fetch_Pointer_Unsupported (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Get_Pointer ignores the caller-provided region; pass an empty region
      -- to make that contract explicit at the test boundary.
      Empty_Region : constant Memory_Region.T := (Address => System.Null_Address, Length => 0);
      Events_Before : constant Natural := T.Event_T_Recv_Sync_History.Get_Count;
   begin
      -- Issue Get_Pointer to the Parameters component:
      T.Parameters_Memory_Region_T_Send ((Region => Empty_Region, Operation => Get_Pointer));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Component must release with Parameter_Error (the parameters
      -- component has no contiguous serialized snapshot buffer to point at):
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (
         T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1),
         (Empty_Region, Parameter_Error)
      );

      -- Exactly one Get_Pointer_Not_Supported event fired with the rejected region:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, Events_Before + 1);
      Natural_Assert.Eq (T.Get_Pointer_Not_Supported_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Get_Pointer_Not_Supported_History.Get (1), Empty_Region);

      -- No fetch happened on the downstream side, so no fetch-related events
      -- should have fired:
      Natural_Assert.Eq (T.Starting_Parameter_Table_Fetch_History.Get_Count, 0);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Fetch_History.Get_Count, 0);

      -- No packet dumped either:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);
   end Test_Table_Fetch_Pointer_Unsupported;

   overriding procedure Test_No_Dump_On_Change (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Operation_Type;
      use Parameter_Enums.Parameter_Table_Update_Status;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Param_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 3, Buffer_Length => 2), Buffer => [0 => 0, 1 => 17, others => 0]);
      Cmd : Command.T;
      -- Create a memory region that holds the parameter table data.
      Dump : constant Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Table : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Size_In_Bytes - Crc_16.Crc_16_Type'Length - 1) := Dump (Dump'First + Crc_16.Crc_16_Type'Length .. Dump'Last);
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address, Length => Table'Length);
   begin
      -- Set the CRC:
      Table (Table'First .. Table'First + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 0.0));

      -- Call component with Dump_Parameters_On_Change => False
      T.Component_Instance.Init (Parameter_Table_Entries => Test_Parameter_Table.Parameter_Table_Entries'Access, Table_Id => Test_Parameter_Table.Parameter_Table_Id, Dump_Parameters_On_Change => False);

      -- Send a command to update a parameter value:
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 3));

      -- A packet should NOT have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Send the memory region to the component:
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 3);
      Natural_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get_Count, 1);
      Memory_Region_Assert.Eq (T.Starting_Parameter_Table_Update_History.Get (1), Region);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (1), (Region, Success));

      -- A packet should NOT have been automatically dumped.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Success));
   end Test_No_Dump_On_Change;

   overriding procedure Test_Full_Queue (Self : in out Instance) is
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create maximum size parameter to fill queue.
      Param_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 3, Buffer_Length => Parameter_Types.Parameter_Buffer_Length_Type'Last), Buffer => [0 => 0, 1 => 17, others => 0]);
      Cmd : Command.T;
      -- Create a memory region that will hold the parameter table data.
      Memory : aliased Basic_Types.Byte_Array (0 .. Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length - 1) := [others => 0];
      Region : constant Memory_Region.T := (Address => Memory'Address + Crc_16.Crc_16_Type'Length, Length => Memory'Length);
   begin
      -- Send 3 commands to fill up queue.
      pragma Assert (T.Commands.Update_Parameter (Param_Entry, Cmd) = Success);
      Cmd.Header.Arg_Buffer_Length := Cmd.Arg_Buffer'Length;
      T.Command_T_Send (Cmd);
      T.Command_T_Send (Cmd);
      T.Command_T_Send (Cmd);

      -- OK the next command should overflow the queue.
      T.Expect_Command_T_Send_Dropped := True;
      T.Command_T_Send (Cmd);

      -- Make sure event thrown:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Command_Dropped_History.Get_Count, 1);
      Command_Header_Assert.Eq (T.Command_Dropped_History.Get (1), Cmd.Header);

      -- Send the memory region to the component with a get request, should
      -- overflow queue.
      T.Expect_Parameters_Memory_Region_T_Send_Dropped := True;
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Get_Copy));

      -- Make sure event thrown:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Memory_Region_Dropped_History.Get_Count, 1);
      Parameters_Memory_Region_Assert.Eq (T.Memory_Region_Dropped_History.Get (1), (Region => Region, Operation => Get_Copy));

      -- Make sure the memory location was released with the proper status:
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Dropped));
   end Test_Full_Queue;

   overriding procedure Test_Invalid_Command (Self : in out Instance) is
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      Cmd : Command.T := T.Commands.Dump_Parameters;
   begin
      -- Make the command invalid by modifying its length.
      Cmd.Header.Arg_Buffer_Length := 22;

      -- Send bad command and expect bad response:
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Dump_Parameters_Id, Status => Length_Error));

      -- Make sure some events were thrown:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Invalid_Command_Received_History.Get_Count, 1);
      Invalid_Command_Info_Assert.Eq (T.Invalid_Command_Received_History.Get (1), (Id => T.Commands.Get_Dump_Parameters_Id, Errant_Field_Number => Interfaces.Unsigned_32'Last, Errant_Field => [0, 0, 0, 0, 0, 0, 0, 22]));
   end Test_Invalid_Command;

   overriding procedure Test_Update_Parameter_Validation_Error (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      use Parameter_Enums.Parameter_Table_Update_Status;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Entry 2 is Component_A's 16-bit parameter. This value fails that component's validation.
      Invalid_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 2, Buffer_Length => 2), Buffer => [0 => 16#DE#, 1 => 16#AD#, others => 0]);
      -- Entry 0 is Component_A's 32-bit parameter.
      Valid_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 0, Buffer_Length => 4), Buffer => [0 => 0, 1 => 0, 2 => 0, 3 => 99, others => 0]);
      Cmd : Command.T;
      Pkt : Packet.T;
   begin
      -- Send a command with a value that stages fine but fails the component's validation:
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (Invalid_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (1), (Operation => Validate, Status => Validation_Error, Component_Id => 1));
      Boolean_Assert.Eq (T.Parameter_Discard_Failed_History.Is_Empty, True);

      -- Nothing was applied, so no packet and no data product:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 0);
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 0);

      -- Update a different parameter of the same component. This must apply only the new
      -- value, not the one rejected above.
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (Valid_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 4);
      Natural_Assert.Eq (T.Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Finished_Dumping_Parameters_History.Get_Count, 1);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 0));
      T.Component_A.Apply_Parameters;

      -- Check the dumped packet. The 16-bit parameter still holds its default.
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 15),
         Component_B_Parameter_I32 => (Value => -56)
      )));

      -- Check data product:
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Table_Status_History.Get_Count, 1);
      Packed_Table_Operation_Status_Assert.Eq (T.Table_Status_History.Get (1), (
         Active_Table_Version_Number => 0.0,
         Active_Table_Update_Time => 0,
         Active_Table_Crc => [0, 0],
         Last_Table_Operation_Status => Individual_Parameter_Modified
      ));

      -- Reject the value again, this time with the component refusing the discard that follows:
      T.Component_A.Override_Parameter_Return (Status => Id_Error, Length => 0, Only_On_Discard => True);
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (Invalid_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 3);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (3), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Failure));
      T.Component_A.Disable_Parameter_Return_Override;

      -- Check events:
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 6);
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 2);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (2), (Operation => Validate, Status => Validation_Error, Component_Id => 1));
      Natural_Assert.Eq (T.Parameter_Discard_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Discard_Failed_History.Get (1), (Operation => Discard, Status => Id_Error, Component_Id => 1));

      -- Still nothing new applied:
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);
   end Test_Update_Parameter_Validation_Error;

   overriding procedure Test_Abandoned_Table_Discarded (Self : in out Instance) is
      use Parameter_Enums.Parameter_Update_Status;
      use Parameter_Enums.Parameter_Operation_Type;
      use Parameter_Enums.Parameter_Table_Update_Status;
      use Parameter_Enums.Parameter_Table_Operation_Type;
      T : Component.Parameters.Implementation.Tester.Instance_Access renames Self.Tester;
      -- Create a memory region that holds a parameter table that changes every value.
      Table : aliased Test_Parameter_Table_Record.Serialization.Byte_Array :=
         Test_Parameter_Table_Record.Serialization.To_Byte_Array
            ((Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 1.0), Component_A_Parameter_I32 => (Value => 99), Component_C_The_Tick => ((3, 2), 8), Component_A_Parameter_U16 => (Value => 19), Component_B_Parameter_U16 => (Value => 12),
               Component_B_Parameter_I32 => (Value => -22)));
      Crc : constant Crc_16.Crc_16_Type := Crc_16.Compute_Crc_16 (Table (Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Crc_Section_Length .. Table'Last));
      Region : constant Memory_Region.T := (Address => Table'Address + Crc_16.Crc_16_Type'Length, Length => Test_Parameter_Table_Record.Serialization.Serialized_Length - Crc_16.Crc_16_Type'Length);
      -- Entries 3 and 4 are Component_B's 16-bit and 32-bit parameters.
      B_U16_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 3, Buffer_Length => 2), Buffer => [0 => 0, 1 => 17, others => 0]);
      B_I32_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 4, Buffer_Length => 4), Buffer => [0 => 0, 1 => 0, 2 => 0, 3 => 33, others => 0]);
      -- Entries 0 and 1 are Component_A's 32-bit parameter and Component_C's tick.
      A_I32_Entry : constant Parameter_Table_Entry.T := (Header => (Id => 0, Buffer_Length => 4), Buffer => [0 => 0, 1 => 0, 2 => 0, 3 => 44, others => 0]);
      C_Tick_Entry : Parameter_Table_Entry.T := (Header => (Id => 1, Buffer_Length => Tick.Size_In_Bytes), Buffer => [others => 0]);
      Cmd : Command.T;
      Pkt : Packet.T;
   begin
      -- Set the CRC:
      Table (Table'First + Crc_16.Crc_16_Type'Length .. Table'First + Crc_16.Crc_16_Type'Length + Parameter_Table_Header.Size_In_Bytes - 1) := Parameter_Table_Header.Serialization.To_Byte_Array ((Crc_Table => Crc, Version => 1.0));
      C_Tick_Entry.Buffer (0 .. Tick.Size_In_Bytes - 1) := Tick.Serialization.To_Byte_Array (((4, 5), 6));

      -- Validate the table without applying it. Every component now holds the table's values staged.
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Validate));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 2);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Validate_History.Get (1), (Region, Success));
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (1), (Region, Success));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 1);

      -- Update one of Component_B's parameters by command. Only that value may change.
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (B_U16_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 1);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (1), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 5);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 1);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (1), (Id => 3));
      T.Component_B.Apply_Parameters;
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Pkt := T.Packet_T_Recv_Sync_History.Get (1);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
         Component_B_Parameter_I32 => (Value => -56)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 2);

      -- Upload the table with Component_A rejecting it at validation. The upload fails and
      -- every component discards what was staged.
      T.Component_A.Override_Parameter_Return (Status => Validation_Error, Length => 0, Only_On_Validate => True);
      T.Parameters_Memory_Region_T_Send ((Region => Region, Operation => Set));
      Natural_Assert.Eq (T.Dispatch_All, 1);
      T.Component_A.Disable_Parameter_Return_Override;
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 8);
      Natural_Assert.Eq (T.Parameter_Validation_Failed_History.Get_Count, 1);
      Parameter_Component_Operation_Status_Assert.Eq (T.Parameter_Validation_Failed_History.Get (1), (Operation => Validate, Status => Validation_Error, Component_Id => 1));
      Boolean_Assert.Eq (T.Parameter_Discard_Failed_History.Is_Empty, True);
      Natural_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get_Count, 1);
      Parameters_Memory_Region_Release_Assert.Eq (T.Finished_Parameter_Table_Update_History.Get (1), (Region, Parameter_Error));
      Natural_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get_Count, 2);
      Parameters_Memory_Region_Release_Assert.Eq (T.Parameters_Memory_Region_Release_T_Recv_Sync_History.Get (2), (Region, Parameter_Error));
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 1);
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 3);

      -- Update Component_B's other parameter by command. Component_B passed validation during the
      -- failed upload, but its share of that table must not come along.
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (B_I32_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 2);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (2), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 11);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 2);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (2), (Id => 4));
      T.Component_B.Apply_Parameters;
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 2);
      Pkt := T.Packet_T_Recv_Sync_History.Get (2);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => -56), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
         Component_B_Parameter_I32 => (Value => 33)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 4);

      -- Component_A rejected the upload and Component_C passed it. Neither may carry its share
      -- of that table along with a later single update.
      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (A_I32_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 3);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (3), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 14);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 3);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (3), (Id => 0));
      T.Component_A.Apply_Parameters;
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 3);
      Pkt := T.Packet_T_Recv_Sync_History.Get (3);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 44), Component_C_The_Tick => ((1, 2), 3), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
         Component_B_Parameter_I32 => (Value => 33)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 5);

      Ser_Status_Assert.Eq (T.Commands.Update_Parameter (C_Tick_Entry, Cmd), Success);
      T.Command_T_Send (Cmd);
      Natural_Assert.Eq (T.Dispatch_All, 1);
      Natural_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get_Count, 4);
      Command_Response_Assert.Eq (T.Command_Response_T_Recv_Sync_History.Get (4), (Source_Id => 0, Registration_Id => 0, Command_Id => T.Commands.Get_Update_Parameter_Id, Status => Success));
      Natural_Assert.Eq (T.Event_T_Recv_Sync_History.Get_Count, 17);
      Natural_Assert.Eq (T.Parameter_Update_Success_History.Get_Count, 4);
      Parameter_Table_Entry_Id_Assert.Eq (T.Parameter_Update_Success_History.Get (4), (Id => 1));
      Natural_Assert.Eq (T.Packet_T_Recv_Sync_History.Get_Count, 4);
      Pkt := T.Packet_T_Recv_Sync_History.Get (4);
      Natural_Assert.Eq (Pkt.Header.Buffer_Length, Test_Parameter_Table_Record.Size_In_Bytes);
      Byte_Array_Assert.Eq (Pkt.Buffer (0 .. Pkt.Header.Buffer_Length - 1), Expected_Table_Bytes ((
         Crc_Calculated => [0, 0], Header => (Crc_Table => [0, 0], Version => 0.0), Component_A_Parameter_I32 => (Value => 44), Component_C_The_Tick => ((4, 5), 6), Component_A_Parameter_U16 => (Value => 15), Component_B_Parameter_U16 => (Value => 17),
         Component_B_Parameter_I32 => (Value => 33)
      )));
      Natural_Assert.Eq (T.Data_Product_T_Recv_Sync_History.Get_Count, 6);
   end Test_Abandoned_Table_Discarded;

   -- This unit test tests that a parameter table that sets its ID in its model
   -- keeps that ID, and that a table that sets none is assigned the lowest ID that
   -- no table has set.
   overriding procedure Test_Table_Id_Assignment (Self : in out Instance) is
      Ignore_Self : Instance renames Self;
   begin
      -- The test parameter table sets ID 1 in its model:
      Natural_Assert.Eq (Natural (Test_Parameter_Table.Parameter_Table_Id), 1);
      -- The second parameter table sets no ID. It sorts first by name, so it
      -- would take ID 1 if the test parameter table had not set it:
      Natural_Assert.Eq (Natural (Second_Parameter_Table.Parameter_Table_Id), 2);
   end Test_Table_Id_Assignment;

end Parameters_Tests.Implementation;
