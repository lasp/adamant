with Basic_Types;
with Configuration;

-- Declaration of command id type. This ensures that
-- it is NOT just a naked natural, giving the compiler
-- more information to help find errors.
package Command_Types is
   -- Id type:
   type Command_Id is new Natural range 0 .. 65_535;
   subtype Command_Id_Base is Command_Id range 1 .. Command_Id'Last;
   type Command_Registration_Id is new Natural range 0 .. 65_535;
   type Command_Source_Id is new Natural range 0 .. 65_535;
   -- A command sent with this source ID gets no command response. A component
   -- uses it to command another component directly, without a command router
   -- in between to receive the response.
   No_Response_Source_Id : constant Command_Source_Id := Command_Source_Id'Last;
   -- The source IDs a command router assigns and routes command responses
   -- back to:
   subtype Routable_Command_Source_Id is Command_Source_Id range Command_Source_Id'First .. No_Response_Source_Id - 1;
   -- Length type:
   subtype Command_Arg_Buffer_Length_Type is Natural range 0 .. Configuration.Command_Buffer_Size;
   subtype Command_Arg_Buffer_Index_Type is Command_Arg_Buffer_Length_Type range 0 .. Command_Arg_Buffer_Length_Type'Last - 1;
   -- Buffer type:
   subtype Command_Arg_Buffer_Type is Basic_Types.Byte_Array (Command_Arg_Buffer_Index_Type);
end Command_Types;
