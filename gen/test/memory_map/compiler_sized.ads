with Interfaces;

-- A record that has no model, so only the compiler knows its size.
package Compiler_Sized is

   type T is record
      A : Interfaces.Unsigned_8;
      B : Interfaces.Unsigned_32;
   end record;

end Compiler_Sized;
