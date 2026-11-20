-- Types shared by every instantiation of Double_Buffer_Store.
package Double_Buffer_Store_Types with SPARK_Mode => On is

   -- The two copies a double buffered store keeps:
   type Copy_Type is (Copy_A, Copy_B);

end Double_Buffer_Store_Types;
