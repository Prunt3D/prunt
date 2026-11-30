--  Part of the Prunt Motion Controller
--
--  Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
--
--  Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
--  documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
--  rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
--  permit persons to whom the Software is furnished to do so, subject to the following conditions:
--
--  The above copyright notice and this permission notice (including the next paragraph) shall be included in all
--  copies or substantial portions of the Software.
--
--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
--  THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
--  TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
--  SOFTWARE.
--------------------------------------------------

with Ada.Unchecked_Conversion;
with Interfaces;
with Prunt.JSON;              use Prunt.JSON;
with Trendy_Test;             use Trendy_Test;
with VSS.Strings.Conversions; use VSS.Strings.Conversions;

package body Prunt.Status_Manager.Test is

   pragma Extensions_Allowed (On);

   function To_Dimensionless is new Ada.Unchecked_Conversion (Interfaces.Unsigned_64, Dimensionless);
   function To_Atomic is new Ada.Unchecked_Conversion (Interfaces.Unsigned_64, Atomic_Dimensionless);

   Positive_Infinity : constant Interfaces.Unsigned_64 := 16#7FF0_0000_0000_0000#;
   Negative_Infinity : constant Interfaces.Unsigned_64 := 16#FFF0_0000_0000_0000#;
   Quiet_NaN         : constant Interfaces.Unsigned_64 := 16#7FF8_0000_0000_0000#;

   procedure Test_Non_Finite_Reals_Are_Written_As_Null (T : in out Trendy_Test.Operation'Class) is
      pragma Validity_Checks (Off);
      --  The development profile checks that each float it copies is finite, which would stop the values below before
      --  they reach the status manager. The release profile has no such checks, and an overflow there stores an
      --  infinity.

      Real : constant Status_Value := (Kind => Real_Kind, Unit => "", Description => "", Condition => "");
   begin
      T.Register;

      declare
         Status : constant Status_Data_Collection :=
           Build_Collection
             (["Module" =>
                 Status_Group_Maps.Map'
                   ["Group" => Status_Value_Maps.Map'["Ordinary" => Real, "Lock-free" => Real, "Late" => Real]]]);

         Emitter : constant Status_Emitter := Status.Get_Emitter ("Module");
         Setter  : constant Lock_Free_Dimensionless_Setter := Emitter.Get_Lock_Free_Setter ("Group", "Lock-free");

         function Field (Key : Virtual_String) return JSON_Value;
         --  Parse a snapshot of Status, failing T if it is not JSON, and return the value of Key in it.

         function Field (Key : Virtual_String) return JSON_Value is
            Text   : constant Virtual_String := Status.JSON_Data;
            Result : constant Read_Result := Read (Text);
         begin
            T.Assert (Result.Success, "the status snapshot is not JSON: " & To_UTF_8_String (Text));
            return Result.Value.Get ("Module").Get ("Group").Get (Key);
         end Field;
      begin
         Emitter.Set_Value ("Group", "Ordinary", To_Dimensionless (Positive_Infinity));
         Atomic_Dimensionless_Shared_Pointers.Unchecked_Get (Setter.Internal).all := To_Atomic (Negative_Infinity);
         Emitter.Set_Value ("Group", "Late", To_Dimensionless (Quiet_NaN));

         T.Assert (Field ("Ordinary").Kind = JSON_Null_Type);
         T.Assert (Field ("Lock-free").Kind = JSON_Null_Type);
         T.Assert (Field ("Late").Kind = JSON_Null_Type);

         Atomic_Dimensionless_Shared_Pointers.Unchecked_Get (Setter.Internal).all := To_Atomic (Quiet_NaN);
         T.Assert (Field ("Lock-free").Kind = JSON_Null_Type);

         --  A value written as null starts a lock-free setter taken for it at zero, as a value never set does.
         declare
            Late_Setter : constant Lock_Free_Dimensionless_Setter := Emitter.Get_Lock_Free_Setter ("Group", "Late");
         begin
            T.Assert (Dimensionless'(Field ("Late").Get) = 0.0);

            Set_Value (Late_Setter, 2.5);
            T.Assert (Dimensionless'(Field ("Late").Get) = 2.5);
         end;

         --  Finite values written later are numbers again.
         Emitter.Set_Value ("Group", "Ordinary", 1.5);
         Set_Value (Setter, -3.0);
         T.Assert (Dimensionless'(Field ("Ordinary").Get) = 1.5);
         T.Assert (Dimensionless'(Field ("Lock-free").Get) = -3.0);
      end;
   end Test_Non_Finite_Reals_Are_Written_As_Null;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return [Test_Non_Finite_Reals_Are_Written_As_Null'Access];
   end All_Tests;

end Prunt.Status_Manager.Test;
