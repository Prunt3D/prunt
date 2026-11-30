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

package body Prunt_Thermal_Programs
  with SPARK_Mode => On
is

   function Uses_B (Op : Operation) return Boolean
   is (Op /= Copy);
   --  Return whether Op reads its B operand.

   function Uses_C (Op : Operation) return Boolean
   is (Op in Multiply_Add | Clamp | Select_Less);
   --  Return whether Op reads its C operand.

   function Is_Valid (P : Program) return Boolean is
   begin
      if Slot_Count (P.Inputs) > P.Last_Constant
        or else P.Last_Constant > P.Slots
        or else P.Duty > P.Slots
        or else P.Fault > P.Slots
      then
         return False;
      end if;

      for S in Slot_Count (P.Inputs) + 1 .. P.Slots loop
         if not (P.Initial (S) in Bounded_Value) then
            return False;
         end if;
      end loop;

      for Ins of P.Code loop
         if Ins.Target <= P.Last_Constant
           or else Ins.Target > P.Slots
           or else Ins.A > P.Slots
           or else (Uses_B (Ins.Op) and then Ins.B > P.Slots)
           or else (Uses_C (Ins.Op) and then Ins.C > P.Slots)
         then
            return False;
         end if;
      end loop;

      return True;
   end Is_Valid;

   procedure Describe_Fault (Code : Fault_Code) is
   begin
      case Code is
         when No_Fault           =>
            Put ("No fault.");

         when Input_Out_Of_Range =>
            Put ("A heater control program input was not a valid number.");

         when Arithmetic_Fault   =>
            Put ("A heater control program divided by zero or computed a value out of range.");

         when Model_Departure    =>
            Put
              ("The measured temperature departed from the heater's thermal model for too long. Check that the "
               & "thermistor is seated in the heater block, that the heater block's sock is in place and that nothing "
               & "is touching the block, or tune the model again.");

         when others             =>
            Put ("A heater control program reported fault code");
            Put (Fault_Code'Image (Code));
            Put (".");
      end case;
   end Describe_Fault;

   procedure Load (P : Program; M : out Machine) is
   begin
      M := (Values => [others => 0.0]);
      for S in Slot_Count (P.Inputs) + 1 .. P.Slots loop
         pragma Loop_Invariant (Is_Bounded (M));
         if P.Initial (S)'Valid and then P.Initial (S) in Bounded_Value then
            M.Values (S) := P.Initial (S);
         end if;
      end loop;
   end Load;

   procedure Run_Frame (P : Program; M : in out Machine; Inputs : Input_Values; Result : out Frame_Result) is
   begin
      Result := (Duty => 0.0, Fault => No_Fault);

      for I in P.Sources'Range loop
         pragma Loop_Invariant (Is_Bounded (M) and then Result = (Duty => 0.0, Fault => No_Fault));
         if Inputs (I)'Valid and then Inputs (I) in Bounded_Value then
            M.Values (Slot_Index (I)) := Inputs (I);
         else
            Result.Fault := Input_Out_Of_Range;
            return;
         end if;
      end loop;

      for Ins of P.Code loop
         pragma Loop_Invariant (Is_Bounded (M) and then Result = (Duty => 0.0, Fault => No_Fault));
         declare
            A : constant Bounded_Value := M.Values (Ins.A);
            B : constant Bounded_Value := M.Values (Ins.B);
            C : constant Bounded_Value := M.Values (Ins.C);
            R : Value;
         begin
            case Ins.Op is
               when Copy         =>
                  R := A;

               when Add          =>
                  R := A + B;

               when Subtract     =>
                  R := A - B;

               when Multiply     =>
                  R := A * B;

               when Divide       =>
                  if abs B < Smallest_Divisor then
                     Result.Fault := Arithmetic_Fault;
                     return;
                  end if;
                  R := A / B;

               when Multiply_Add =>
                  declare
                     Product : constant Value := A * B;
                  begin
                     R := Product + C;
                  end;

               when Minimum      =>
                  R := Value'Min (A, B);

               when Maximum      =>
                  R := Value'Max (A, B);

               when Clamp        =>
                  R := Value'Min (Value'Max (A, B), C);

               when Select_Less  =>
                  R := (if A < B then C else M.Values (Ins.Target));
            end case;

            if R in Bounded_Value then
               M.Values (Ins.Target) := R;
            else
               Result.Fault := Arithmetic_Fault;
               return;
            end if;
         end;
      end loop;

      if P.Fault /= 0 then
         declare
            Code : constant Bounded_Value := M.Values (P.Fault);
         begin
            if Code >= 0.5 then
               Result.Fault :=
                 (if Code >= Value (Maximum_Fault_Code) - 0.5 then Maximum_Fault_Code else Fault_Code (Code));
               return;
            end if;
         end;
      end if;

      Result.Duty := Value'Min (Value'Max (M.Values (P.Duty), 0.0), 1.0);
   end Run_Frame;

end Prunt_Thermal_Programs;
