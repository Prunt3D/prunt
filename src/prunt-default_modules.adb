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

with Ada.Numerics.Generic_Elementary_Functions;

package body Prunt.Default_Modules is

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   procedure Abandon_Worker (Worker : String) is
   begin
      Abandoned_Worker := True;
      raise Hardware_Communication_Error
        with
          Worker
          & " did not stop when its module was released and may still be running. Restart Prunt before starting"
          & " another run.";
   end Abandon_Worker;

   function Number_Image (Value : Dimensionless; Round_Up : Boolean := False) return String is
      Exponent : Integer;
      --  Of the first digit: Value is at least 10**Exponent and below 10**(Exponent + 1).
      Mantissa : Dimensionless;
      --  The four digits, as a whole number.
   begin
      --  Written as a negated comparison so that NaN takes this branch as well.
      if not (Value > 0.0 and then Value <= Dimensionless'Last) then
         return (if Value = 0.0 then "0" else Value'Image);
      end if;

      Exponent := Integer (Dimensionless'Floor (Dimensionless_Math.Log (Value, 10.0)));
      --  A power of ten with a whole exponent which is not negative is exact up to 10**22, so a value of four digits
      --  or fewer gives exactly those digits and rounding up leaves it alone.
      Mantissa := (if Exponent >= 3 then Value / 10.0**(Exponent - 3) else Value * 10.0**(3 - Exponent));
      Mantissa := (if Round_Up then Dimensionless'Ceiling (Mantissa) else Dimensionless'Rounding (Mantissa));
      if Round_Up
        and then Exponent in -19 .. 25
        and then (if Exponent >= 3 then Mantissa * 10.0**(Exponent - 3) else Mantissa / 10.0**(3 - Exponent)) < Value
      then
         --  The scaling rounded a value just above these digits down onto them, so the number shown would be read
         --  back below Value. With an exact power of ten, the product or quotient is the nearest binary value to the
         --  number shown, as reading it gives.
         Mantissa := Mantissa + 1.0;
      end if;
      if Mantissa >= 10_000.0 then
         Mantissa := Mantissa / 10.0;
         Exponent := Exponent + 1;
      elsif Mantissa < 1_000.0 then
         --  The logarithm was rounded up to a whole number.
         Mantissa := 1_000.0;
      end if;

      declare
         Image : constant String := Integer'Image (Integer (Mantissa));
         Four  : constant String (1 .. 4) := Image (Image'Last - 3 .. Image'Last);
         Last  : Natural := 4;
         --  The last of the four digits which is not a trailing zero, and at least the first.
      begin
         while Last > 1 and then Four (Last) = '0' loop
            Last := Last - 1;
         end loop;

         if Exponent in 0 .. 8 then
            --  All of the digits before the point, and those after it up to Last.
            declare
               Whole : constant String :=
                 (if Exponent <= 3 then Four (1 .. Exponent + 1) else Four & [1 .. Exponent - 3 => '0']);
            begin
               return (if Last > Exponent + 1 then Whole & "." & Four (Exponent + 2 .. Last) else Whole);
            end;
         elsif Exponent in -4 .. -1 then
            return "0." & [1 .. -Exponent - 1 => '0'] & Four (1 .. Last);
         else
            declare
               Exponent_Image : constant String := Integer'Image (abs Exponent);
            begin
               return
                 Four (1 .. 1)
                 & (if Last > 1 then "." & Four (2 .. Last) else "")
                 & (if Exponent < 0 then "E-" else "E")
                 & Exponent_Image (Exponent_Image'First + 1 .. Exponent_Image'Last);
            end;
         end if;
      end;
   end Number_Image;

end Prunt.Default_Modules;
