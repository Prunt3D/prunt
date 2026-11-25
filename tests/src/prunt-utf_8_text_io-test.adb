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

with Ada.Streams;
with Ada.Text_IO.Text_Streams;
with Trendy_Test; use Trendy_Test;
with VSS.Strings.Conversions;

package body Prunt.UTF_8_Text_IO.Test is

   pragma Extensions_Allowed (On);

   use type Ada.Streams.Stream_Element_Array;

   function Written_Bytes (Form : String; Item : String) return Ada.Streams.Stream_Element_Array;
   --  Return the bytes which Put_Line writes for Item to a temporary file created with Form.

   function Written_Bytes (Form : String; Item : String) return Ada.Streams.Stream_Element_Array is
      File   : Ada.Text_IO.File_Type;
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 64);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Form => Form);
      Put_Line (File, Item);
      Ada.Text_IO.Reset (File, Ada.Text_IO.In_File);
      Ada.Streams.Read (Ada.Text_IO.Text_Streams.Stream (File).all, Buffer, Last);
      Ada.Text_IO.Close (File);
      return Buffer (1 .. Last);
   end Written_Bytes;

   function Image (Bytes : Ada.Streams.Stream_Element_Array) return String;
   --  Return Bytes as space-separated hexadecimal pairs.

   function Image (Bytes : Ada.Streams.Stream_Element_Array) return String is
      Digits_Of : constant String := "0123456789ABCDEF";
      Result    : String (1 .. 3 * Bytes'Length) := [others => ' '];
      Position  : Positive := 1;
   begin
      for B of Bytes loop
         Result (Position) := Digits_Of (Natural (B) / 16 + 1);
         Result (Position + 1) := Digits_Of (Natural (B) mod 16 + 1);
         Position := @ + 3;
      end loop;
      return Result;
   end Image;

   --  The thermistor status log ends in " °C". Ada.Text_IO.Put_Line on a UTF-8 file wrote its degree sign as
   --  C3 82 C2 B0.
   Degrees_Celsius : constant String := VSS.Strings.Conversions.To_UTF_8_String ("20 °C");
   Expected        : constant Ada.Streams.Stream_Element_Array :=
     [16#32#, 16#30#, 16#20#, 16#C2#, 16#B0#, 16#43#, 16#0A#];

   procedure Test_UTF_8_Encoding_Method (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Actual : constant Ada.Streams.Stream_Element_Array := Written_Bytes ("WCEM=8", Degrees_Celsius);
      T.Assert (Actual = Expected, "Wrote " & Image (Actual) & ", expected " & Image (Expected));
   end Test_UTF_8_Encoding_Method;

   procedure Test_Brackets_Encoding_Method (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Actual : constant Ada.Streams.Stream_Element_Array := Written_Bytes ("WCEM=b", Degrees_Celsius);
      T.Assert (Actual = Expected, "Wrote " & Image (Actual) & ", expected " & Image (Expected));
   end Test_Brackets_Encoding_Method;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return [Test_UTF_8_Encoding_Method'Access, Test_Brackets_Encoding_Method'Access];
   end All_Tests;

end Prunt.UTF_8_Text_IO.Test;
