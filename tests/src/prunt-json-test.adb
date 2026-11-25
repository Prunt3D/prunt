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

with Ada.Exceptions;
with Ada.Strings.Fixed;
with Trendy_Test;             use Trendy_Test;
with VSS.Strings;             use VSS.Strings;
with VSS.Strings.Conversions; use VSS.Strings.Conversions;

package body Prunt.JSON.Test is

   pragma Extensions_Allowed (On);

   Grinning_Face     : constant Wide_Wide_Character := Wide_Wide_Character'Val (16#1_F600#);
   Highest_Character : constant Wide_Wide_Character := Wide_Wide_Character'Val (16#10_FFFF#);
   E_Acute           : constant Wide_Wide_Character := Wide_Wide_Character'Val (16#E9#);

   Huge_Integer : constant String := [1 .. 400 => '9'];
   --  Too large for Long_Long_Integer and for the Long_Float fallback.

   procedure Test_Equal_Arrays_With_Aliased_Strings (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Shared : constant JSON_Value := Create ("x");

      Left_Array  : JSON_Array;
      Right_Array : JSON_Array;
      Other_Array : JSON_Array;

      Append (Left_Array, Shared);
      Append (Right_Array, Create ("x"));
      Append (Other_Array, Create ("y"));

      Left  : constant JSON_Value := Create (Left_Array);
      Right : constant JSON_Value := Create (Right_Array);
      Other : constant JSON_Value := Create (Other_Array);

      T.Assert (Left = Right);
      T.Assert (Right = Left);
      T.Assert (Left /= Other);
   end Test_Equal_Arrays_With_Aliased_Strings;

   procedure Test_Equal_Objects_With_Aliased_Strings (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Shared : constant JSON_Value := Create ("x");
      Left   : constant JSON_Value := Create_Object;
      Right  : constant JSON_Value := Create_Object;
      Other  : constant JSON_Value := Create_Object;

      Left.Set_Field ("Field", Shared);
      Right.Set_Field ("Field", Create ("x"));
      Other.Set_Field ("Field", Create ("y"));

      T.Assert (Left = Right);
      T.Assert (Right = Left);
      T.Assert (Left /= Other);
   end Test_Equal_Objects_With_Aliased_Strings;

   procedure Test_Equal_Strings_With_Different_Alias_Counts (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      A : constant JSON_Value := Create ("x");
      B : constant JSON_Value := A;
      C : constant JSON_Value := Create ("x");
      D : constant JSON_Value := Create ("y");

      T.Assert (A = B);
      T.Assert (A = C);
      T.Assert (C = A);
      T.Assert (B = C);
      T.Assert (A /= D);
   end Test_Equal_Strings_With_Different_Alias_Counts;

   procedure Test_Lower_Case_Surrogate_Pair (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Value : constant JSON_Value := Read (Virtual_String'("{""k"":""a\ud83d\ude00b""}"));
      begin
         T.Assert (Virtual_String'(Value.Get ("k")) = To_Virtual_String ("a" & Grinning_Face & "b"));
      end;
   end Test_Lower_Case_Surrogate_Pair;

   procedure Test_Non_BMP_Round_Trip (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Text     : constant Virtual_String :=
           To_Virtual_String ("Printer " & Grinning_Face & " " & E_Acute & Highest_Character);
         Original : constant JSON_Value := Create_Object;
      begin
         Original.Set_Field ("Name", Text);
         Original.Set_Field (Text, "Value");

         declare
            Written   : constant String := To_UTF_8_String (Write (Original));
            Read_Back : constant JSON_Value := Read (To_Virtual_String (Written));
         begin
            T.Assert (Ada.Strings.Fixed.Index (Written, "\uD83D\uDE00") > 0, "Should escape U+1F600 as a pair");
            T.Assert (Ada.Strings.Fixed.Index (Written, "\uDBFF\uDFFF") > 0, "Should escape U+10FFFF as a pair");
            T.Assert (Ada.Strings.Fixed.Index (Written, "\u00E9") > 0, "Should escape U+00E9 as one unit");
            T.Assert (Virtual_String'(Read_Back.Get ("Name")) = Text, "String value should round trip");
            T.Assert (Read_Back.Has_Field (Text), "Object key should round trip");
            T.Assert (Virtual_String'(Read_Back.Get (Text)) = "Value");
         end;
      end;
   end Test_Non_BMP_Round_Trip;

   procedure Test_Unpaired_Surrogates_Rejected (T : in out Trendy_Test.Operation'Class) is
      procedure Check (Document : String) is
         Result : constant Read_Result := Read (To_Virtual_String (Document));
      begin
         T.Assert (not Result.Success, "Should reject " & Document);
      end Check;
   begin
      T.Register;

      Check ("{""k"":""\ud83d""}");
      Check ("{""k"":""\ud83dx""}");
      Check ("{""k"":""\ud83d\n""}");
      Check ("{""k"":""\ud83d\u0041""}");
      Check ("{""k"":""\ud83d\ud83d""}");
      Check ("{""k"":""\ude00""}");
      Check ("{""\ud83d"":1}");
   end Test_Unpaired_Surrogates_Rejected;

   procedure Expect_Out_Of_Range
     (T : in out Trendy_Test.Operation'Class; Text : String; Line : Natural; Column : Natural)
   is
      --  Line and Column are where the error is reported: the last character of the number.
      Label  : constant String := Text (Text'First .. Integer'Min (Text'Last, Text'First + 39));
      Result : Read_Result;
   begin
      begin
         Result := Read (VSS.Strings.Conversions.To_Virtual_String (Text));
      exception
         when E : others =>
            T.Assert (False, "Read raised for " & Label & ": " & Ada.Exceptions.Exception_Information (E));
            return;
      end;

      T.Assert (not Result.Success, "Read accepted " & Label);
      if not Result.Success then
         T.Assert
           (Result.Error.Message = "number out of range",
            "Unexpected message for "
            & Label
            & ": "
            & VSS.Strings.Conversions.To_UTF_8_String (Result.Error.Message));
         T.Assert
           (Result.Error.Line = Line and then Result.Error.Column = Column,
            "Unexpected position for " & Label & ":" & Result.Error.Line'Image & ":" & Result.Error.Column'Image);
      end if;
   end Expect_Out_Of_Range;

   procedure Test_Out_Of_Range_Integers_Are_Parse_Errors (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Expect_Out_Of_Range (T, Huge_Integer, 1, 400);
      Expect_Out_Of_Range (T, "-" & Huge_Integer, 1, 401);
      Expect_Out_Of_Range (T, "{""x"": [" & Huge_Integer & "]}", 1, 407);
   end Test_Out_Of_Range_Integers_Are_Parse_Errors;

   procedure Test_Out_Of_Range_Numbers_Are_Parse_Errors (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Expect_Out_Of_Range (T, "1e9999", 1, 6);
      Expect_Out_Of_Range (T, "-1E+400", 1, 7);
      Expect_Out_Of_Range (T, "1.8e308", 1, 7);
      Expect_Out_Of_Range (T, "{""x"":1e9999}", 1, 11);
      Expect_Out_Of_Range (T, "[1, {""a"": [2, ""s"", -1e9999]}, 3]", 1, 26);
      Expect_Out_Of_Range (T, "{""a"": {""b"":" & ASCII.LF & "  1e9999}}", 2, 8);
   end Test_Out_Of_Range_Numbers_Are_Parse_Errors;

   procedure Test_Representable_Extremes_Still_Parse (T : in out Trendy_Test.Operation'Class) is

      function Parse (Text : String) return JSON_Value is
         Result : constant Read_Result := Read (VSS.Strings.Conversions.To_Virtual_String (Text));
      begin
         T.Assert (Result.Success, "Read rejected " & Text);
         return (if Result.Success then Result.Value else Create);
      end Parse;

      Value : JSON_Value;
   begin
      T.Register;

      --  Underflow rounds to zero rather than failing, as in other JSON parsers.
      Value := Parse ("1e-9999");
      T.Assert (Value.Kind = JSON_Float_Type and then Long_Float'(Value.Get) = 0.0);

      Value := Parse ("1.7976931348623157e308");
      T.Assert (Value.Kind = JSON_Float_Type and then Long_Float'(Value.Get) = Long_Float'Last);

      Value := Parse ("-1.7976931348623157e308");
      T.Assert (Value.Kind = JSON_Float_Type and then Long_Float'(Value.Get) = Long_Float'First);

      --  Integers too large for Long_Long_Integer still fall back to Long_Float.
      Value := Parse ("{""x"": 123456789012345678901234567890}");
      T.Assert (Value.Kind = JSON_Object_Type and then Value.Get ("x").Kind = JSON_Float_Type);
      T.Assert (abs (Long_Float'(Value.Get ("x").Get) - 1.234_567_890_123_456_789E29) <= 1.0E15);

      Value := Parse ("[9223372036854775807, -9223372036854775808]");
      declare
         Items : constant JSON_Array := Value.Get_Array;
      begin
         T.Assert (Long_Long_Integer'(Get (Items, 1).Get) = Long_Long_Integer'Last);
         T.Assert (Long_Long_Integer'(Get (Items, 2).Get) = Long_Long_Integer'First);
      end;
   end Test_Representable_Extremes_Still_Parse;

   procedure Test_Written_Floats_Read_Back (T : in out Trendy_Test.Operation'Class) is
      function Sum (Left, Right : Long_Float) return Long_Float
      is (Left + Right);
      --  Not static, so the sum is rounded as at run time.

      Values : constant array (Positive range <>) of Long_Float :=
        [Long_Float'Last, Long_Float'First, 1.0 / 3.0, Sum (0.1, 0.2), -2.0 / 3.0, 1.0E-300 / 7.0, 0.1, 40.0];
   begin
      T.Register;

      for Value of Values loop
         declare
            Text   : constant Virtual_String := Write (Create (Value));
            Result : constant Read_Result := Read (Text);
         begin
            T.Assert (Result.Success, "Read rejected the written " & To_UTF_8_String (Text));
            T.Assert
              (Result.Success and then Long_Float'(Result.Value.Get) = Value,
               "the written " & To_UTF_8_String (Text) & " does not read back as" & Value'Image);
         end;
      end loop;

      --  A value which Long_Float'Image gives exactly keeps that form.
      T.Assert (Write (Create (Long_Float'(40.0))) = "4.00000000000000E+01");
   end Test_Written_Floats_Read_Back;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Equal_Arrays_With_Aliased_Strings'Access,
         Test_Equal_Objects_With_Aliased_Strings'Access,
         Test_Equal_Strings_With_Different_Alias_Counts'Access,
         Test_Lower_Case_Surrogate_Pair'Access,
         Test_Non_BMP_Round_Trip'Access,
         Test_Unpaired_Surrogates_Rejected'Access,
         Test_Out_Of_Range_Numbers_Are_Parse_Errors'Access,
         Test_Out_Of_Range_Integers_Are_Parse_Errors'Access,
         Test_Representable_Extremes_Still_Parse'Access,
         Test_Written_Floats_Read_Back'Access];
   end All_Tests;

end Prunt.JSON.Test;
