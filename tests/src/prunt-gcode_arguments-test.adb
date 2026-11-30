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

with Ada.Characters.Latin_1;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Trendy_Test; use Trendy_Test;
with VSS.Strings.Conversions;

package body Prunt.Gcode_Arguments.Test is

   pragma Extensions_Allowed (On);

   procedure Test_Consume_Arguments (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("G1 X10 Y20.5 Z""hello"" A");

      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Consume_Integer (Args, 'X') = 10);
      T.Assert (Consume_Float (Args, 'Y') = 20.5);
      T.Assert (Consume_String (Args, 'Z') = "hello");
      T.Assert (Consume_No_Value_Or_False (Args, 'A'));
   end Test_Consume_Arguments;

   procedure Test_Consume_Error_Already_Consumed_Float (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : Dimensionless := Consume_Float (Args, 'X')
      with Unreferenced;
      Val2 : Dimensionless := Consume_Float (Args, 'X')
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_Float;

   procedure Test_Consume_Error_Already_Consumed_Float_Or_Default (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0)
      with Unreferenced;
      Val2 : Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0)
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_Float_Or_Default;

   procedure Test_Consume_Error_Already_Consumed_Integer (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;
      Val2 : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_Integer;

   procedure Test_Consume_Error_Already_Consumed_Integer_Or_Default (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0)
      with Unreferenced;
      Val2 : Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0)
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_Integer_Or_Default;

   procedure Test_Consume_Error_Already_Consumed_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A");
      Val  : Boolean := Consume_No_Value_Or_False (Args, 'A')
      with Unreferenced;
      Val2 : Boolean := Consume_No_Value_Or_False (Args, 'A')
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_No_Value;

   procedure Test_Consume_Error_Already_Consumed_String (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T""a""");
      Val  : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;
      Val2 : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_String;

   procedure Test_Consume_Error_Already_Consumed_String_Or_Default (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T""a""");
      Val  : Virtual_String := Consume_String_Or_Default (Args, 'T', "")
      with Unreferenced;
      Val2 : Virtual_String := Consume_String_Or_Default (Args, 'T', "")
      with Unreferenced;

      T.Fail ("Consuming an argument twice should raise Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Consume_Error_Already_Consumed_String_Or_Default;

   procedure Test_Consume_Float_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X");
      Val  : Dimensionless := Consume_Float (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Float No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Float_Error_No_Value;

   procedure Test_Consume_Float_Error_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("Y1");
      Val  : Dimensionless := Consume_Float (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Float Non_Existent_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Float_Error_Non_Existent;

   procedure Test_Consume_Float_Error_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X""abc""");
      Val  : Dimensionless := Consume_Float (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Float String_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Float_Error_String_Kind;

   procedure Test_Consume_Float_Or_Default_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X");
      Val  : Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0)
      with Unreferenced;

      T.Fail ("Consume_Float_Or_Default No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Float_Or_Default_Error_No_Value;

   procedure Test_Consume_Float_Or_Default_Error_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X""abc""");
      Val  : Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0)
      with Unreferenced;

      T.Fail ("Consume_Float_Or_Default String_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Float_Or_Default_Error_String_Kind;

   procedure Test_Consume_Float_Or_Default_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10.5");
      Val  : constant Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0);

      T.Assert (Val = 10.5);
   end Test_Consume_Float_Or_Default_Float_Kind;

   procedure Test_Consume_Float_Or_Default_Integer_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : constant Dimensionless := Consume_Float_Or_Default (Args, 'X', 0.0);

      T.Assert (Val = 10.0);
   end Test_Consume_Float_Or_Default_Integer_Kind;

   procedure Test_Consume_Float_Or_Default_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("Y1");
      Val  : constant Dimensionless := Consume_Float_Or_Default (Args, 'X', 5.0);

      T.Assert (Val = 5.0);
   end Test_Consume_Float_Or_Default_Non_Existent;

   procedure Test_Consume_Integer_Error_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1.5");
      Val  : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Integer Float_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Error_Float_Kind;

   procedure Test_Consume_Integer_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X");
      Val  : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Integer No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Error_No_Value;

   procedure Test_Consume_Integer_Error_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("Y1");
      Val  : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Integer Non_Existent_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Error_Non_Existent;

   procedure Test_Consume_Integer_Error_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X""abc""");
      Val  : Argument_Integer := Consume_Integer (Args, 'X')
      with Unreferenced;

      T.Fail ("Consume_Integer String_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Error_String_Kind;

   procedure Test_Consume_Integer_Or_Default_Error_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1.5");
      Val  : Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0)
      with Unreferenced;

      T.Fail ("Consume_Integer_Or_Default Float_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Or_Default_Error_Float_Kind;

   procedure Test_Consume_Integer_Or_Default_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X");
      Val  : Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0)
      with Unreferenced;

      T.Fail ("Consume_Integer_Or_Default No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Or_Default_Error_No_Value;

   procedure Test_Consume_Integer_Or_Default_Error_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X""abc""");
      Val  : Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0)
      with Unreferenced;

      T.Fail ("Consume_Integer_Or_Default String_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_Integer_Or_Default_Error_String_Kind;

   procedure Test_Consume_Integer_Or_Default_Integer_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X10");
      Val  : constant Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 0);

      T.Assert (Val = 10);
   end Test_Consume_Integer_Or_Default_Integer_Kind;

   procedure Test_Consume_Integer_Or_Default_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("Y1");
      Val  : constant Argument_Integer := Consume_Integer_Or_Default (Args, 'X', 5);

      T.Assert (Val = 5);
   end Test_Consume_Integer_Or_Default_Non_Existent;

   procedure Test_Consume_No_Value_Or_False_Error_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("H1.0");
      Val  : Boolean := Consume_No_Value_Or_False (Args, 'H')
      with Unreferenced;

      T.Fail ("Consume_No_Value_Or_False Float_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_No_Value_Or_False_Error_Float_Kind;

   procedure Test_Consume_No_Value_Or_False_Error_Integer_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("H1");
      Val  : Boolean := Consume_No_Value_Or_False (Args, 'H')
      with Unreferenced;

      T.Fail ("Consume_No_Value_Or_False Integer_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_No_Value_Or_False_Error_Integer_Kind;

   procedure Test_Consume_No_Value_Or_False_Error_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("H""a""");
      Val  : Boolean := Consume_No_Value_Or_False (Args, 'H')
      with Unreferenced;

      T.Fail ("Consume_No_Value_Or_False String_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_No_Value_Or_False_Error_String_Kind;

   procedure Test_Consume_No_Value_Or_False_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("Y1");
      Val  : constant Boolean := Consume_No_Value_Or_False (Args, 'X');

      T.Assert (not Val);
   end Test_Consume_No_Value_Or_False_Non_Existent;

   procedure Test_Consume_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Args : Arguments := Parse_Arguments ("A");
      begin
         T.Assert (Consume_No_Value (Args, 'A'));

         begin
            if Consume_No_Value (Args, 'A') then
               null;
            end if;
            T.Fail ("Consuming a no-value argument twice should raise Constraint_Error.");
         exception
            when Constraint_Error =>
               null;
         end;
      end;

      declare
         Args : Arguments := Parse_Arguments ("Y1");
      begin
         begin
            if Consume_No_Value (Args, 'X') then
               null;
            end if;
            T.Fail ("Missing no-value argument should raise Parse_Error.");
         exception
            when Parse_Error =>
               null;
         end;
      end;

      declare
         Args : Arguments := Parse_Arguments ("H1");
      begin
         begin
            if Consume_No_Value (Args, 'H') then
               null;
            end if;
            T.Fail ("Integer-valued argument should raise Parse_Error.");
         exception
            when Parse_Error =>
               null;
         end;
      end;

      declare
         Args : Arguments := Parse_Arguments ("H1.0");
      begin
         begin
            if Consume_No_Value (Args, 'H') then
               null;
            end if;
            T.Fail ("Float-valued argument should raise Parse_Error.");
         exception
            when Parse_Error =>
               null;
         end;
      end;

      declare
         Args : Arguments := Parse_Arguments ("H""a""");
      begin
         begin
            if Consume_No_Value (Args, 'H') then
               null;
            end if;
            T.Fail ("String-valued argument should raise Parse_Error.");
         exception
            when Parse_Error =>
               null;
         end;
      end;
   end Test_Consume_No_Value;

   procedure Test_Consume_String_Error_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T1.0");
      Val  : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;

      T.Fail ("Consume_String Float_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Error_Float_Kind;

   procedure Test_Consume_String_Error_Integer_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T1");
      Val  : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;

      T.Fail ("Consume_String Integer_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Error_Integer_Kind;

   procedure Test_Consume_String_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T");
      Val  : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;

      T.Fail ("Consume_String No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Error_No_Value;

   procedure Test_Consume_String_Error_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1");
      Val  : Virtual_String := Consume_String (Args, 'T')
      with Unreferenced;

      T.Fail ("Consume_String Non_Existent_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Error_Non_Existent;

   procedure Test_Consume_String_Or_Default_Error_Float_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T1.0");
      Val  : Virtual_String := Consume_String_Or_Default (Args, 'T', "")
      with Unreferenced;

      T.Fail ("Consume_String_Or_Default Float_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Or_Default_Error_Float_Kind;

   procedure Test_Consume_String_Or_Default_Error_Integer_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T1");
      Val  : Virtual_String := Consume_String_Or_Default (Args, 'T', "")
      with Unreferenced;

      T.Fail ("Consume_String_Or_Default Integer_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Or_Default_Error_Integer_Kind;

   procedure Test_Consume_String_Or_Default_Error_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("T");
      Val  : Virtual_String := Consume_String_Or_Default (Args, 'T', "")
      with Unreferenced;

      T.Fail ("Consume_String_Or_Default No_Value_Kind should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Consume_String_Or_Default_Error_No_Value;

   procedure Test_Consume_String_Or_Default_Non_Existent (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1");
      Val  : constant Virtual_String := Consume_String_Or_Default (Args, 'T', "default");

      T.Assert (Val = "default");
   end Test_Consume_String_Or_Default_Non_Existent;

   procedure Test_Consume_String_Or_Default_String_Kind (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A""foo""");
      Val  : constant Virtual_String := Consume_String_Or_Default (Args, 'A', "bar");

      T.Assert (Val = "foo");
      T.Assert (Args.Arguments ('A').Consumed);
   end Test_Consume_String_Or_Default_String_Kind;

   procedure Test_Parse_Argument_No_Value_Followed_By_Param (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : constant Arguments := Parse_Arguments ("A B");

      T.Assert (Kind (Args, 'A') = No_Value_Kind);
      T.Assert (Kind (Args, 'B') = No_Value_Kind);
   end Test_Parse_Argument_No_Value_Followed_By_Param;

   procedure Test_Parse_Arguments_Comment (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : constant Arguments := Parse_Arguments ("; this is a comment");

      for C in Arguments_Index loop
         T.Assert (Kind (Args, C) = Non_Existent_Kind);
      end loop;
   end Test_Parse_Arguments_Comment;

   procedure Test_Parse_Arguments_CRLF (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  Get_Line keeps the CR of a CRLF line ending, so lines from Windows files reach the parser with it.
      Args : Arguments :=
        Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("G1 X10 Z""a""" & Ada.Characters.Latin_1.CR));

      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Consume_Integer (Args, 'X') = 10);
      T.Assert (Consume_String (Args, 'Z') = "a");
      Validate_All_Consumed (Args);
   end Test_Parse_Arguments_CRLF;

   procedure Test_Parse_Arguments_CRLF_Blank (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : constant Arguments :=
        Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ((1 => Ada.Characters.Latin_1.CR)));

      for C in Arguments_Index loop
         T.Assert (Kind (Args, C) = Non_Existent_Kind);
      end loop;
   end Test_Parse_Arguments_CRLF_Blank;

   procedure Test_Parse_Arguments_CRLF_Comment (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments :=
        Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("G1 X10 ; comment" & Ada.Characters.Latin_1.CR));

      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Consume_Integer (Args, 'X') = 10);
      Validate_All_Consumed (Args);
   end Test_Parse_Arguments_CRLF_Comment;

   procedure Test_Parse_Arguments_CRLF_No_Value (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments :=
        Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("G28 X Y" & Ada.Characters.Latin_1.CR));

      T.Assert (Consume_Integer (Args, 'G') = 28);
      T.Assert (Consume_No_Value (Args, 'X'));
      T.Assert (Consume_No_Value (Args, 'Y'));
      Validate_All_Consumed (Args);
   end Test_Parse_Arguments_CRLF_No_Value;

   procedure Test_Parse_Arguments_Empty (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : constant Arguments := Parse_Arguments ("");

      for C in Arguments_Index loop
         T.Assert (Kind (Args, C) = Non_Existent_Kind);
      end loop;
   end Test_Parse_Arguments_Empty;

   procedure Test_Parse_Arguments_Error_Bad_Chars (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("!")
      with Unreferenced;

      T.Fail ("Bad characters should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Arguments_Error_Bad_Chars;

   procedure Test_Parse_Arguments_Error_Duplicate (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("G1 G2")
      with Unreferenced;

      T.Fail ("Duplicate parameter should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Arguments_Error_Duplicate;

   procedure Test_Parse_Arguments_Error_Invalid_Chars (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("1G")
      with Unreferenced;

      T.Fail ("Invalid character should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Arguments_Error_Invalid_Chars;

   procedure Test_Parse_Arguments_Error_Line_Break (T : in out Trendy_Test.Operation'Class) is
      package L1 renames Ada.Characters.Latin_1;

      function UTF_8 (Code : Natural) return String
      is (Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Encode ((1 => Wide_Wide_Character'Val (Code))));

      procedure Check (Line : String; Name : String) is
      begin
         Args : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String (Line))
         with Unreferenced;

         T.Fail (Name & " should raise Parse_Error");
      exception
         when Parse_Error =>
            null;
      end Check;
   begin
      T.Register;

      --  A direct command holding several lines must not run its first line with the rest taken as a comment.
      Check ("G1 X10" & L1.LF & "; comment" & L1.LF & "G1 X20", "LF");
      Check ("G1 X10" & L1.CR & L1.LF & "; comment", "CRLF before the end");
      Check ("G1 X10" & L1.CR & "; comment" & L1.CR & "G1 X20", "CR before the end");
      Check ("G1 X10" & L1.VT & "Y20", "VT");
      Check ("G1 X10" & UTF_8 (16#2028#) & "G1 X20", "LS");

      --  Nor may a line break after a comment or inside a string drop the rest of the command with the comment or take
      --  it into the string.
      Check ("G1" & L1.HT & "X10 ; comment" & L1.LF & "G1 X20", "LF after a comment");
      Check ("G1 X10 ; comment" & L1.CR & L1.LF & "G1 X20", "CRLF after a comment");
      Check ("G1 X10 ; comment" & L1.CR & "G1 X20", "CR after a comment");
      Check ("G1 X10 ;" & L1.LF, "LF ending a comment");
      Check ("G1 X10 ; a" & L1.VT & "b", "VT after a comment");
      Check ("G1 X10 ; a" & L1.FF & "b", "FF after a comment");
      Check ("G1 X10 ; a" & UTF_8 (16#85#) & "b", "NEL after a comment");
      Check ("G1 X10 ; a" & UTF_8 (16#2028#) & "b", "LS after a comment");
      Check ("G1 X10 ; a" & UTF_8 (16#2029#) & "b", "PS after a comment");
      Check ("M117 S""a" & L1.LF & "G1 X20""", "LF in a string");
   end Test_Parse_Arguments_Error_Line_Break;

   procedure Test_Parse_Arguments_Error_Unterminated_String (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("G1 Z""hello")
      with Unreferenced;

      T.Fail ("Unterminated string should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Arguments_Error_Unterminated_String;

   procedure Test_Parse_Arguments_Integer_Boundary (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args_Min : Arguments := Parse_Arguments ("G0");
      Args_Max : Arguments := Parse_Arguments ("G999");

      T.Assert (Kind (Args_Min, 'G') = Integer_Kind);
      T.Assert (Consume_Integer (Args_Min, 'G') = 0);
      T.Assert (Kind (Args_Max, 'G') = Integer_Kind);
      T.Assert (Consume_Integer (Args_Max, 'G') = 999);
   end Test_Parse_Arguments_Integer_Boundary;

   procedure Test_Parse_Arguments_Mixed (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("G1 X10 Y20.5 Z""hello"" A");

      T.Assert (Kind (Args, 'G') = Integer_Kind);
      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Kind (Args, 'X') = Integer_Kind);
      T.Assert (Consume_Integer (Args, 'X') = 10);
      T.Assert (Kind (Args, 'Y') = Float_Kind);
      T.Assert (Consume_Float (Args, 'Y') = 20.5);
      T.Assert (Kind (Args, 'Z') = String_Kind);
      T.Assert (Consume_String (Args, 'Z') = "hello");
      T.Assert (Kind (Args, 'A') = No_Value_Kind);
      T.Assert (Consume_No_Value_Or_False (Args, 'A'));
   end Test_Parse_Arguments_Mixed;

   procedure Test_Parse_Arguments_Space_Between (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X 123");

      T.Assert (Kind (Args, 'X') = Integer_Kind);
      T.Assert (Consume_Integer (Args, 'X') = 123);
   end Test_Parse_Arguments_Space_Between;

   procedure Test_Parse_Arguments_Tabs (T : in out Trendy_Test.Operation'Class) is
      use Ada.Characters.Latin_1;
   begin
      T.Register;

      Line : constant String := HT & "G1" & HT & "X10" & HT & "Y" & HT & "2" & HT;
      Args : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String (Line));

      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Consume_Integer (Args, 'X') = 10);
      T.Assert (Consume_Integer (Args, 'Y') = 2);
      Validate_All_Consumed (Args);
   end Test_Parse_Arguments_Tabs;

   procedure Test_Parse_Arguments_Whitespace (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : constant Arguments := Parse_Arguments ("   ");

      for C in Arguments_Index loop
         T.Assert (Kind (Args, C) = Non_Existent_Kind);
      end loop;
   end Test_Parse_Arguments_Whitespace;

   procedure Test_Parse_Arguments_Whitespace_Around (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments (" G1  X10 ");

      T.Assert (Kind (Args, 'G') = Integer_Kind);
      T.Assert (Consume_Integer (Args, 'G') = 1);
      T.Assert (Kind (Args, 'X') = Integer_Kind);
      T.Assert (Consume_Integer (Args, 'X') = 10);
   end Test_Parse_Arguments_Whitespace_Around;

   procedure Test_Parse_Number_Error_Bad_Minus_Decimal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A.-1");

      T.Assert (False);
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Bad_Minus_Decimal;

   procedure Test_Parse_Number_Error_Bad_Minus_Double (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A--1");

      T.Assert (False);
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Bad_Minus_Double;

   procedure Test_Parse_Number_Error_Bad_Minus_Middle (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A1-1");

      T.Assert (False);
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Bad_Minus_Middle;

   procedure Test_Parse_Number_Error_Decimal_No_Number (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X.")
      with Unreferenced;

      T.Fail ("Decimal point with no number should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Decimal_No_Number;

   procedure Test_Parse_Number_Error_Minus_Decimal_No_Number (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X-.")
      with Unreferenced;

      T.Fail ("Minus sign with decimal point but no number should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Minus_Decimal_No_Number;

   procedure Test_Parse_Number_Error_Minus_No_Number (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X-")
      with Unreferenced;

      T.Fail ("Minus sign with no number should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Minus_No_Number;

   procedure Test_Parse_Number_Error_Minus_Not_At_Beginning (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1-2")
      with Unreferenced;

      T.Fail ("Minus sign not at beginning should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Minus_Not_At_Beginning;

   procedure Test_Parse_Number_Error_Multiple_Decimal_Points (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X1.2.3")
      with Unreferenced;

      T.Fail ("Multiple decimal points should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_Multiple_Decimal_Points;

   procedure Test_Parse_Number_Error_No_Preceding_Letter (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("-10")
      with Unreferenced;

      T.Fail ("Number without preceding letter should raise Parse_Error");
   exception
      when Parse_Error =>
         null;
   end Test_Parse_Number_Error_No_Preceding_Letter;

   procedure Test_Parse_Number_Error_Not_Finite (T : in out Trendy_Test.Operation'Class) is
      Nines : constant String (1 .. 400) := [others => '9'];
      Zeros : constant String (1 .. 309) := [others => '0'];

      procedure Check (Line : String; Name : String) is
      begin
         Args : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String (Line))
         with Unreferenced;

         T.Fail (Name & " should raise Parse_Error");
      exception
         when Parse_Error =>
            null;
      end Check;
   begin
      T.Register;

      --  A number beyond the largest Dimensionless must be rejected as a malformed line, whether it is first read as
      --  an integer or has a sign or a decimal point. The conversion returns an infinity for these rather than
      --  raising, which would otherwise be stored as the argument's value.
      Check ("G1 X" & Nines, "400 nines");
      Check ("G4 S1" & Zeros, "10 ** 309");
      Check ("G1 X-" & Nines, "Negative 400 nines");
      Check ("G1 X" & Nines & ".5", "400 nines with a decimal part");
      Check ("G4 S1" & Zeros & ".", "10 ** 309 with a decimal point");
   end Test_Parse_Number_Error_Not_Finite;

   procedure Test_Parse_Number_Float_Ends_With_Decimal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X5.");

      T.Assert (Kind (Args, 'X') = Float_Kind);
      T.Assert (Consume_Float (Args, 'X') = 5.0);
   end Test_Parse_Number_Float_Ends_With_Decimal;

   procedure Test_Parse_Number_Float_Starts_With_Decimal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X.5");

      T.Assert (Kind (Args, 'X') = Float_Kind);
      T.Assert (Consume_Float (Args, 'X') = 0.5);
   end Test_Parse_Number_Float_Starts_With_Decimal;

   procedure Test_Parse_Number_Huge_Integer_Overflow (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A9999999999999999999999999999");

      T.Assert (Kind (Args, 'A') = Float_Kind);
      T.Assert (Consume_Float (Args, 'A') = 9999999999999999999999999999.0);
   end Test_Parse_Number_Huge_Integer_Overflow;

   procedure Test_Parse_Number_Large_Integer (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A1000");

      T.Assert (Kind (Args, 'A') = Float_Kind);
      T.Assert (Consume_Float (Args, 'A') = 1000.0);
   end Test_Parse_Number_Large_Integer;

   procedure Test_Parse_Number_Long_Finite (T : in out Trendy_Test.Operation'Class) is
      Zeros : constant String (1 .. 400) := [others => '0'];
   begin
      T.Register;

      --  Numbers with many digits whose values Dimensionless can hold are still accepted.
      Largest : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("A1" & Zeros (1 .. 308)));
      T.Assert (Kind (Largest, 'A') = Float_Kind);
      T.Assert (Consume_Float (Largest, 'A') = 1.0E308);

      Small : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("A-0." & Zeros & "1"));
      T.Assert (Kind (Small, 'A') = Float_Kind);
      T.Assert (abs Consume_Float (Small, 'A') = 0.0);

      Padded : Arguments := Parse_Arguments (VSS.Strings.Conversions.To_Virtual_String ("A" & Zeros & "12"));
      T.Assert (Kind (Padded, 'A') = Integer_Kind);
      T.Assert (Consume_Integer (Padded, 'A') = 12);
   end Test_Parse_Number_Long_Finite;

   procedure Test_Parse_Number_Negative_Float (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X-10.5");

      T.Assert (Kind (Args, 'X') = Float_Kind);
      T.Assert (Consume_Float (Args, 'X') = -10.5);
   end Test_Parse_Number_Negative_Float;

   procedure Test_Parse_Number_Negative_Integer (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("X-10");

      T.Assert (Kind (Args, 'X') = Float_Kind);
      T.Assert (Consume_Float (Args, 'X') = -10.0);
   end Test_Parse_Number_Negative_Integer;

   procedure Test_Parse_String_Empty (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A""""");

      T.Assert (Kind (Args, 'A') = String_Kind);
      T.Assert (Consume_String (Args, 'A') = "");
   end Test_Parse_String_Empty;

   procedure Test_Parse_String_Immediate_Unterminated (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Args : Arguments := Parse_Arguments ("A""");

      T.Assert (False);
   exception
      when Parse_Error =>
         null;
   end Test_Parse_String_Immediate_Unterminated;

   procedure Test_Validate_All_Consumed (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      begin
         declare
            Args : Arguments := Parse_Arguments ("G1 X10");
         begin
            T.Assert (Consume_Integer (Args, 'G') = 1);
            Validate_All_Consumed (Args);
            T.Fail ("Not all consumed should raise Parse_Error");
         end;
      exception
         when Parse_Error =>
            null;
      end;

      declare
         Args : Arguments := Parse_Arguments ("G1 X10");
      begin
         T.Assert (Consume_Integer (Args, 'G') = 1);
         T.Assert (Consume_Integer (Args, 'X') = 10);
         Validate_All_Consumed (Args);
      end;
   end Test_Validate_All_Consumed;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Consume_Arguments'Access,
         Test_Consume_Error_Already_Consumed_Float'Access,
         Test_Consume_Error_Already_Consumed_Float_Or_Default'Access,
         Test_Consume_Error_Already_Consumed_Integer'Access,
         Test_Consume_Error_Already_Consumed_Integer_Or_Default'Access,
         Test_Consume_Error_Already_Consumed_No_Value'Access,
         Test_Consume_Error_Already_Consumed_String'Access,
         Test_Consume_Error_Already_Consumed_String_Or_Default'Access,
         Test_Consume_Float_Error_No_Value'Access,
         Test_Consume_Float_Error_Non_Existent'Access,
         Test_Consume_Float_Error_String_Kind'Access,
         Test_Consume_Float_Or_Default_Error_No_Value'Access,
         Test_Consume_Float_Or_Default_Error_String_Kind'Access,
         Test_Consume_Float_Or_Default_Float_Kind'Access,
         Test_Consume_Float_Or_Default_Integer_Kind'Access,
         Test_Consume_Float_Or_Default_Non_Existent'Access,
         Test_Consume_Integer_Error_Float_Kind'Access,
         Test_Consume_Integer_Error_No_Value'Access,
         Test_Consume_Integer_Error_Non_Existent'Access,
         Test_Consume_Integer_Error_String_Kind'Access,
         Test_Consume_Integer_Or_Default_Error_Float_Kind'Access,
         Test_Consume_Integer_Or_Default_Error_No_Value'Access,
         Test_Consume_Integer_Or_Default_Error_String_Kind'Access,
         Test_Consume_Integer_Or_Default_Integer_Kind'Access,
         Test_Consume_Integer_Or_Default_Non_Existent'Access,
         Test_Consume_No_Value_Or_False_Error_Float_Kind'Access,
         Test_Consume_No_Value_Or_False_Error_Integer_Kind'Access,
         Test_Consume_No_Value_Or_False_Error_String_Kind'Access,
         Test_Consume_No_Value_Or_False_Non_Existent'Access,
         Test_Consume_No_Value'Access,
         Test_Consume_String_Error_Float_Kind'Access,
         Test_Consume_String_Error_Integer_Kind'Access,
         Test_Consume_String_Error_No_Value'Access,
         Test_Consume_String_Error_Non_Existent'Access,
         Test_Consume_String_Or_Default_Error_Float_Kind'Access,
         Test_Consume_String_Or_Default_Error_Integer_Kind'Access,
         Test_Consume_String_Or_Default_Error_No_Value'Access,
         Test_Consume_String_Or_Default_Non_Existent'Access,
         Test_Consume_String_Or_Default_String_Kind'Access,
         Test_Parse_Argument_No_Value_Followed_By_Param'Access,
         Test_Parse_Arguments_Comment'Access,
         Test_Parse_Arguments_CRLF'Access,
         Test_Parse_Arguments_CRLF_Blank'Access,
         Test_Parse_Arguments_CRLF_Comment'Access,
         Test_Parse_Arguments_CRLF_No_Value'Access,
         Test_Parse_Arguments_Empty'Access,
         Test_Parse_Arguments_Error_Bad_Chars'Access,
         Test_Parse_Arguments_Error_Duplicate'Access,
         Test_Parse_Arguments_Error_Invalid_Chars'Access,
         Test_Parse_Arguments_Error_Line_Break'Access,
         Test_Parse_Arguments_Error_Unterminated_String'Access,
         Test_Parse_Arguments_Integer_Boundary'Access,
         Test_Parse_Arguments_Mixed'Access,
         Test_Parse_Arguments_Space_Between'Access,
         Test_Parse_Arguments_Tabs'Access,
         Test_Parse_Arguments_Whitespace'Access,
         Test_Parse_Arguments_Whitespace_Around'Access,
         Test_Parse_Number_Error_Bad_Minus_Decimal'Access,
         Test_Parse_Number_Error_Bad_Minus_Double'Access,
         Test_Parse_Number_Error_Bad_Minus_Middle'Access,
         Test_Parse_Number_Error_Decimal_No_Number'Access,
         Test_Parse_Number_Error_Minus_Decimal_No_Number'Access,
         Test_Parse_Number_Error_Minus_No_Number'Access,
         Test_Parse_Number_Error_Minus_Not_At_Beginning'Access,
         Test_Parse_Number_Error_Multiple_Decimal_Points'Access,
         Test_Parse_Number_Error_No_Preceding_Letter'Access,
         Test_Parse_Number_Error_Not_Finite'Access,
         Test_Parse_Number_Float_Ends_With_Decimal'Access,
         Test_Parse_Number_Float_Starts_With_Decimal'Access,
         Test_Parse_Number_Huge_Integer_Overflow'Access,
         Test_Parse_Number_Large_Integer'Access,
         Test_Parse_Number_Long_Finite'Access,
         Test_Parse_Number_Negative_Float'Access,
         Test_Parse_Number_Negative_Integer'Access,
         Test_Parse_String_Empty'Access,
         Test_Parse_String_Immediate_Unterminated'Access,
         Test_Validate_All_Consumed'Access];
   end All_Tests;

end Prunt.Gcode_Arguments.Test;
