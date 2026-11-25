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
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Trendy_Test;           use Trendy_Test;

package body Prunt.Command_Line_Arguments.Test is

   pragma Extensions_Allowed (On);

   use type GNAT.Sockets.Port_Type;
   use type System.Multiprocessors.CPU_Range;
   use type Motion_Planner.Max_Corners_Type;

   function Parse_Port is new Parse_Integer_Argument (GNAT.Sockets.Port_Type);
   function Parse_CPU is new Parse_Integer_Argument (System.Multiprocessors.CPU_Range);
   function Parse_Corners is new Parse_Integer_Argument (Motion_Planner.Max_Corners_Type);

   Port_Switch : constant String := "--prunt-web-server-port=";

   generic
      type Value_Type is range <>;
      with function Parse (Switch, Text : String) return Value_Type;
   procedure Assert_Rejected (T : in out Trendy_Test.Operation'Class; Switch, Text, Expected_Message : String);

   procedure Assert_Rejected (T : in out Trendy_Test.Operation'Class; Switch, Text, Expected_Message : String) is
   begin
      declare
         Value : constant Value_Type := Parse (Switch, Text);
      begin
         T.Fail ("""" & Switch & Text & """ should be rejected but parsed as" & Value'Image);
      end;
   exception
      when E : Invalid_Argument_Error =>
         T.Assert
           (Ada.Exceptions.Exception_Message (E) = Expected_Message,
            "Unexpected message: " & Ada.Exceptions.Exception_Message (E));
   end Assert_Rejected;

   procedure Assert_Port_Rejected is new Assert_Rejected (GNAT.Sockets.Port_Type, Parse_Port);
   procedure Assert_CPU_Rejected is new Assert_Rejected (System.Multiprocessors.CPU_Range, Parse_CPU);
   procedure Assert_Corners_Rejected is new Assert_Rejected (Motion_Planner.Max_Corners_Type, Parse_Corners);

   procedure Test_Port_Accepts_Full_Range (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      T.Assert (Parse_Port (Port_Switch, "0") = 0);
      T.Assert (Parse_Port (Port_Switch, "8080") = 8080);
      T.Assert (Parse_Port (Port_Switch, "65535") = 65535);
      T.Assert (Parse_Port (Port_Switch, GNAT.Sockets.Port_Type'(8080)'Image) = 8080);
   end Test_Port_Accepts_Full_Range;

   procedure Assert_Port_Rejected (T : in out Trendy_Test.Operation'Class; Text : String) is
   begin
      Assert_Port_Rejected
        (T,
         Port_Switch,
         Text,
         "Invalid command line argument """ & Port_Switch & Text & """: expected an integer in 0 .. 65535");
   end Assert_Port_Rejected;

   procedure Test_Port_Rejects_Out_Of_Range (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  A 16-bit port would wrap these to 4464, 0 and 65535 if the range were not checked.
      Assert_Port_Rejected (T, "70000");
      Assert_Port_Rejected (T, "65536");
      Assert_Port_Rejected (T, "-1");
   end Test_Port_Rejects_Out_Of_Range;

   procedure Test_Rejects_Non_Integers (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Assert_Port_Rejected (T, "http");
      Assert_Port_Rejected (T, "8080.0");
      Assert_Port_Rejected (T, "");
      Assert_Port_Rejected (T, "99999999999999999999999");
   end Test_Rejects_Non_Integers;

   procedure Test_CPU_Range (T : in out Trendy_Test.Operation'Class) is
      Switch : constant String := "--prunt-motion-planner-cpu=";
      Last   : constant String :=
        Ada.Strings.Fixed.Trim (System.Multiprocessors.CPU_Range'Last'Image, Ada.Strings.Left);
   begin
      T.Register;

      T.Assert (Parse_CPU (Switch, "0") = 0);
      T.Assert (Parse_CPU (Switch, Last) = System.Multiprocessors.CPU_Range'Last);
      Assert_CPU_Rejected
        (T, Switch, "-1", "Invalid command line argument """ & Switch & "-1"": expected an integer in 0 .. " & Last);
   end Test_CPU_Range;

   procedure Test_Corners_Range (T : in out Trendy_Test.Operation'Class) is
      Switch : constant String := "--prunt-max-planner-block-corners=";
   begin
      T.Register;

      T.Assert (Parse_Corners (Switch, "2") = 2);
      T.Assert (Parse_Corners (Switch, "9223372036854775807") = Motion_Planner.Max_Corners_Type'Last);
      Assert_Corners_Rejected
        (T,
         Switch,
         "1",
         "Invalid command line argument """ & Switch & "1"": expected an integer in 2 .. 9223372036854775807");
   end Test_Corners_Range;

   type Argument_List is array (Positive range <>) of Unbounded_String;

   function "+" (Source : String) return Unbounded_String
   renames To_Unbounded_String;

   function Value_From (Arguments : Argument_List; Switch, Default : String) return String;
   --  Argument_Value over Arguments in place of the real command line.

   procedure Test_Duplicate_Empty_First_Raises (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Value : constant String := Value_From ([+"--prunt-x=", +"--prunt-x=2"], "--prunt-x=", "0")
         with Unreferenced;
      begin
         T.Fail ("An empty duplicate argument should raise Duplicate_Argument_Error");
      end;
   exception
      when Duplicate_Argument_Error =>
         null;
   end Test_Duplicate_Empty_First_Raises;

   procedure Test_Duplicate_Empty_Last_Raises (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Value : constant String := Value_From ([+"--prunt-x=1", +"--prunt-x="], "--prunt-x=", "0")
         with Unreferenced;
      begin
         T.Fail ("An empty duplicate argument should raise Duplicate_Argument_Error");
      end;
   exception
      when Duplicate_Argument_Error =>
         null;
   end Test_Duplicate_Empty_Last_Raises;

   procedure Test_Duplicate_Raises (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Value : constant String := Value_From ([+"--prunt-x=1", +"--prunt-x=2"], "--prunt-x=", "0")
         with Unreferenced;
      begin
         T.Fail ("Duplicate arguments should raise Duplicate_Argument_Error");
      end;
   exception
      when Duplicate_Argument_Error =>
         null;
   end Test_Duplicate_Raises;

   procedure Test_Empty_Value_Is_Present (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      T.Assert (Value_From ([+"--prunt-x="], "--prunt-x=", "default") = "");
   end Test_Empty_Value_Is_Present;

   procedure Test_Missing_Returns_Default (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      T.Assert (Value_From ([], "--prunt-x=", "default") = "default");
      T.Assert (Value_From ([+"--other=1"], "--prunt-x=", "default") = "default");
      T.Assert (Value_From ([+"--prunt-x"], "--prunt-x=", "default") = "default");
   end Test_Missing_Returns_Default;

   procedure Test_Value_After_Switch (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      T.Assert (Value_From ([+"--other=1", +"--prunt-x=42", +"--prunt-y=7"], "--prunt-x=", "0") = "42");
   end Test_Value_After_Switch;

   function Value_From (Arguments : Argument_List; Switch, Default : String) return String is
      function Argument (Number : Positive) return String
      is (To_String (Arguments (Arguments'First + Number - 1)));
   begin
      return Argument_Value (Switch, Default, Arguments'Length, Argument'Access);
   end Value_From;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Duplicate_Empty_First_Raises'Access,
         Test_Duplicate_Empty_Last_Raises'Access,
         Test_Duplicate_Raises'Access,
         Test_Empty_Value_Is_Present'Access,
         Test_Missing_Returns_Default'Access,
         Test_Value_After_Switch'Access,
         Test_Port_Accepts_Full_Range'Access,
         Test_Port_Rejects_Out_Of_Range'Access,
         Test_Rejects_Non_Integers'Access,
         Test_CPU_Range'Access,
         Test_Corners_Range'Access];
   end All_Tests;

end Prunt.Command_Line_Arguments.Test;
