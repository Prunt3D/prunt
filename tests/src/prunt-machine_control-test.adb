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

package body Prunt.Machine_Control.Test is

   pragma Extensions_Allowed (On);

   type Test_Heater is (Hotend, Bed);

   function Parse is new Parse_Request (Test_Heater);

   procedure Assert_Invalid
     (T : in out Trendy_Test.Operation'Class; Action : String; Request_Body : String; Message : String);
   --  Assert that Request_Body is refused for Action with Message.

   function Request_Of (T : in out Trendy_Test.Operation'Class; Result : Parse_Result) return Request;
   --  Fail T unless Result was parsed, and return its request.

   procedure Assert_Invalid
     (T : in out Trendy_Test.Operation'Class; Action : String; Request_Body : String; Message : String)
   is
      Result : constant Parse_Result := Parse (Action, Request_Body);
   begin
      T.Assert (Result.Outcome = Invalid_Request, Action & " " & Request_Body & " should be refused");
      if Result.Outcome = Invalid_Request then
         T.Assert
           (Conversions.To_UTF_8_String (Result.Message) = Message,
            "Wrong message for " & Request_Body & ": " & Conversions.To_UTF_8_String (Result.Message));
      end if;
   end Assert_Invalid;

   function Request_Of (T : in out Trendy_Test.Operation'Class; Result : Parse_Result) return Request is
   begin
      if Result.Outcome /= Parsed then
         T.Fail ("Request refused: " & Conversions.To_UTF_8_String (Result.Message));
      end if;
      return Result.Parsed_Request;
   end Request_Of;

   procedure Test_Bad_Requests (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Result : constant Parse_Result := Parse ("park", "{}");
      begin
         T.Assert (Result.Outcome = Unknown_Action, "An unknown action is not found");
      end;

      declare
         Prefix : constant String := "Request body is not valid JSON: ";
         Result : constant Parse_Result := Parse ("jog", "{""Axis"":");
      begin
         T.Assert (Result.Outcome = Invalid_Request, "Malformed JSON is refused");
         if Result.Outcome = Invalid_Request then
            declare
               Message : constant String := Conversions.To_UTF_8_String (Result.Message);
            begin
               T.Assert
                 (Message'Length > Prefix'Length
                  and then Message (Message'First .. Message'First + Prefix'Length - 1) = Prefix,
                  "Wrong message: " & Message);
            end;
         end if;
      end;

      Assert_Invalid (T, "feedrate-scale", "[1]", "Request body must be a JSON object.");
      Assert_Invalid (T, "feedrate-scale", "1.5", "Request body must be a JSON object.");
   end Test_Bad_Requests;

   procedure Test_Heater_Target (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         R : constant Request := Request_Of (T, Parse ("heater-target", "{""Heater"":""BED"",""Target"":60.5}"));
      begin
         T.Assert (R.Kind = Heater_Target_Request, "Wrong kind");
         T.Assert (R.Heater = Test_Heater'Pos (Bed), "Wrong heater");
         T.Assert (R.Target = 60.5 * celsius, "Wrong target");
      end;

      T.Assert
        (Request_Of (T, Parse ("heater-target", "{""Heater"":""HOTEND"",""Target"":0}")).Target = 0.0 * celsius,
         "A target of zero is accepted");

      Assert_Invalid
        (T, "heater-target", "{""Heater"":""Bed"",""Target"":60}", "Heater must name a heater by its status key.");
      Assert_Invalid (T, "heater-target", "{""Heater"":""BED""}", "Request body is missing Target.");
      Assert_Invalid (T, "heater-target", "{""Target"":60}", "Request body is missing Heater.");
   end Test_Heater_Target;

   procedure Test_Home (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         R : constant Request := Request_Of (T, Parse ("home", "{""Axes"":[""X_AXIS"",""Z_AXIS"",""X_AXIS""]}"));
      begin
         T.Assert (R.Kind = Home_Request, "Wrong kind");
         T.Assert (R.Axes = Axis_Set'[X_Axis | Z_Axis => True, others => False], "Wrong axes");
      end;

      T.Assert
        (Request_Of (T, Parse ("home", "{""Axes"":[]}")).Axes = Axis_Set'[others => False], "An empty list homes all");
      T.Assert (Request_Of (T, Parse ("home", "{}")).Axes = Axis_Set'[others => False], "No list homes all");

      Assert_Invalid (T, "home", "{""Axes"":[""E_AXIS""]}", "E_AXIS can not be homed.");
      Assert_Invalid (T, "home", "{""Axes"":""X_AXIS""}", "Axes must be an array.");
      Assert_Invalid (T, "home", "{""Axes"":[1]}", "Each of Axes must be a string.");
   end Test_Home;

   procedure Test_Jog (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         R : constant Request :=
           Request_Of (T, Parse ("jog", "{""Axis"":""Z_AXIS"",""Distance"":-0.1,""Feedrate"":5}"));
      begin
         T.Assert (R.Kind = Jog_Request, "Wrong kind");
         T.Assert (R.Axis = Z_Axis, "Wrong axis");
         T.Assert (R.Distance = -0.1 * mm, "Wrong distance");
         T.Assert (R.Feedrate = 5.0 * mm / s, "An integer feedrate is a number");
      end;

      Assert_Invalid
        (T, "jog", "{""Axis"":""z_axis"",""Distance"":1,""Feedrate"":5}",
         "Axis must be one of X_AXIS, Y_AXIS, Z_AXIS and E_AXIS.");
      Assert_Invalid (T, "jog", "{""Axis"":3,""Distance"":1,""Feedrate"":5}", "Axis must be a string.");
      Assert_Invalid (T, "jog", "{""Distance"":1,""Feedrate"":5}", "Request body is missing Axis.");
      Assert_Invalid
        (T, "jog", "{""Axis"":""X_AXIS"",""Distance"":""1"",""Feedrate"":5}", "Distance must be a number.");
      Assert_Invalid
        (T, "jog", "{""Axis"":""X_AXIS"",""Distance"":1,""Feedrate"":0}", "Feedrate must be greater than zero.");
      Assert_Invalid
        (T, "jog", "{""Axis"":""X_AXIS"",""Distance"":1,""Feedrate"":-2}", "Feedrate must be greater than zero.");
   end Test_Jog;

   procedure Test_Motors_Off (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      T.Assert (Request_Of (T, Parse ("motors-off", "{}")).Kind = Motors_Off_Request, "Wrong kind");
      T.Assert (Request_Of (T, Parse ("motors-off", "")).Kind = Motors_Off_Request, "An empty body is an object");
      T.Assert (Request_Of (T, Parse ("motors-off", "  ")).Kind = Motors_Off_Request, "A blank body is an object");
      T.Assert (Request_Of (T, Parse ("motors-on", "")).Kind = Motors_On_Request, "Wrong kind for motors-on");
   end Test_Motors_Off;

   procedure Test_Scales (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Feedrate : constant Request := Request_Of (T, Parse ("feedrate-scale", "{""Scale"":0.25}"));
         Full     : constant Request := Request_Of (T, Parse ("feedrate-scale", "{""Scale"":1}"));
         Flow     : constant Request := Request_Of (T, Parse ("flow-scale", "{""Scale"":1.9}"));
      begin
         T.Assert (Feedrate.Kind = Feedrate_Scale_Request and then Feedrate.Scale = 0.25, "Wrong feedrate scale");
         T.Assert (Full.Scale = 1.0, "The live feedrate scale may be 100 %");
         T.Assert (Flow.Kind = Flow_Scale_Request and then Flow.Scale = 1.9, "Wrong flow scale");
      end;

      Assert_Invalid (T, "feedrate-scale", "{""Scale"":0}", "Scale must be greater than zero.");
      Assert_Invalid (T, "feedrate-scale", "{""Scale"":1.01}", "Scale must not be greater than 100 %.");
      Assert_Invalid (T, "flow-scale", "{""Scale"":2.5}", "Scale must not be greater than 200 %.");
      Assert_Invalid (T, "flow-scale", "{""Scale"":-1}", "Scale must be greater than zero.");
      Assert_Invalid (T, "flow-scale", "{""Scale"":null}", "Scale must be a number.");
   end Test_Scales;

   procedure Test_Continue (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         R : constant Request := Request_Of (T, Parse ("continue", "{""Wait"":3}"));
      begin
         T.Assert (R.Kind = Continue_Request, "Wrong kind");
         T.Assert (R.Kind in Live_Request_Kind, "A continue takes effect at once, without the G-code queue");
         T.Assert (R.Wait = 3, "Wrong wait");
      end;

      Assert_Invalid (T, "continue", "{}", "Request body is missing Wait.");
      Assert_Invalid (T, "continue", "", "Request body is missing Wait.");
      Assert_Invalid (T, "continue", "{""Wait"":0}", "Wait must be greater than zero.");
      Assert_Invalid (T, "continue", "{""Wait"":-2}", "Wait must be greater than zero.");
      Assert_Invalid (T, "continue", "{""Wait"":1.5}", "Wait must be an integer.");
      Assert_Invalid (T, "continue", "{""Wait"":""1""}", "Wait must be an integer.");
   end Test_Continue;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Jog'Unrestricted_Access,
         Test_Home'Unrestricted_Access,
         Test_Motors_Off'Unrestricted_Access,
         Test_Heater_Target'Unrestricted_Access,
         Test_Scales'Unrestricted_Access,
         Test_Continue'Unrestricted_Access,
         Test_Bad_Requests'Unrestricted_Access];
   end All_Tests;

end Prunt.Machine_Control.Test;
