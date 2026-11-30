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

pragma Extensions_Allowed (On);

with Ada.Exceptions;
with Ada.Strings;
with Ada.Strings.Fixed;
with Prunt.Exception_Occurrence_Holders;
with Prunt.JSON;

package body Prunt.Machine_Control is

   function Parse_Request (Action : String; Request_Body : String) return Parse_Result is
      use type JSON.JSON_Value_Type;

      Invalid_Body : exception;
      --  Raised with the message to reply with when the body does not describe a valid request.

      function Read_Body return JSON.JSON_Value;
      --  Return the body as a JSON object, or raise Invalid_Body.

      function Field (Value : JSON.JSON_Value; Name : String) return JSON.JSON_Value;
      --  Return field Name of Value, or raise Invalid_Body if it is missing.

      function Number_Field (Value : JSON.JSON_Value; Name : String) return Dimensionless;
      --  Return field Name of Value, which must be a finite number, or raise Invalid_Body.

      function Positive_Number_Field (Value : JSON.JSON_Value; Name : String) return Dimensionless;
      --  Return field Name of Value, which must be a finite number above zero, or raise Invalid_Body.

      function Positive_Integer_Field (Value : JSON.JSON_Value; Name : String) return Long_Long_Integer;
      --  Return field Name of Value, which must be an integer above zero, or raise Invalid_Body.

      function Scale_Field (Value : JSON.JSON_Value; Maximum : Dimensionless) return Dimensionless;
      --  Return field Scale of Value, which must be above zero and at most Maximum, or raise Invalid_Body.

      function String_Value (Value : JSON.JSON_Value; Name : String) return String;
      --  Return Value as a UTF-8 string, or raise Invalid_Body naming the field it came from as Name.

      function Axis_Value (Value : JSON.JSON_Value; Name : String) return Axis_Name;
      --  Return the axis whose 'Image is Value, or raise Invalid_Body.

      function Invalid (Message : String) return Parse_Result;
      --  Return a refusal of the request with Message.

      function Read_Body return JSON.JSON_Value is
      begin
         if Ada.Strings.Fixed.Trim (Request_Body, Ada.Strings.Both) = "" then
            return JSON.Create_Object;
         end if;

         declare
            Result : constant JSON.Read_Result := JSON.Read (Conversions.To_Virtual_String (Request_Body));
         begin
            if not Result.Success then
               raise Invalid_Body
                 with
                   "Request body is not valid JSON: "
                   & Conversions.To_UTF_8_String (JSON.Format_Parsing_Error (Result.Error));
            elsif Result.Value.Kind /= JSON.JSON_Object_Type then
               raise Invalid_Body with "Request body must be a JSON object.";
            end if;

            return Result.Value;
         end;
      end Read_Body;

      function Field (Value : JSON.JSON_Value; Name : String) return JSON.JSON_Value is
      begin
         if not Value.Has_Field (+Name) then
            raise Invalid_Body with "Request body is missing " & Name & ".";
         end if;

         return Value.Get (+Name);
      end Field;

      function Number_Field (Value : JSON.JSON_Value; Name : String) return Dimensionless is
         Item : constant JSON.JSON_Value := Field (Value, Name);
      begin
         if Item.Kind not in JSON.JSON_Int_Type | JSON.JSON_Float_Type then
            raise Invalid_Body with Name & " must be a number.";
         end if;

         declare
            Number : constant Dimensionless := Item.Get;
         begin
            --  Written as a negated comparison so that NaN and infinities are refused.
            if not (abs Number <= Dimensionless'Last) then
               raise Invalid_Body with Name & " must be finite.";
            end if;

            return Number;
         end;
      end Number_Field;

      function Positive_Number_Field (Value : JSON.JSON_Value; Name : String) return Dimensionless is
         Number : constant Dimensionless := Number_Field (Value, Name);
      begin
         if Number <= 0.0 then
            raise Invalid_Body with Name & " must be greater than zero.";
         end if;

         return Number;
      end Positive_Number_Field;

      function Positive_Integer_Field (Value : JSON.JSON_Value; Name : String) return Long_Long_Integer is
         Item : constant JSON.JSON_Value := Field (Value, Name);
      begin
         if Item.Kind /= JSON.JSON_Int_Type then
            raise Invalid_Body with Name & " must be an integer.";
         end if;

         declare
            Number : constant Long_Long_Integer := Item.Get;
         begin
            if Number <= 0 then
               raise Invalid_Body with Name & " must be greater than zero.";
            end if;

            return Number;
         end;
      end Positive_Integer_Field;

      function Scale_Field (Value : JSON.JSON_Value; Maximum : Dimensionless) return Dimensionless is
         Scale : constant Dimensionless := Positive_Number_Field (Value, "Scale");
      begin
         if Scale > Maximum then
            raise Invalid_Body
              with
                "Scale must not be greater than "
                & Ada.Strings.Fixed.Trim (Integer'Image (Integer (Maximum * 100.0)), Ada.Strings.Both)
                & " %.";
         end if;

         return Scale;
      end Scale_Field;

      function String_Value (Value : JSON.JSON_Value; Name : String) return String is
      begin
         if Value.Kind /= JSON.JSON_String_Type then
            raise Invalid_Body with Name & " must be a string.";
         end if;

         return Conversions.To_UTF_8_String (Virtual_String'(Value.Get));
      end String_Value;

      function Axis_Value (Value : JSON.JSON_Value; Name : String) return Axis_Name is
         Text : constant String := String_Value (Value, Name);
      begin
         for Axis in Axis_Name loop
            if Text = Axis'Image then
               return Axis;
            end if;
         end loop;

         raise Invalid_Body with Name & " must be one of X_AXIS, Y_AXIS, Z_AXIS and E_AXIS.";
      end Axis_Value;

      function Invalid (Message : String) return Parse_Result
      is ((Outcome => Invalid_Request, Message => Exception_Occurrence_Holders.UTF_8_Text (Message)));
   begin
      if Action
         not in "jog"
              | "home"
              | "motors-off"
              | "motors-on"
              | "heater-target"
              | "feedrate-scale"
              | "flow-scale"
              | "continue"
      then
         return (Outcome => Unknown_Action, Message => +"No such machine control.");
      end if;

      declare
         Value : constant JSON.JSON_Value := Read_Body;
      begin
         if Action = "jog" then
            return
              (Outcome        => Parsed,
               Parsed_Request =>
                 (Kind     => Jog_Request,
                  Axis     => Axis_Value (Field (Value, "Axis"), "Axis"),
                  Distance => Number_Field (Value, "Distance") * mm,
                  Feedrate => Positive_Number_Field (Value, "Feedrate") * mm / s));

         elsif Action = "home" then
            declare
               Axes : Axis_Set := [others => False];
            begin
               if Value.Has_Field ("Axes") then
                  declare
                     List : constant JSON.JSON_Value := Value.Get ("Axes");
                  begin
                     if List.Kind /= JSON.JSON_Array_Type then
                        raise Invalid_Body with "Axes must be an array.";
                     end if;

                     for Item of JSON.JSON_Array'(List.Get_Array) loop
                        declare
                           Axis : constant Axis_Name := Axis_Value (Item, "Each of Axes");
                        begin
                           if Axis = E_Axis then
                              raise Invalid_Body with "E_AXIS can not be homed.";
                           end if;

                           Axes (Axis) := True;
                        end;
                     end loop;
                  end;
               end if;

               return (Outcome => Parsed, Parsed_Request => (Kind => Home_Request, Axes => Axes));
            end;

         elsif Action = "motors-off" then
            return (Outcome => Parsed, Parsed_Request => (Kind => Motors_Off_Request));

         elsif Action = "motors-on" then
            return (Outcome => Parsed, Parsed_Request => (Kind => Motors_On_Request));

         elsif Action = "heater-target" then
            declare
               Name : constant String := String_Value (Field (Value, "Heater"), "Heater");
            begin
               for Heater in Heater_Name loop
                  if Name = Heater'Image then
                     return
                       (Outcome        => Parsed,
                        Parsed_Request =>
                          (Kind   => Heater_Target_Request,
                           Heater => Heater_Name'Pos (Heater),
                           Target => Number_Field (Value, "Target") * celsius));
                  end if;
               end loop;

               raise Invalid_Body with "Heater must name a heater by its status key.";
            end;

         elsif Action = "feedrate-scale" then
            return
              (Outcome        => Parsed,
               Parsed_Request =>
                 (Kind => Feedrate_Scale_Request, Scale => Scale_Field (Value, Maximum_Live_Feedrate_Scale)));

         elsif Action = "flow-scale" then
            return
              (Outcome        => Parsed,
               Parsed_Request =>
                 (Kind => Flow_Scale_Request, Scale => Scale_Field (Value, Maximum_Live_Flow_Scale_Bound)));

         else
            return
              (Outcome        => Parsed,
               Parsed_Request => (Kind => Continue_Request, Wait => Positive_Integer_Field (Value, "Wait")));
         end if;
      end;
   exception
      when E : Invalid_Body =>
         return Invalid (Ada.Exceptions.Exception_Message (E));
   end Parse_Request;

end Prunt.Machine_Control;
