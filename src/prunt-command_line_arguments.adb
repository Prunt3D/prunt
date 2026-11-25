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

with Ada.Command_Line;
with Ada.Strings.Fixed;

package body Prunt.Command_Line_Arguments is

   pragma Extensions_Allowed (On);

   function Argument_Value
     (Switch, Default : String;
      Argument_Count  : Natural;
      Argument        : not null access function (Number : Positive) return String) return String
   is
      Found_Index : Natural := 0;
   begin
      for Arg in 1 .. Argument_Count loop
         declare
            Current : constant String := Argument (Arg);
         begin
            if Current'Length >= Switch'Length
              and then Current (Current'First .. Current'First + Switch'Length - 1) = Switch
            then
               if Found_Index /= 0 then
                  raise Duplicate_Argument_Error with "Duplicate command line argument: " & Switch;
               end if;
               Found_Index := Arg;
            end if;
         end;
      end loop;

      if Found_Index /= 0 then
         declare
            Found : constant String := Argument (Found_Index);
         begin
            return Found (Found'First + Switch'Length .. Found'Last);
         end;
      else
         return Default;
      end if;
   end Argument_Value;

   function Argument_Value (Switch, Default : String) return String
   is (Argument_Value (Switch, Default, Ada.Command_Line.Argument_Count, Ada.Command_Line.Argument'Access));

   function Parse_Integer_Argument (Switch, Text : String) return Value_Type is
      First : constant Long_Long_Integer := Long_Long_Integer (Value_Type'First);
      Last  : constant Long_Long_Integer := Long_Long_Integer (Value_Type'Last);

      function Image (X : Long_Long_Integer) return String
      is (Ada.Strings.Fixed.Trim (X'Image, Ada.Strings.Left));

      Message : constant String :=
        "Invalid command line argument """
        & Switch
        & Text
        & """: expected an integer in "
        & Image (First)
        & " .. "
        & Image (Last);

      Parsed : Long_Long_Integer;
   begin
      --  S'Value returns S'Base (RM 3.5), so only the conversion of its result to S would reject an out-of-range
      --  value, and the release build suppresses that check. Parse into a wider type and compare against the bounds
      --  explicitly so that every build profile rejects the same values.
      begin
         Parsed := Long_Long_Integer'Value (Text);
      exception
         when Constraint_Error =>
            raise Invalid_Argument_Error with Message;
      end;

      if Parsed not in First .. Last then
         raise Invalid_Argument_Error with Message;
      end if;

      return Value_Type (Parsed);
   end Parse_Integer_Argument;

   generic
      type Value_Type is range <>;
   function Integer_Argument_Value (Switch : String; Default : Value_Type) return Value_Type;
   --  Parses the argument supplied to Switch with Parse_Integer_Argument, or returns Default if no argument is
   --  provided.

   function Integer_Argument_Value (Switch : String; Default : Value_Type) return Value_Type is
      function Parse is new Parse_Integer_Argument (Value_Type);
   begin
      return Parse (Switch, Argument_Value (Switch, Default'Image));
   end Integer_Argument_Value;

   function Port_Argument_Value is new Integer_Argument_Value (GNAT.Sockets.Port_Type);
   function CPU_Argument_Value is new Integer_Argument_Value (System.Multiprocessors.CPU_Range);
   function Corners_Argument_Value is new Integer_Argument_Value (Motion_Planner.Max_Corners_Type);

   function Web_Server_Port return GNAT.Sockets.Port_Type
   is (Port_Argument_Value ("--prunt-web-server-port=", 8080));

   function Motion_Planner_CPU return System.Multiprocessors.CPU_Range
   is (CPU_Argument_Value ("--prunt-motion-planner-cpu=", 0));

   function Step_Generator_CPU return System.Multiprocessors.CPU_Range
   is (CPU_Argument_Value ("--prunt-step-generator-cpu=", 0));

   function Max_Planner_Block_Corners
     (Default : Motion_Planner.Max_Corners_Type := 5_000) return Motion_Planner.Max_Corners_Type
   is (Corners_Argument_Value ("--prunt-max-planner-block-corners=", Default));

end Prunt.Command_Line_Arguments;
