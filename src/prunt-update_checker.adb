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
with Ada.Exceptions;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Strings.Unbounded;
with GNATCOLL.JSON; use GNATCOLL.JSON;
with Prunt.Curl;
with Util.Http.Clients;
with VSS.Strings.Conversions;

package body Prunt.Update_Checker is

   pragma Extensions_Allowed (On);

   function To_Log_Text (Item : String) return Virtual_String;
   --  Return the UTF-8 String Item as a Virtual_String when it is well-formed, and otherwise Item with each byte
   --  outside ASCII written as a \xHH escape. An exception message can hold raw bytes of the response, such as the
   --  byte that GNATCOLL.JSON names in "unexpected character", so it can not be converted directly.

   procedure Fetch_Latest_Release (Update_Available : out Boolean; Update_URL : out Virtual_String);
   --  Ask GitHub for the latest release of Details.Repository. Update_Available is True when its tag is not
   --  Details.Expected_Tag, and Update_URL is the address of its page.

   protected Latest is
      procedure Set_Result (Update_Available : Boolean; Update_URL : Virtual_String);
      procedure Set_Failure (Failure : Virtual_String);
      --  Keep the result of an earlier successful check if there is one.
      function Get return Check_Result;
   private
      Result : Check_Result :=
        (case Details.Method is
           when None   => (State => Checked, Update_Available => False, Update_URL => ""),
           when Github => (State => Pending));
   end Latest;

   protected body Latest is
      procedure Set_Result (Update_Available : Boolean; Update_URL : Virtual_String) is
      begin
         Result := (State => Checked, Update_Available => Update_Available, Update_URL => Update_URL);
      end Set_Result;

      procedure Set_Failure (Failure : Virtual_String) is
      begin
         if Result.State /= Checked then
            Result := (State => Failed, Failure => Failure);
         end if;
      end Set_Failure;

      function Get return Check_Result
      is (Result);
   end Latest;

   function Latest_Result return Check_Result
   is (Latest.Get);

   function To_Log_Text (Item : String) return Virtual_String is
   begin
      return Conversions.To_Virtual_String (Item);
   exception
      when Constraint_Error =>
         --  VSS raises this for ill-formed UTF-8, in every build profile.
         declare
            Hex_Digits : constant String (1 .. 16) := "0123456789ABCDEF";
            Escaped    : Ada.Strings.Unbounded.Unbounded_String;
         begin
            for C of Item loop
               if Character'Pos (C) < 16#80# then
                  Ada.Strings.Unbounded.Append (Escaped, C);
               else
                  Ada.Strings.Unbounded.Append
                    (Escaped,
                     "\x" & Hex_Digits (Character'Pos (C) / 16 + 1) & Hex_Digits (Character'Pos (C) mod 16 + 1));
               end if;
            end loop;

            return Conversions.To_Virtual_String (Ada.Strings.Unbounded.To_String (Escaped));
         end;
   end To_Log_Text;

   procedure Fetch_Latest_Release (Update_Available : out Boolean; Update_URL : out Virtual_String) is
      Client   : Util.Http.Clients.Client;
      Response : Util.Http.Clients.Response;
   begin
      --  libcurl has no transfer timeout by default, so a connection that stalls after the request is sent would block
      --  the Checker task forever and its retry would never run.
      Client.Set_Timeout (30.0);
      Client.Add_Header ("User-Agent", "Prunt3D");
      --  Get puts the reply in Response, and the request state it leaves in Client is not needed.
      pragma Warnings (Off, "*modified by call, but value might not be referenced");
      Client.Get
        ("https://api.github.com/repos/" & Conversions.To_UTF_8_String (Details.Repository) & "/releases/latest",
         Response);
      pragma Warnings (On, "*modified by call, but value might not be referenced");

      declare
         Response_JSON : constant JSON_Value := Read (Response.Get_Body);
      begin
         Update_Available :=
           Conversions.To_UTF_8_String (Details.Expected_Tag) /= String'(Get (Response_JSON, "tag_name"));
         --  The JSON reader does not check that strings are UTF-8, so this conversion can raise. It is done here so
         --  that it raises in the retry handler of Checker and not in a caller of Latest_Result.
         Update_URL := Conversions.To_Virtual_String (String'(Get (Response_JSON, "html_url")));
      end;
   end Fetch_Latest_Release;

   task body Checker is
   begin
      case Details.Method is
         when None   =>
            --  Latest starts with the result for this method.
            null;

         when Github =>
            Curl.Initializer.Wait_For_Initialization;

            loop
               declare
                  Next_Check_Time : constant Ada.Real_Time.Time := Clock + Minutes (24 * 60);
                  Latest_Is_New   : Boolean;
                  Latest_URL      : Virtual_String;
               begin
                  --  The HTTP client is declared in Fetch_Latest_Release, and not here, because the handler below
                  --  does not cover the declarative part of its block and creating a client raises when
                  --  curl_easy_init fails.
                  Fetch_Latest_Release (Latest_Is_New, Latest_URL);
                  Latest.Set_Result (Latest_Is_New, Latest_URL);

                  delay until Next_Check_Time;
               exception
                  when E : others =>
                     --  A raise in here would end the task, and the controller treats that as fatal.
                     My_Logger.Log
                       (To_Log_Text
                          ("Exception in update checker, retrying in 60 minutes:"
                           & Ada.Characters.Latin_1.CR
                           & Ada.Characters.Latin_1.LF
                           & Ada.Exceptions.Exception_Information (E)));
                     Latest.Set_Failure
                       (To_Log_Text (Ada.Exceptions.Exception_Name (E) & ": " & Ada.Exceptions.Exception_Message (E)));
                     delay 3600.0;
               end;
            end loop;
      end case;
   end Checker;

end Prunt.Update_Checker;
