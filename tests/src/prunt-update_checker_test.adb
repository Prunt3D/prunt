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

with Ada.Directories;
with Ada.Real_Time;
with Ada.Strings.Fixed;
with Prunt.Curl;
with Prunt.Logger;
with Prunt.Logger.Test_Control;
with Prunt.Update_Checker;
with Trendy_Test; use Trendy_Test;
with Util.Http.Clients.Curl;
with Util.Files;
with Util.Http.Clients.Mockups;

package body Prunt.Update_Checker_Test is

   pragma Extensions_Allowed (On);

   --  The checkers below get their GitHub reply from Util's file-backed HTTP manager, which replaces the process-wide
   --  default manager and reads a single file, so these tests are not run in parallel with each other.

   Byte_EF : constant Character := Character'Val (16#EF#);
   Byte_BB : constant Character := Character'Val (16#BB#);
   Byte_BF : constant Character := Character'Val (16#BF#);
   Byte_FF : constant Character := Character'Val (16#FF#);

   protected Log_Record is
      procedure Add (Message : Virtual_String);
      procedure Clear;
      function First_Message return Virtual_String;
      function Has_Message return Boolean;
   private
      Stored : Boolean := False;
      First  : Virtual_String;
   end Log_Record;

   protected body Log_Record is
      procedure Add (Message : Virtual_String) is
      begin
         if not Stored then
            Stored := True;
            First := Message;
         end if;
      end Add;

      procedure Clear is
      begin
         Stored := False;
         First := "";
      end Clear;

      function First_Message return Virtual_String
      is (First);

      function Has_Message return Boolean
      is (Stored);
   end Log_Record;

   type Checker_Outcome is record
      Answered         : Boolean := False;
      Update_Available : Boolean := False;
      Update_URL       : Virtual_String;
      Failed           : Boolean := False;
      Failure          : Virtual_String;
      Logged           : Boolean := False;
      Log_Message      : Virtual_String;
      Still_Callable   : Boolean := False;
   end record;

   function Contains (Message : Virtual_String; Pattern : String) return Boolean
   is (Ada.Strings.Fixed.Index (Conversions.To_UTF_8_String (Message), Pattern) > 0);

   function Run_Checker (Response_Body : String; Expected_Tag : String) return Checker_Outcome is
      --  Start a GitHub update checker whose request gets Response_Body, wait until it publishes a result, or a
      --  failure and logs a message, then stop it.
      Response_Path : constant String := Next_Test_Filename;
      Outcome       : Checker_Outcome;

      procedure Restore is
      begin
         Util.Http.Clients.Curl.Register;
         if Ada.Directories.Exists (Response_Path) then
            Ada.Directories.Delete_File (Response_Path);
         end if;
      end Restore;
   begin
      Util.Files.Write_File (Response_Path, Response_Body);
      --  Prunt.Curl registers curl once, which must not replace the mock after it is registered.
      Prunt.Curl.Initializer.Wait_For_Initialization;
      Util.Http.Clients.Mockups.Register;
      Util.Http.Clients.Mockups.Set_File (Response_Path);
      Log_Record.Clear;

      declare
         package Test_Logger is new Prunt.Logger;
         package Test_Logger_Control is new Test_Logger.Test_Control;

         procedure Record_Message (Message : Virtual_String) is
         begin
            Log_Record.Add (Message);
         end Record_Message;

         Log_Handle : Test_Logger.Handle;
      begin
         Log_Handle.Set_Receiver (Record_Message'Access);

         declare
            package Checker is new
              Prunt.Update_Checker
                (My_Logger => Test_Logger,
                 Details   => (Method => Github, Repository => +"Prunt3D/prunt", Expected_Tag => +Expected_Tag));

            use type Ada.Real_Time.Time;

            Deadline : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.Seconds (30);
         begin
            loop
               declare
                  Result : constant Checker.Check_Result := Checker.Latest_Result;
               begin
                  case Result.State is
                     when Checker.Pending =>
                        null;

                     when Checker.Checked =>
                        Outcome.Answered := True;
                        Outcome.Update_Available := Result.Update_Available;
                        Outcome.Update_URL := Result.Update_URL;

                     when Checker.Failed  =>
                        --  The checker is waiting to retry once this is published.
                        Outcome.Failed := True;
                        Outcome.Failure := Result.Failure;
                  end case;
               end;

               exit when
                 Outcome.Answered
                 or else (Outcome.Failed and then Log_Record.Has_Message)
                 or else Ada.Real_Time.Clock > Deadline;
               delay 0.01;
            end loop;

            Outcome.Logged := Log_Record.Has_Message;
            Outcome.Log_Message := Log_Record.First_Message;
            Outcome.Still_Callable := Checker.Checker'Callable;
            abort Checker.Checker;
         exception
            when others =>
               abort Checker.Checker;
               raise;
         end;

         Test_Logger_Control.Stop;
      exception
         when others =>
            Test_Logger_Control.Stop;
            raise;
      end;

      Restore;
      return Outcome;
   exception
      when others =>
         Restore;
         raise;
   end Run_Checker;

   procedure Test_Current_Release_Is_Not_An_Update (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);

      Outcome : constant Checker_Outcome :=
        Run_Checker
          ("{""tag_name"":""v1.0.0"",""html_url"":""https://github.com/Prunt3D/prunt/releases/tag/v1.0.0""}",
           Expected_Tag => "v1.0.0");

      T.Assert (Outcome.Answered, "Checker did not answer: " & Conversions.To_UTF_8_String (Outcome.Log_Message));
      T.Assert (not Outcome.Update_Available);
   end Test_Current_Release_Is_Not_An_Update;

   procedure Test_Newer_Release_Is_Reported (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);

      Outcome : constant Checker_Outcome :=
        Run_Checker
          ("{""tag_name"":""v2.0.0"",""html_url"":""https://github.com/Prunt3D/prunt/releases/tag/v2.0.0""}",
           Expected_Tag => "v1.0.0");

      T.Assert (Outcome.Answered, "Checker did not answer: " & Conversions.To_UTF_8_String (Outcome.Log_Message));
      T.Assert (Outcome.Update_Available);
      T.Assert (Outcome.Update_URL = "https://github.com/Prunt3D/prunt/releases/tag/v2.0.0");
   end Test_Newer_Release_Is_Reported;

   procedure Test_No_Check_Reports_No_Update (T : in out Trendy_Test.Operation'Class) is
      package Test_Logger is new Prunt.Logger;
      package Test_Logger_Control is new Test_Logger.Test_Control;

      function No_Check return Update_Check_Details is
      begin
         --  This is returned by a call because GNAT 16.2 crashes on the GitHub component selections in the instance
         --  when the actual is the static aggregate, as the controller's formal never is.
         return (Method => None);
      end No_Check;
   begin
      T.Register;

      declare
         package Checker is new Prunt.Update_Checker (My_Logger => Test_Logger, Details => No_Check);

         use type Checker.Check_State;

         Result : constant Checker.Check_Result := Checker.Latest_Result;
      begin
         T.Assert (Result.State = Checker.Checked, "State = " & Result.State'Image);
         T.Assert (not Result.Update_Available);
         T.Assert (Result.Update_URL = "");
      end;

      Test_Logger_Control.Stop;
   exception
      when others =>
         Test_Logger_Control.Stop;
         raise;
   end Test_No_Check_Reports_No_Update;

   procedure Test_Non_UTF_8_Parse_Error_Is_Logged (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);

      --  A UTF-8 byte order mark, as a TLS-inspecting proxy's block page might start with. GNATCOLL.JSON names the
      --  lone first byte in its "unexpected character" message, which is not UTF-8.
      Outcome : constant Checker_Outcome :=
        Run_Checker (Byte_EF & Byte_BB & Byte_BF & "<html>Blocked</html>", Expected_Tag => "v1.0.0");

      T.Assert (not Outcome.Answered);
      T.Assert (Outcome.Failed, "Checker published no failure");
      T.Assert
        (Contains (Outcome.Failure, "unexpected character '\xEF'"), Conversions.To_UTF_8_String (Outcome.Failure));
      T.Assert (Outcome.Logged, "Checker logged nothing");
      T.Assert
        (Contains (Outcome.Log_Message, "Exception in update checker, retrying in 60 minutes:"),
         Conversions.To_UTF_8_String (Outcome.Log_Message));
      T.Assert
        (Contains (Outcome.Log_Message, "unexpected character '\xEF'"),
         Conversions.To_UTF_8_String (Outcome.Log_Message));
      T.Assert (Outcome.Still_Callable, "Checker ended after logging");
   end Test_Non_UTF_8_Parse_Error_Is_Logged;

   procedure Test_Non_UTF_8_Release_URL_Is_Logged (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);

      --  The JSON reader does not check that strings are UTF-8.
      Outcome : constant Checker_Outcome :=
        Run_Checker
          ("{""tag_name"":""v2.0.0"",""html_url"":""https://github.com/" & Byte_FF & """}", Expected_Tag => "v1.0.0");

      T.Assert (not Outcome.Answered);
      T.Assert (Outcome.Failed, "Checker published no failure");
      T.Assert (Contains (Outcome.Failure, "CONSTRAINT_ERROR"), Conversions.To_UTF_8_String (Outcome.Failure));
      T.Assert (Outcome.Logged, "Checker logged nothing");
      T.Assert
        (Contains (Outcome.Log_Message, "CONSTRAINT_ERROR"),
         Conversions.To_UTF_8_String (Outcome.Log_Message));
      T.Assert (Outcome.Still_Callable, "Checker ended after logging");
   end Test_Non_UTF_8_Release_URL_Is_Logged;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Current_Release_Is_Not_An_Update'Access,
         Test_Newer_Release_Is_Reported'Access,
         Test_No_Check_Reports_No_Update'Access,
         Test_Non_UTF_8_Parse_Error_Is_Logged'Access,
         Test_Non_UTF_8_Release_URL_Is_Logged'Access];
   end All_Tests;

end Prunt.Update_Checker_Test;
