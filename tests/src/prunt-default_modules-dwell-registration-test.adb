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
with Ada.Real_Time;
with Prunt.Gcode_Arguments;
with Prunt.JSON;
with Prunt.Worker_Release_Test_Support;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Dwell.Registration.Test is

   pragma Extensions_Allowed (On);

   use type Ada.Real_Time.Time;

   Module_Name : constant Virtual_String := "Dwell";

   package Recording is new Prunt.Worker_Release_Test_Support.Flush_Recording;

   Cancelling : Boolean := False
   with Atomic, Volatile;
   --  What the test context reports as Cancellation_Is_Active. The tests that set it run sequentially.

   Idle_Waits : Natural := 0
   with Atomic, Volatile;
   --  How many times the test context's Wait_For_Idle has been called.

   Waiting_At_Idle : Boolean := False
   with Atomic, Volatile;
   --  Whether a wait was published as running at the last call of the test context's Wait_For_Idle.

   type Test_Context (Status : not null access constant Status_Manager.Status_Data_Collection) is
     new Block_End_Context with null record;
   --  A block end whose motion has already finished. Wait_For_Idle records whether the wait had started by then.

   overriding
   function Get_Last_Command_Index (This : Test_Context) return Command_Index
   is (0);
   overriding
   procedure Wait_For_Idle (This : Test_Context);
   overriding
   procedure Catch_Up_Planner_State (This : Test_Context) is null;
   overriding
   procedure Prepare_Config_For_Save (This : Test_Context) is null;
   overriding
   procedure Log (This : Test_Context; Message : Virtual_String) is null;
   overriding
   procedure Log_If_Interactive (This : Test_Context; Message : Virtual_String) is null;
   overriding
   function Cancellation_Is_Active (This : Test_Context) return Boolean
   is (Cancelling);
   overriding
   function Extrusion_Is_Allowed (This : Test_Context) return Boolean
   is (True);

   function User_Wait_Status (Status : Status_Manager.Status_Data_Collection) return JSON.JSON_Value
   is (JSON.Read (Status.JSON_Data).Get (Module_Name).Get ("User wait"));
   --  Return the published User wait group. Start must have published it first.

   function Waiting (Status : Status_Manager.Status_Data_Collection) return Boolean
   is (User_Wait_Status (Status).Get ("Waiting"));

   function Wait_Number (Status : Status_Manager.Status_Data_Collection) return Long_Long_Integer
   is (Long_Long_Integer'(User_Wait_Status (Status).Get ("Number").Get));

   function Published_Time_Limit (Status : Status_Manager.Status_Data_Collection) return Dimensionless
   is (User_Wait_Status (Status).Get ("Time limit"));

   overriding
   procedure Wait_For_Idle (This : Test_Context) is
   begin
      Waiting_At_Idle := Waiting (This.Status.all);
      Idle_Waits := @ + 1;
   end Wait_For_Idle;

   protected type Run_State is
      procedure Finish (Error : Virtual_String);
      --  Record that the wait has returned, with the exception it raised or an empty string.

      function Is_Finished return Boolean;

      function Get_Failure return Virtual_String;
   private
      Finished : Boolean := False;
      Failure  : Virtual_String;
   end Run_State;

   protected body Run_State is
      procedure Finish (Error : Virtual_String) is
      begin
         Finished := True;
         Failure := Error;
      end Finish;

      function Is_Finished return Boolean
      is (Finished);

      function Get_Failure return Virtual_String
      is (Failure);
   end Run_State;

   task type Wait_Runner
     (Data    : not null access constant User_Wait;
      Context : not null access constant Test_Context;
      State   : not null access Run_State);
   --  Run the block end of Data, as the step generator does, and record in State when it returns.

   task body Wait_Runner is
   begin
      Data.Process_After_Block (Context.all);
      State.Finish ("");
   exception
      when E : others =>
         State.Finish (VSS.Strings.Conversions.To_Virtual_String (Ada.Exceptions.Exception_Information (E)));
   end Wait_Runner;

   function Eventually
     (Condition : not null access function return Boolean; Timeout : Duration := 10.0) return Boolean;
   --  Return whether Condition becomes True within Timeout.

   function Eventually (Condition : not null access function return Boolean; Timeout : Duration := 10.0) return Boolean
   is
      Deadline : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Timeout);
   begin
      loop
         if Condition.all then
            return True;
         end if;
         exit when Ada.Real_Time.Clock > Deadline;
         delay 0.001;
      end loop;
      return False;
   end Eventually;

   function Create_Instance
     (Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance_Shared_Pointers.Ref;
   --  Create an initialized but not started instance that publishes through Emitter.

   function Create_Instance
     (Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance_Shared_Pointers.Ref
   is
      function Create return My_Modules.Module_Instance_Parent'Class;

      function Create return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize (Emitter);
         end return;
      end Create;
   begin
      return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
         Result.Set (Create'Access);
      end return;
   end Create_Instance;

   procedure Dispatch
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Recording.Recording_Planner;
      Line     : Virtual_String);
   --  Dispatch an M0 or M1 line to Instance, keeping the event it flushes in Planner.

   procedure Dispatch
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Recording.Recording_Planner;
      Line     : Virtual_String)
   is
      Args   : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
      Number : constant Gcode_Arguments.Argument_Integer := Args.Consume_Integer ('M');
   begin
      Planner.Flushed.Clear;
      Gcode_Dispatch (Module'(My_Modules.Module with null record), Instance, Args, Planner, ('M', Number));
      Gcode_Arguments.Validate_All_Consumed (Args);
   end Dispatch;

   procedure Test_Gcode_Variants (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Flushed : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Flushed'Unchecked_Access);
      Live    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Status.Get_Emitter (Module_Name));

      procedure Check_Accepted (Line : Virtual_String; Time_Limit : Duration);
      --  Check that Line queues a wait for the user with Time_Limit.

      procedure Check_Rejected (Line : Virtual_String);
      --  Check that Line is rejected without queuing anything.

      procedure Check_Accepted (Line : Virtual_String; Time_Limit : Duration) is
         Text : constant String := VSS.Strings.Conversions.To_UTF_8_String (Line);
      begin
         Dispatch (Live, Planner, Line);
         T.Assert
           (not Flushed.Is_Empty and then Flushed.Element in User_Wait,
            Text & " must queue a wait for the user at the end of the moves before it");
         if not Flushed.Is_Empty and then Flushed.Element in User_Wait then
            T.Assert
              (User_Wait (Flushed.Element).Time_Limit = Time_Limit,
               Text & " queued a time limit of" & User_Wait (Flushed.Element).Time_Limit'Image & " s");
         end if;
      end Check_Accepted;

      procedure Check_Rejected (Line : Virtual_String) is
         Text : constant String := VSS.Strings.Conversions.To_UTF_8_String (Line);
      begin
         Dispatch (Live, Planner, Line);
         T.Fail (Text & " must be rejected");
      exception
         when Gcode_Bad_Inputs_Error =>
            T.Assert (Flushed.Is_Empty, Text & " must not queue anything");
      end Check_Rejected;
   begin
      T.Register;

      for Code in 0 .. 1 loop
         declare
            Command : constant Virtual_String := (if Code = 0 then "M0" else "M1");
         begin
            Check_Accepted (Command, 0.0);
            Check_Accepted (Command & " S2.5", 2.5);
            Check_Accepted (Command & " S30", 30.0);
            Check_Accepted (Command & " P500", 0.5);
            Check_Accepted (Command & " P0.5", 0.000_5);
            --  As in Marlin, a zero time waits until the user continues.
            Check_Accepted (Command & " S0", 0.0);
            Check_Accepted (Command & " P0", 0.0);
            --  A limit too long to add to the clock is cut to one that cannot pass in practice.
            Check_Accepted (Command & " S99999999999", Longest_User_Wait_Limit);
            Check_Rejected (Command & " S1 P1");
            Check_Rejected (Command & " S-1");
            Check_Rejected (Command & " P-0.5");
            Check_Rejected (Command & " X1");
         end;
      end loop;

      declare
         Description : constant Block_End_Description :=
           Describe_Block_End (User_Wait'(Module_Instance_Ref => Live, Time_Limit => 5.0));
      begin
         T.Assert
           (Description.Unknown_Duration and then Description.Known_Duration = 0.0 * s,
            "an estimate cannot know when the user continues, even with a time limit");
         T.Assert (Description.Reason = "Waiting for the user", "wrong block end reason for an estimate");
         T.Assert (not Description.Ends_Run, "a wait for the user does not end the run");
      end;
   end Test_Gcode_Variants;

   procedure Test_Continue (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : aliased constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Flushed : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Flushed'Unchecked_Access);
      Context : aliased constant Test_Context := (Status => Status'Unchecked_Access);
      Live    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Status.Get_Emitter (Module_Name));
      Planner_For_Start : Prunt.Worker_Release_Test_Support.Unused_Planner;

      procedure Check_Refused (Wait : Long_Long_Integer; Message : String);
      --  Check that continuing Wait is refused with Message.

      procedure Check_Refused (Wait : Long_Long_Integer; Message : String) is
      begin
         Continue_User_Wait (Live, Wait);
         T.Fail ("continuing wait" & Wait'Image & " must be refused");
      exception
         when E : Gcode_Bad_Inputs_Error =>
            T.Assert
              (Ada.Exceptions.Exception_Message (E) = Message,
               "wrong refusal: " & Ada.Exceptions.Exception_Message (E));
      end Check_Refused;
   begin
      --  Sequential, as the tests share the test context's flags.
      T.Register (Parallelize => False);
      Cancelling := False;
      Idle_Waits := 0;

      Module_Instance (Live.Get.Element.all).Start (Live.Weak, Planner_For_Start);
      T.Assert (not Waiting (Status), "a started instance must publish that nothing is waiting");
      Check_Refused (Wait_Number (Status) + 1, "Nothing is waiting for you to continue it.");

      Dispatch (Live, Planner, "M0");

      declare
         Data     : aliased constant User_Wait := User_Wait (Flushed.Element);
         State    : aliased Run_State;
         Previous : constant Long_Long_Integer := Wait_Number (Status);

         function Is_Waiting return Boolean
         is (Waiting (Status));

         function Is_Finished return Boolean
         is (State.Is_Finished);
      begin
         declare
            Runner : Wait_Runner (Data'Access, Context'Access, State'Access);
            pragma Unreferenced (Runner);
         begin
            T.Assert (Eventually (Is_Waiting'Access), "M0 must publish that it waits");
            T.Assert (Idle_Waits = 1 and then not Waiting_At_Idle, "M0 must wait for its moves to finish first");
            T.Assert (Wait_Number (Status) = Previous + 1, "each wait must get the next number");
            T.Assert (Published_Time_Limit (Status) = 0.0, "M0 without a time must publish no time limit");

            declare
               Checker : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
                 Create_Instance (Status.Get_Emitter (Module_Name));
               pragma Unreferenced (Checker);
            begin
               T.Assert (Waiting (Status), "creating an instance to check a config must not clear a running wait");
            end;

            --  A click meant for an earlier wait must not continue this one.
            Check_Refused (Previous, "That wait has already ended. Another one is waiting now.");
            T.Assert (not State.Is_Finished and then Waiting (Status), "a refused continue must not end the wait");

            Continue_User_Wait (Live, Previous + 1);
            T.Assert (Eventually (Is_Finished'Access), "continuing the wait must end it");
         exception
            when others =>
               --  End the wait, so that leaving this block does not wait for the runner forever.
               Cancelling := True;
               raise;
         end;

         Cancelling := False;
         T.Assert
           (State.Get_Failure.Is_Empty,
            "the wait raised " & VSS.Strings.Conversions.To_UTF_8_String (State.Get_Failure));
         T.Assert (not Waiting (Status), "a continued wait must publish that nothing is waiting");
         T.Assert (Wait_Number (Status) = Previous + 1, "the number of the last wait must stay published");
         Check_Refused (Previous + 1, "Nothing is waiting for you to continue it.");
      end;
   end Test_Continue;

   procedure Test_Time_Limit (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : aliased constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Flushed : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Flushed'Unchecked_Access);
      Context : aliased constant Test_Context := (Status => Status'Unchecked_Access);
      Live    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Status.Get_Emitter (Module_Name));
      Planner_For_Start : Prunt.Worker_Release_Test_Support.Unused_Planner;

      procedure Check_Times_Out (Line : Virtual_String);
      --  Check that the wait that Line queues, with a limit of 50 ms, ends by itself once the limit has passed.

      procedure Check_Times_Out (Line : Virtual_String) is
         Text : constant String := VSS.Strings.Conversions.To_UTF_8_String (Line);
      begin
         Dispatch (Live, Planner, Line);

         declare
            Data  : aliased constant User_Wait := User_Wait (Flushed.Element);
            State : aliased Run_State;
            Start : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
            Took  : Duration;

            function Is_Finished return Boolean
            is (State.Is_Finished);
         begin
            declare
               Runner : Wait_Runner (Data'Access, Context'Access, State'Access);
               pragma Unreferenced (Runner);
            begin
               T.Assert (Eventually (Is_Finished'Access), Text & " must continue by itself at its time limit");
            exception
               when others =>
                  Cancelling := True;
                  raise;
            end;

            Took := Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Start);
            Cancelling := False;
            T.Assert (State.Get_Failure.Is_Empty, Text & " must not raise");
            T.Assert (Took >= 0.05, Text & " must wait for its time limit, took" & Took'Image);
            T.Assert (not Waiting (Status), Text & " must publish that nothing is waiting once it timed out");
         end;
      end Check_Times_Out;
   begin
      T.Register (Parallelize => False);
      Cancelling := False;
      Module_Instance (Live.Get.Element.all).Start (Live.Weak, Planner_For_Start);

      Check_Times_Out ("M0 P50");
      Check_Times_Out ("M1 S0.05");
   end Test_Time_Limit;

   procedure Test_Cancellation (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : aliased constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Flushed : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Flushed'Unchecked_Access);
      Context : aliased constant Test_Context := (Status => Status'Unchecked_Access);
      Live    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Status.Get_Emitter (Module_Name));
      Planner_For_Start : Prunt.Worker_Release_Test_Support.Unused_Planner;
   begin
      T.Register (Parallelize => False);
      Cancelling := False;
      Module_Instance (Live.Get.Element.all).Start (Live.Weak, Planner_For_Start);
      Dispatch (Live, Planner, "M0");

      declare
         Data  : aliased constant User_Wait := User_Wait (Flushed.Element);
         State : aliased Run_State;

         function Is_Waiting return Boolean
         is (Waiting (Status));

         function Is_Finished return Boolean
         is (State.Is_Finished);
      begin
         declare
            Runner : Wait_Runner (Data'Access, Context'Access, State'Access);
            pragma Unreferenced (Runner);
         begin
            T.Assert (Eventually (Is_Waiting'Access), "M0 must publish that it waits");
            --  The step generator can not pause or reset until the wait returns.
            Cancelling := True;
            T.Assert (Eventually (Is_Finished'Access), "cancellation must end a wait for the user");
         exception
            when others =>
               Cancelling := True;
               raise;
         end;

         T.Assert (State.Get_Failure.Is_Empty, "a cancelled wait must not raise");
         T.Assert (not Waiting (Status), "a cancelled wait must publish that nothing is waiting");

         --  A wait reached once cancellation has begun does not start.
         declare
            Previous : constant Long_Long_Integer := Wait_Number (Status);
         begin
            Data.Process_After_Block (Context);
            T.Assert
              (Wait_Number (Status) = Previous and then not Waiting (Status),
               "a wait reached during cancellation must not start");
         end;
         Cancelling := False;
      exception
         when others =>
            Cancelling := False;
            raise;
      end;
   end Test_Cancellation;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Gcode_Variants'Unrestricted_Access,
         Test_Continue'Unrestricted_Access,
         Test_Time_Limit'Unrestricted_Access,
         Test_Cancellation'Unrestricted_Access];
   end All_Tests;

end Prunt.Default_Modules.Dwell.Registration.Test;
