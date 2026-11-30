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

with Ada.Real_Time;
with Prunt.Default_Modules.Dwell.Status_Keys;

package body Prunt.Default_Modules.Dwell is

   pragma Extensions_Allowed (On);

   package My_Status_Keys is new Status_Keys;

   protected User_Wait_Numbers is
      procedure Take (Number : out Long_Long_Integer);
      --  Return the next wait number, counted from 1 across every instance of this package, so that a continue
      --  request for a wait of an earlier run never matches one of a later run.

      function Last return Long_Long_Integer;
      --  Return the number taken last, or 0 before any.
   private
      Count : Long_Long_Integer := 0;
   end User_Wait_Numbers;

   protected body User_Wait_Numbers is
      procedure Take (Number : out Long_Long_Integer) is
      begin
         Count := @ + 1;
         Number := Count;
      end Take;

      function Last return Long_Long_Integer
      is (Count);
   end User_Wait_Numbers;

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Status_Emitter);
      end return;
   end Create;

   procedure Publish_User_Wait
     (Status_Emitter : Status_Manager.Status_Emitter;
      Waiting        : Boolean;
      Number         : Long_Long_Integer;
      Time_Limit     : Duration);
   --  Publish the state of the user wait.

   procedure Publish_User_Wait
     (Status_Emitter : Status_Manager.Status_Emitter;
      Waiting        : Boolean;
      Number         : Long_Long_Integer;
      Time_Limit     : Duration) is
   begin
      --  The number and the limit come first, so that a client that sees the wait running also sees which it is.
      Status_Emitter.Set_Value (My_Status_Keys.User_Wait.Number, Number);
      Status_Emitter.Set_Value (My_Status_Keys.User_Wait.Time_Limit, Dimensionless (Time_Limit));
      Status_Emitter.Set_Value (My_Status_Keys.User_Wait.Waiting, Waiting);
   end Publish_User_Wait;

   protected body Module_Instance is
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter) is
      begin
         Status_Emitter := Status_Emitter_In;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Self_Ref_In, Planner);
      begin
         Publish_User_Wait (Status_Emitter, False, User_Wait_Numbers.Last, 0.0);
      end Start;

      procedure Begin_User_Wait (Time_Limit : Duration) is
      begin
         User_Wait_Numbers.Take (Running_Wait);
         Continued := False;
         Publish_User_Wait (Status_Emitter, True, Running_Wait, Time_Limit);
      end Begin_User_Wait;

      function User_Wait_Continued return Boolean
      is (Continued);

      procedure End_User_Wait is
      begin
         Publish_User_Wait (Status_Emitter, False, Running_Wait, 0.0);
         Running_Wait := 0;
         Continued := False;
      end End_User_Wait;

      procedure Continue_User_Wait (Wait : Long_Long_Integer; Result : out Continue_Result) is
      begin
         if Running_Wait = 0 then
            Result := No_Wait;
         elsif Wait /= Running_Wait then
            Result := Other_Wait;
         else
            Continued := True;
            Result := Wait_Continued;
         end if;
      end Continue_User_Wait;
   end Module_Instance;

   procedure Continue_User_Wait (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Wait : Long_Long_Integer)
   is
      Result : Continue_Result;
   begin
      Module_Instance (Self_Ref.Get.Element.all).Continue_User_Wait (Wait, Result);

      case Result is
         when Wait_Continued =>
            null;

         when No_Wait        =>
            raise Gcode_Bad_Inputs_Error with "Nothing is waiting for you to continue it.";

         when Other_Wait     =>
            raise Gcode_Bad_Inputs_Error with "That wait has already ended. Another one is waiting now.";
      end case;
   end Continue_User_Wait;

   overriding
   procedure Process_After_Block (This : User_Wait; Context : Block_End_Context'Class) is
      use type Ada.Real_Time.Time;

      Instance : Module_Instance renames Module_Instance (This.Module_Instance_Ref.Get.Element.all);
      Deadline : Ada.Real_Time.Time;
   begin
      --  As Marlin does, so that the machine stands still while it waits, and a time limit starts once it does.
      Context.Wait_For_Idle;

      if Context.Cancellation_Is_Active then
         return;
      end if;

      Deadline := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (This.Time_Limit);
      Instance.Begin_User_Wait (This.Time_Limit);

      begin
         if This.Time_Limit = 0.0 then
            Context.Log ("Waiting for you to continue from the web interface.");
         else
            Context.Log
              (+("Waiting for you to continue from the web interface, or for "
                 & Number_Image (Dimensionless (This.Time_Limit))
                 & " s."));
         end if;

         loop
            exit when Instance.User_Wait_Continued;

            if This.Time_Limit /= 0.0 and then Ada.Real_Time.Clock >= Deadline then
               Context.Log_If_Interactive ("Continuing, as the time limit has passed.");
               exit;
            end if;

            --  The step generator can not pause or reset until this returns, so cancellation and shutdown would
            --  otherwise wait for a user who may never come.
            if Context.Cancellation_Is_Active then
               Context.Log_If_Interactive ("Stopped waiting for you because G-code was cancelled.");
               exit;
            end if;

            declare
               Next_Poll : constant Ada.Real_Time.Time :=
                 Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (User_Wait_Poll_Period);
            begin
               delay until (if This.Time_Limit /= 0.0 and then Deadline < Next_Poll then Deadline else Next_Poll);
            end;
         end loop;
      exception
         when others =>
            Instance.End_User_Wait;
            raise;
      end;

      Instance.End_User_Wait;
   end Process_After_Block;

   procedure Queue_User_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
   begin
      --  Written as a negated comparison so that NaN is refused.
      if not (S >= 0.0) then
         raise Gcode_Bad_Inputs_Error with "Negative wait times are not allowed.";
      end if;

      Planner.Flush
        (User_Wait'
           (Module_Instance_Ref => Self_Ref,
            Time_Limit          =>
              (if S >= Dimensionless (Longest_User_Wait_Limit) then Longest_User_Wait_Limit else Duration (S))));
   end Queue_User_Wait;

   procedure Stop_And_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class) is
   begin
      Queue_User_Wait (Self_Ref, Planner, 0.0);
   end Stop_And_Wait;

   procedure Stop_And_Wait_Seconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
   begin
      Queue_User_Wait (Self_Ref, Planner, S);
   end Stop_And_Wait_Seconds;

   procedure Stop_And_Wait_Milliseconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; P : Dimensionless)
   is
   begin
      Queue_User_Wait (Self_Ref, Planner, P * ms / s);
   end Stop_And_Wait_Milliseconds;

   procedure Conditional_Stop_And_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class) is
   begin
      Stop_And_Wait (Self_Ref, Planner);
   end Conditional_Stop_And_Wait;

   procedure Conditional_Stop_And_Wait_Seconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
   begin
      Stop_And_Wait_Seconds (Self_Ref, Planner, S);
   end Conditional_Stop_And_Wait_Seconds;

   procedure Conditional_Stop_And_Wait_Milliseconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; P : Dimensionless)
   is
   begin
      Stop_And_Wait_Milliseconds (Self_Ref, Planner, P);
   end Conditional_Stop_And_Wait_Milliseconds;

   procedure No_Operation (Planner : Planner_Interface'Class) is
      pragma Unreferenced (Planner);
   begin
      null;
   end No_Operation;

   procedure Dwell_Seconds (Planner : Planner_Interface'Class; S : Dimensionless) is
   begin
      if S < 0.0 then
         raise Gcode_Bad_Inputs_Error with "Negative dwell times are not allowed.";
      end if;

      --  A dwell does not move, so it is not checked against the workspace. An unhomed axis can still be outside it,
      --  and the planner's bounds error would stop the machine.
      Planner.Add_Corner
        (Pos           => Planner.Get_Last_Position,
         Feedrate      => 1.0 * mm / Prunt.s,
         Dwell_After   => S * Prunt.s,
         Ignore_Bounds => True);
   end Dwell_Seconds;

   procedure Dwell_Milliseconds (Planner : Planner_Interface'Class; P : Dimensionless) is
   begin
      Dwell_Seconds (Planner, S => P * ms / s);
   end Dwell_Milliseconds;

end Prunt.Default_Modules.Dwell;
