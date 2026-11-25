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
with Ada.Strings;
with Ada.Strings.Fixed;

with Prunt.Default_Modules.Internal_Status_Reporter.Status_Keys;

package body Prunt.Default_Modules.Internal_Status_Reporter is

   pragma Extensions_Allowed (On);

   package My_Status_Keys is new Status_Keys;

   use type Ada.Real_Time.Time;

   function Current_Position_Report (Pos : Position) return Virtual_String is
      use Ada.Strings;
      use Ada.Strings.Fixed;
   begin
      return
        +("X:"
          & Trim (Dimensionless'Image (Pos (X_Axis) / mm), Both)
          & " Y:"
          & Trim (Dimensionless'Image (Pos (Y_Axis) / mm), Both)
          & " Z:"
          & Trim (Dimensionless'Image (Pos (Z_Axis) / mm), Both)
          & " E:"
          & Trim (Dimensionless'Image (Pos (E_Axis) / mm), Both));
   end Current_Position_Report;

   procedure Log_Position is
      Pos : constant Position := Get_Position;
   begin
      My_Logger.Log (Current_Position_Report (Pos));
   end Log_Position;

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Status_Emitter);
      end return;
   end Create;

   procedure Report_Print_Estimate (Status_Ref : Status_Manager.Status_Emitter) is
      use all type Print_Time_Estimates.Estimate_Phase;
      use all type Print_Time_Estimates.Print_Progress;

      Estimate : constant Print_Time_Estimates.Print_Time_Estimate := Get_Print_Time_Estimate;
      Running  : constant Boolean := Estimate.Progress = Print_Time_Estimates.Running;
   begin
      Status_Ref.Set_Value
        (My_Status_Keys.Print_Estimate.State,
         Virtual_String'
           (case Estimate.Phase is
              when No_Estimate        => "none",
              when Estimating         => "estimating",
              when Estimated          => "estimated",
              when Estimate_Cancelled => "cancelled"));
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.File_Name, Estimate.File_Name);
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Accounted_For, Estimate.Fraction_Read * 100.0);
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Total_Time, Estimate.Known_Time / s);
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Running, Running);
      Status_Ref.Set_Value
        (My_Status_Keys.Print_Estimate.Time_Left, (if Running then Estimate.Remaining_Time / s else 0.0));
      Status_Ref.Set_Value
        (My_Status_Keys.Print_Estimate.Time_Left_Error, (if Running then Estimate.Error_Bound / s else 0.0));
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Unknown_Waits, Estimate.Unknown_Waits);
      Status_Ref.Set_Value
        (My_Status_Keys.Print_Estimate.Unknown_Waits_Left, (if Running then Estimate.Remaining_Unknown_Waits else 0));
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Waits, Estimate.Waits);
      Status_Ref.Set_Value
        (My_Status_Keys.Print_Estimate.Waits_Left,
         (if Running then Estimate.Remaining_Waits else Virtual_String'("")));
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Problem_Line, Long_Long_Integer (Estimate.Problem_Line));
      Status_Ref.Set_Value (My_Status_Keys.Print_Estimate.Problem, Estimate.Problem);
   end Report_Print_Estimate;

   task body Status_Updater is
      Status_Ref                   : Status_Manager.Status_Emitter;
      Stop_Received                : Boolean := False;
      Next_Status_Report           : Ada.Real_Time.Time;
      Current_Auto_Report_Interval : Duration := 0.0;
      Next_Position_Auto_Report    : Ada.Real_Time.Time := Ada.Real_Time.Time_First;
   begin
      select
         accept Stop;
         Stop_Received := True;
      or
         accept Start (Status_Emitter : Status_Manager.Status_Emitter) do
            Status_Ref := Status_Emitter;
            Next_Status_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Status_Report_Period);
         end Start;
      end select;

      while not Stop_Received loop
         select
            accept Stop;
            Stop_Received := True;
         or
            accept Set_Position_Auto_Report_Interval (Value : Duration) do
               Current_Auto_Report_Interval := Duration'Min (Value, Longest_Auto_Report_Interval);

               if Current_Auto_Report_Interval > 0.0 then
                  Next_Position_Auto_Report :=
                    Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               end if;
            end Set_Position_Auto_Report_Interval;
         or
            delay until Next_Status_Report;

            declare
               Pos : constant Position := Get_Position;
            begin
               for A in Axis_Name loop
                  Status_Ref.Set_Value (My_Status_Keys.Homed (A), Axis_Is_Homed (A));
                  Status_Ref.Set_Value (My_Status_Keys.Position (A), Pos (A) / mm);
               end loop;
               Status_Ref.Set_Value (My_Status_Keys.Print_Status.File_Name, Get_File_Name);
               Status_Ref.Set_Value
                 (My_Status_Keys.Print_Status.Current_Line, Long_Long_Integer (File_Line_Count'(Get_Line)));
               Status_Ref.Set_Value (My_Status_Keys.Print_Status.Paused, Stepgen_Paused);
               Status_Ref.Set_Value (My_Status_Keys.Print_Status.Pause_Waits_For_Resume, Stepgen_Pause_Waits);
               Status_Ref.Set_Value (My_Status_Keys.Live_Overrides.Feedrate_Scale, Live_Feedrate_Scale);
               Status_Ref.Set_Value (My_Status_Keys.Live_Overrides.Flow_Scale, Live_Flow_Scale);
               Status_Ref.Set_Value (My_Status_Keys.Live_Overrides.Maximum_Flow_Scale, Maximum_Live_Flow_Scale);
               Report_Print_Estimate (Status_Ref);
            end;

            Next_Status_Report := Next_Status_Report + Ada.Real_Time.To_Time_Span (Status_Report_Period);
            if Next_Status_Report < Ada.Real_Time.Clock then
               Next_Status_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Status_Report_Period);
            end if;
         or
            when Current_Auto_Report_Interval > 0.0 =>
               delay until Next_Position_Auto_Report;
               Log_Position;

               Next_Position_Auto_Report :=
                 Next_Position_Auto_Report + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               if Next_Position_Auto_Report < Ada.Real_Time.Clock then
                  Next_Position_Auto_Report :=
                    Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               end if;
         end select;
      end loop;
   end Status_Updater;

   overriding
   procedure Finalize (Object : in out Status_Updater_Wrapper) is
   begin
      select
         Object.Updater.Stop;
      or
         delay Worker_Stop_Timeout;
         Abandon_Worker ("The internal status reporter");
      end select;
      --  This is valid since this wrapper will always exist inside a smart pointer. Specifically, we do not have to
      --  worry about the fact that 7.6.1(4) says tasks are stopped before finalization of a master since finalization
      --  here is not happening via finalization of a master.
   exception
      when Tasking_Error =>
         --  An exception has already terminated the updater and was reported by the task termination handler.
         --  Release must still succeed so the controller can reset the hardware.
         null;
   end Finalize;

   protected body Module_Instance is
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter) is
         function Make_Updater_Task return Status_Updater_Wrapper;

         function Make_Updater_Task return Status_Updater_Wrapper is
         begin
            return Result : Status_Updater_Wrapper;
         end Make_Updater_Task;
      begin
         Status_Emitter := Status_Emitter_In;
         Updater.Set (Make_Updater_Task'Access);
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class) is
      begin
         pragma Unreferenced (Self_Ref_In, Planner);
         Updater.Get.Updater.Start (Status_Emitter);
      end Start;

      procedure Set_Position_Auto_Report_Interval (Value : Duration) is
      begin
         Updater.Get.Updater.Set_Position_Auto_Report_Interval (Value);
      end Set_Position_Auto_Report_Interval;

   end Module_Instance;

   overriding
   procedure Process_After_Block (This : Position_Report_Event; Context : Block_End_Context'Class) is
      pragma Unreferenced (This);
   begin
      Context.Wait_For_Idle;
      Context.Log (Current_Position_Report (Get_Position));
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Position_Auto_Report_Event; Context : Block_End_Context'Class) is
   begin
      Context.Wait_For_Idle;

      Module_Instance (This.Module_Instance_Ref.Get.Element.all).Set_Position_Auto_Report_Interval (This.Interval);

      if This.Interval = 0.0 then
         Context.Log_If_Interactive ("Position logging stopped.");
      else
         --  Report the interval the updater uses, which caps longer ones.
         Context.Log_If_Interactive
           (+("Position auto-reporting every "
              & Ada.Strings.Fixed.Trim
                  (Duration'Image (Duration'Min (This.Interval, Longest_Auto_Report_Interval)), Ada.Strings.Both)
              & " seconds started; reports will appear in the log."));
      end if;
   end Process_After_Block;

   procedure Report_Current_Position (Planner : Planner_Interface'Class) is
   begin
      Planner.Flush (Position_Report_Event'(null record));
   end Report_Current_Position;

   procedure Set_Position_Auto_Report
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
   begin
      if S /= 0.0 and then S < 0.1 then
         raise Gcode_Bad_Inputs_Error with "Position auto-report interval must be 0 (disabled) or 0.1 or higher.";
      end if;

      --  Release builds do not range check the conversion below. Dimensionless (Duration'Last) rounds up to the
      --  nearest Dimensionless above Duration'Last, hence >= rather than >.
      if S >= Dimensionless (Duration'Last) then
         raise Gcode_Bad_Inputs_Error
           with "Position auto-report interval must be less than" & Duration'Last'Image & ".";
      end if;

      Planner.Flush (Position_Auto_Report_Event'(Module_Instance_Ref => Self_Ref, Interval => Duration (S)));
   end Set_Position_Auto_Report;

end Prunt.Default_Modules.Internal_Status_Reporter;
