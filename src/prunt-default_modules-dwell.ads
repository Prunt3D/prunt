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

with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Status_Manager;

generic
package Prunt.Default_Modules.Dwell is

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance with private
   with Annotate => (Prunt_Config, Module_Instance);

   procedure Continue_User_Wait (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Wait : Long_Long_Integer);
   --  End the M0 or M1 wait numbered Wait, as the status reports it, for the web interface. Raise
   --  Gcode_Bad_Inputs_Error with the reason if that wait is not running, such as one that has timed out, so that a
   --  request sent for a wait that has ended never ends a later one. Self_Ref must designate a Module_Instance of this
   --  package.

private

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance that keeps Status_Emitter without publishing.

   type Status_User_Wait is record
      Waiting : Boolean;
      --  True while `M0` or `M1` waits for you to continue it from the web interface.

      Number : Long_Long_Integer;
      --  Number of the latest wait, counted from 1 since Prunt started. The web interface names the wait it
      --  continues, so that a click meant for a wait that has just ended does not continue the next one.

      Time_Limit : Dimensionless with Annotate => (Prunt_Config, Unit, "s");
      --  Longest time that the running wait lasts before it continues by itself, or 0 when it waits until you
      --  continue it.
   end record;

   type Module_Status is record
      User_Wait : Status_User_Wait;
   end record
   with Annotate => (Prunt_Config, Root_Status);

   Longest_User_Wait_Limit : constant Duration := Longest_Auto_Report_Interval;
   --  A longer time limit is cut to this, about 32 years, as the clock plus a limit near Duration'Last overflows.

   User_Wait_Poll_Period : constant Duration := 0.01;
   --  How often a wait checks whether it has been continued or cancelled.

   type Continue_Result is (Wait_Continued, No_Wait, Other_Wait);
   --  Wait_Continued: the wait named by the request was running and now ends.
   --  No_Wait: no wait is running.
   --  Other_Wait: a wait is running, but not the one named by the request.

   type User_Wait is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Time_Limit          : Duration;
      --  Zero for no limit. This is a Duration rather than a Time so that the G-code handler, which can reject the
      --  command, does the conversion instead of the step generator.
   end record;

   overriding
   procedure Process_After_Block (This : User_Wait; Context : Block_End_Context'Class);
   --  Wait for the motion before the wait to finish, as Marlin does, then publish the wait and wait until the web
   --  interface continues it, its time limit has passed since the motion finished, or G-code is cancelled.

   overriding
   function Describe_Block_End (This : User_Wait with Unreferenced) return Block_End_Description
   is ((Reason => "Waiting for the user", Unknown_Duration => True, others => <>));
   --  The user may continue at any time, so even a wait with a time limit has no part known in advance.

   procedure Queue_User_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless);
   --  Queue a wait for the user with a time limit of S seconds, or none for 0. Raise Gcode_Bad_Inputs_Error if S is
   --  negative or not a number.

   procedure No_Operation (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G4");
   --  Do nothing. Provided for compatibility with Marlin G-code files that emit a bare `G4`.

   procedure Dwell_Seconds
     (Planner : Planner_Interface'Class;
      S       : Dimensionless
      --  Time to pause in seconds (must be 0 or greater, for example `G4 S2.5`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G4");
   --  Pause motion for a specified number of seconds.
   --
   --  The printer comes to a complete stop, waits for `S` seconds, and then continues. `S0` stops and resumes
   --  immediately. Negative values raise an error.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error.

   procedure Dwell_Milliseconds
     (Planner : Planner_Interface'Class;
      P       : Dimensionless
      --  Time to pause in milliseconds (must be 0 or greater, for example `G4 P500`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G4");
   --  Pause motion for a specified number of milliseconds.
   --
   --  The printer comes to a complete stop, waits for `P` milliseconds, and then continues. `P0` stops and resumes
   --  immediately. Negative values raise an error.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error.

   procedure Stop_And_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M0");
   --  Stop once the moves before this command have finished, and wait until you continue from the web interface.
   --
   --  While the machine waits, the web interface shows a banner with a Continue button. Cancelling G-code also ends
   --  the wait. A pause requested while the machine waits takes effect once the wait ends. Use `M0 S` or `M0 P` to
   --  continue by itself after a time.
   --
   --  Marlin differences: A message after the command, such as `M0 Click to continue`, is not supported, and such a
   --  command is rejected.

   procedure Stop_And_Wait_Seconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Longest time to wait in seconds (must be 0 or greater, for example `M0 S30` or `M0 S2.5`). `S0` waits until
      --  you continue, as a bare `M0` does.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M0");
   --  Stop once the moves before this command have finished, and wait until you continue from the web interface or
   --  `S` seconds have passed since the moves finished, whichever comes first.
   --
   --  While the machine waits, the web interface shows a banner with a Continue button. Cancelling G-code also ends
   --  the wait. A pause requested while the machine waits takes effect once the wait ends. Negative values raise an
   --  error.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error. A message after the arguments is not supported.

   procedure Stop_And_Wait_Milliseconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Dimensionless
      --  Longest time to wait in milliseconds (must be 0 or greater, for example `M0 P500`). `P0` waits until you
      --  continue, as a bare `M0` does.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M0");
   --  Stop once the moves before this command have finished, and wait until you continue from the web interface or
   --  `P` milliseconds have passed since the moves finished, whichever comes first.
   --
   --  While the machine waits, the web interface shows a banner with a Continue button. Cancelling G-code also ends
   --  the wait. A pause requested while the machine waits takes effect once the wait ends. Negative values raise an
   --  error.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error. Marlin drops any fraction of `P`, whereas Prunt keeps it. A message
   --  after the arguments is not supported.

   procedure Conditional_Stop_And_Wait
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M1");
   --  Same as `M0`: stop once the moves before this command have finished, and wait until you continue from the web
   --  interface.
   --
   --  Some firmware only stops for `M1` when an optional stop switch is on. Prunt, like Marlin, always stops.
   --
   --  Marlin differences: A message after the command is not supported, and such a command is rejected.

   procedure Conditional_Stop_And_Wait_Seconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Longest time to wait in seconds (must be 0 or greater, for example `M1 S30`). `S0` waits until you
      --  continue, as a bare `M1` does.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M1");
   --  Same as `M0 S`: stop once the moves before this command have finished, and wait until you continue from the web
   --  interface or `S` seconds have passed since the moves finished, whichever comes first.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error. A message after the arguments is not supported.

   procedure Conditional_Stop_And_Wait_Milliseconds
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Dimensionless
      --  Longest time to wait in milliseconds (must be 0 or greater, for example `M1 P500`). `P0` waits until you
      --  continue, as a bare `M1` does.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M1");
   --  Same as `M0 P`: stop once the moves before this command have finished, and wait until you continue from the web
   --  interface or `P` milliseconds have passed since the moves finished, whichever comes first.
   --
   --  Marlin differences: `S` and `P` cannot be combined in the same command. Marlin silently ignores `P` when both
   --  are given, whereas Prunt reports an error. Marlin drops any fraction of `P`, whereas Prunt keeps it. A message
   --  after the arguments is not supported.

   protected type Module_Instance is new My_Modules.Module_Instance with
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter);
      --  Keep the emitter without publishing, as an instance created only to check a config or to estimate must not
      --  change the status.

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);
      --  Publish that no wait is running.

      procedure Begin_User_Wait (Time_Limit : Duration);
      --  Number a new wait, make it the running one, and publish it.

      function User_Wait_Continued return Boolean;
      --  Return whether the running wait has been continued.

      procedure End_User_Wait;
      --  Publish that no wait is running.

      procedure Continue_User_Wait (Wait : Long_Long_Integer; Result : out Continue_Result);
      --  Continue the running wait if it is numbered Wait.
   private
      Status_Emitter : Status_Manager.Status_Emitter;
      Running_Wait   : Long_Long_Integer := 0;
      --  The number of the running wait, or 0 when none is.
      Continued      : Boolean := False;
   end Module_Instance;

end Prunt.Default_Modules.Dwell;
