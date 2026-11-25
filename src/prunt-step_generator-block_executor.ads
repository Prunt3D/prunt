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

with Prunt.Motion_Planner.Planner;

private generic
   with package Active_Planner is new Motion_Planner.Planner (<>);

   Allow_Homing : Boolean := False;
   --  Whether this executor may run planner homing blocks. Pause-plan executors should leave this False.

   with function Reset_Pending return Boolean;
   --  Report whether the step generator has been asked to reset. Execute_Block polls this while moving, so it must not
   --  block, wait, or call a protected object.

   with
     procedure Start_Block_Callback
       (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type; Last_Command_Index : Command_Index);
   --  Runs before the continuous run's first corner data, at a safe stop.

   with
     procedure Setup_Loop_Move_Callback
       (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type; Repeated_Step : Length);
   --  Configure the repeated command immediately before it is enqueued. Repeated_Step is how far it moves along the
   --  planned Cartesian path.

   with
     procedure Check_Loop_Move_Callback
       (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type; Repeated_Step : Length);
   --  Called for a homing block before Start_Block_Callback and before any of its commands are queued, with the
   --  Repeated_Step that Setup_Loop_Move_Callback gets for it. May raise Loop_Move_Rejected to abandon the block.

   with
     function Pin_Motor_To_Block_Start_Callback
       (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type; Transform : Kinematic_Transform; Motor : Motor_Name)
        return Boolean;
   --  Return whether Motor is held at its block-start position instead of executing the transformed positions in this
   --  block.

   with
     function Uses_Live_Scales_Callback (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type) return Boolean;
   --  Return whether the live feedrate and flow scales apply to the run that starts with this block. Homing moves are
   --  never scaled.

   with
     procedure Start_Corner_Callback
       (Last_Command_Index : Command_Index; Data : Active_Planner.Corner_Extra_Data_Type);
   --  Handles corner extra data using the command index current after that corner's final stepgen command is queued.

   with
     procedure Finish_Block_Callback
       (Resetting_Data       : Active_Planner.Flush_Resetting_Data_Type;
        Next_Block_Pos       : Position;
        Next_Block_Motor_Pos : Motor_Position;
        Last_Command_Index   : Command_Index);
   --  Runs after all commands through the next stopped boundary have been queued and its shapers have drained.

   with procedure Publish_Corner_ID (Corner_ID : Planner_Corner_ID);
   --  Publishes a corner after any motion and extra data associated with it has been queued or processed.

   with function Pause_Requested return Boolean is No_Pause_Requested;
   --  True when execution should slew to a stopped pause point.

   with function Halt_Requested return Boolean is No_Pause_Requested;
   --  True when the pause that Pause_Requested asks for is a halt, which never resumes. Execute_Block polls this
   --  while moving, so it must not block, wait, or call a protected object.

   with procedure Handle_Pause (Pause_Position : Position; Reset_Requested : out Boolean) is No_Pause_Handler;
   --  Runs once the executor has reached a stopped position and drained the input shapers, unless a reset is pending.

package Prunt.Step_Generator.Block_Executor
is

   procedure Dequeue_Block
     (Block : in out Active_Planner.Block_Handle; Commands : in out Command_State; Reset_Requested : out Boolean);
   --  Wait for a planner block to become available while polling reset and between-block policy hooks. Raise
   --  Planner_Terminated if the planner's runner has terminated, so that no block will come.

   procedure Execute_Block
     (Block           : in out Active_Planner.Block_Handle;
      Transform       : Kinematic_Transform;
      Commands        : in out Command_State;
      Reset_Requested : out Boolean);
   --  Stream through accepted successors until a stopped boundary, leaving Block at the last visited block and
   --  Commands.Last_Queued_Position at the position the next block starts from. A reset slews to a standstill like a
   --  pause, then returns with Reset_Requested True and without Finish_Block_Callback. A homing move runs to its end
   --  before either takes effect, and a block that pins a motor to its block start runs to its end before a pause,
   --  unless it is a halt. Loop_Move_Rejected from Check_Loop_Move_Callback propagates with nothing of Block queued.

private

   type Pause_Slew_Index is new Integer range 0 .. Integer (3.0 * s / Interpolation_Time);
   --  Index into the pause slew curve. The first index uses the normal interpolation period and the last is stopped.

   function Pause_Slew_Fraction (Value : Pause_Slew_Index) return Dimensionless;
   --  Return the fraction of the full speed that the smooth pause slew curve keeps at Value: a smooth step from 1.0 at
   --  the first index to 0.0 at the last, whose slope is zero at both ends.

   function Pause_Slew_Interpolation_Time (Value : Pause_Slew_Index) return Time;
   --  Return the interpolation period selected by Value on the smooth pause or resume slew curve.

   type Live_Scale_Slew is record
      Value  : Dimensionless := 1.0;
      --  The scale in use for the current command.
      From   : Dimensionless := 1.0;
      To     : Dimensionless := 1.0;
      Cursor : Pause_Slew_Index := Pause_Slew_Index'Last;
      --  How far the slew from From to To has gone along the pause slew curve. At the last index there is no slew.
   end record;
   --  A live scale, see Set_Live_Feedrate_Scale, moving smoothly to the latest value set.

   function Start_Live_Scale_Slew (Scale : Dimensionless) return Live_Scale_Slew
   is ((Value => Scale, From => Scale, To => Scale, Cursor => Pause_Slew_Index'Last));
   --  Return a slew that is at Scale and not moving.

   procedure Advance_Live_Scale_Slew (Slew : in out Live_Scale_Slew; Requested : Dimensionless);
   --  Move Slew on by one command. Outside a slew, a Requested that differs from the value in use starts a slew to
   --  it. A slew follows the pause slew curve from From to To over as many commands as a full pause slew,
   --  Pause_Slew_Index'Last, whatever the size of the change, so no change is harsher than pausing from full speed.
   --  A slew always runs to its end; Requested is only looked at again once it has, and the latest value set then
   --  starts the next slew, so values set in between are skipped.

end Prunt.Step_Generator.Block_Executor;
