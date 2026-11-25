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

   with procedure Setup_Loop_Move_Callback (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type);
   --  Configure the repeated command immediately before it is enqueued.

   with
     function Pin_Motor_To_Block_Start_Callback
       (Resetting_Data : Active_Planner.Flush_Resetting_Data_Type; Transform : Kinematic_Transform; Motor : Motor_Name)
        return Boolean;
   --  Return whether Motor is held at its block-start position instead of executing the transformed positions in this
   --  block.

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
   --  unless it is a halt.

private

   type Pause_Slew_Index is new Integer range 0 .. Integer (3.0 * s / Interpolation_Time);
   --  Index into the pause slew curve. The first index uses the normal interpolation period and the last is stopped.

   function Pause_Slew_Interpolation_Time (Value : Pause_Slew_Index) return Time;
   --  Return the interpolation period selected by Value on the smooth pause or resume slew curve.

end Prunt.Step_Generator.Block_Executor;
