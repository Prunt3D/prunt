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
with Prunt; use Prunt;
with Prunt_Simulator_Types;

package Prunt_Simulator_Machine is

   subtype Queued_Command is Prunt_Simulator_Types.Generic_Types.Queued_Command;
   subtype Motor_Position is Prunt_Simulator_Types.Generic_Types.Motor_Position;
   subtype Loop_Move_Setup is Prunt_Simulator_Types.Generic_Types.Loop_Move_Setup;

   type Last_Command_Reporter is access procedure (Index : Command_Index);
   type Error_Reporter is access procedure (Occurrence : Ada.Exceptions.Exception_Occurrence; Is_Fatal : Boolean);

   procedure Set_Reporters (Last_Command : Last_Command_Reporter; Error : Error_Reporter);

   --  An executor error, such as a homing timeout or a queue underflow, is reported through the error reporter and
   --  stops the executor for good. After that the operations below raise Hardware_Communication_Error, except that
   --  Wait_Until_Idle still returns for an index the executor completed before it stopped.

   procedure Enqueue_Command (Command : Queued_Command);
   procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup);
   procedure Reset_Position (Pos : Motor_Position);
   procedure Wait_Until_Idle (Last_Command_Index : Command_Index);

   procedure Stop_Hardware;
   --  Stop the executor at once where the machine is, including in a loop move, and discard every queued command.
   --  Until Start_Hardware, the operations above raise Hardware_Communication_Error, except that Wait_Until_Idle still
   --  returns for an index the executor completed before the stop.

   procedure Start_Hardware;
   --  Wait for the executor to leave the move it was executing when Stop_Hardware was called, then make the machine
   --  ready for motion where it stopped, with no commands queued.

end Prunt_Simulator_Machine;
