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

with Ada.Streams;
with Interfaces;
with Prunt; use Prunt;

package Prunt_Simulator_Samples is

   type Axis_Name is (X_Axis, Y_Axis, Z_Axis, E_Axis);
   type Axis_Position is array (Axis_Name) of Long_Float;
   type Input_Switch_State is array (Positive range 1 .. 3) of Boolean;

   Sample_Period_S : constant Long_Float := 1.0 / 20_000.0;

   procedure Reset (Motor_Position : Axis_Position; Switch_State : Input_Switch_State);
   procedure Append (Motor_Position : Axis_Position; Command : Command_Index; Switch_State : Input_Switch_State);

   type Content_Access is access constant Ada.Streams.Stream_Element_Array;
   --  A library-level type, so a caller can keep the reply in a variable and return it as an anonymous access result
   --  without failing the accessibility check that a local object of anonymous access type would.

   function Plot_Samples_Content (Request : String) return Content_Access;
   --  The reply to an extras request for "samples/<epoch>/<after>.bin", or null if Request does not have that form.
   --  A non-null reply stays allocated until it is passed to Release_Content.
   --
   --  The reply holds the positions of the samples after sequence <after>, at most Plot_Reply_Sample_Capacity of them,
   --  so a client that keeps the last sequence it received only ever loads new samples. Sequences restart at 0 when
   --  the samples are reset, and every reset starts a new epoch, the first of them a random one so that each run of
   --  the simulator has epochs of its own. If <epoch> is not the current epoch, or <after> is older than the oldest
   --  sample held, the reply starts at the oldest sample held, so a client that has fallen behind sees a gap in the
   --  sequences. Pass an epoch of 0, which is never current, and an <after> of -1 to start.
   --
   --  The reply is little-endian, with every field aligned to its size:
   --
   --     Offset  Type          Field
   --     0       u32           Format version, 1
   --     4       u32           Epoch of the samples in the reply
   --     8       f64           Sample period in seconds
   --     16      i64           Sequence of the first sample in the reply, if Count > 0
   --     24      i64           Count, the number of samples in the reply
   --     32      i64           Newest sequence held, or -1 if none. More samples are ready if this is newer than the
   --                           last sample in the reply.
   --     40      f64 * Count   X positions in mm, then Count Y, Count Z and Count E positions

   Plot_Reply_Sample_Capacity : constant Positive := 16_384;

   procedure Release_Content (Content : not null access constant Ada.Streams.Stream_Element_Array);
   --  Free Content if Plot_Samples_Content returned it and it has not been released yet, otherwise do nothing.

   function JSON_String_Content return String;
   --  A snapshot of every sample held, with derivatives, for the telemetry server.

   function Execution_JSON_Content (After_Sequence : Interfaces.Integer_64) return String;

end Prunt_Simulator_Samples;
