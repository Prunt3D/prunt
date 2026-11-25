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

pragma Check_Float_Overflow;

pragma Extensions_Allowed (On);

with Ada.Containers; use Ada.Containers;

private with Ada.Numerics;
private with Ada.Numerics.Generic_Elementary_Functions;
private with System.Pool_Local;
private with Prunt.Bounded_Indefinite_Queues;

private generic
package Prunt.Motion_Planner.Planner.Preprocessor is

   pragma Unsuppress (Overflow_Check);
   pragma Unsuppress (Range_Check);
   pragma Unsuppress (Division_Check);

   procedure Setup (Initial_Parameters : Kinematic_Parameters; Start_Position : Position := Initial_Position);
   --  Initialise the preprocessor with the initial kinematic parameters and the position the first block starts at.
   --  This must be called before any other operations.

   procedure Enqueue
     (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null);
   --  Add a new command to the processing queue. Commands are processed in FIFO order. If Ignore_Bounds is True,
   --  position bounds checking is bypassed for this command (useful for homing operations). May block if the queue is
   --  full or a homing boundary is pending. Returns without queueing anything while input is discarded.

   procedure Change_Move_Limits (Limits : Motion_Limits);
   --  Make Limits the caps that moves accepted from now on carry, until the next call or Reset. Never waits. Ignored
   --  while input is discarded or before Setup.

   function Get_Move_Limits return Motion_Limits;
   --  Return the caps that a move accepted now would carry.

   procedure Wait_For_Input_Space
   with
     Pre =>
       Input_Queue_Wait_Threshold <= Input_Queue_Length
       and then Extra_Data_Storage_Wait_Threshold <= Max_Corners_Extra_Data_Storage;
   --  Block until Input_Queue_Wait_Threshold commands, with extra data taking at most
   --  Extra_Data_Storage_Wait_Threshold of Extra_Data_Storage, can be enqueued without waiting for queue space or for
   --  a pending homing boundary, or until input is discarded or reset. The space stays available only while the caller
   --  is the only task enqueueing.

   procedure Discard_Input;
   --  Until the next Reset, make Enqueue return without queueing its command, including calls already waiting for
   --  queue space, and make Wait_For_Homing_Tail_Offset report a reset. Discarded commands get no corner IDs.

   function Get_Last_Assigned_Corner_ID return Planner_Corner_ID;
   --  Returns the highest corner ID assigned to accepted input. This value is monotonic and is not reset by Reset.

   function Get_State_Anchor_Corner_ID return Planner_Corner_ID;
   --  Returns Get_Last_Assigned_Corner_ID, or Discarded_Input_Anchor_ID once a command has been discarded, until the
   --  next Reset.

   procedure Reset;
   --  Cause Run to immediately return with Reset_Called set to True and resets the planner back to its initial
   --  state. This clears the command queue and resets position tracking to the initial values. Corner IDs are not
   --  reset.

   procedure Run
     (Block        : not null access Execution_Block;
      Extra_Data   : in out Corner_Extra_Data_Vectors.Vector;
      Start_Pos    : Position;
      Reset_Called : out Boolean);
   --  Process queued commands and assemble them into an execution block. This procedure blocks until either a complete
   --  block is assembled or a reset is requested. Reset_Called indicates whether the operation was terminated by a
   --  reset request. A reset may leave Block partly initialized, so it is passed by access rather than as an out
   --  record that must be valid on return. Extra_Data receives the block's corner data in place; pass the ring slot's
   --  vector so reference-holding data is never copied.

   procedure Publish_Homing_Tail_Offset (Tail_Offset : Position_Offset);
   --  Publish the retained-tail displacement calculated for the pending homing block.

   procedure Wait_For_Homing_Tail_Offset (Tail_Offset : out Position_Offset; Reset_Called : out Boolean);
   --  Wait for the planner to publish the pending homing block's retained-tail displacement.

   procedure Resolve_Homing_Position (Pos : Position);
   --  Supply the true stopped position for the pending homing block.

   procedure Wait_For_Resolved_Homing_Position (Pos : out Position; Reset_Called : out Boolean);
   --  Wait for the homing module to supply the pending homing block's true stopped position. On success this also
   --  updates enqueue-time position tracking and reopens the command queue.

private

   type Command_Queue_Array_Type is array (1 .. Input_Queue_Length) of Command;

   package Corner_Extra_Data_Queues is new
     Bounded_Indefinite_Queues
       (Element_Type => Corner_Extra_Data_Type,
        Storage_Size => Max_Corners_Extra_Data_Storage);

   Pool : System.Pool_Local.Unbounded_Reclaim_Pool;

   type Command_Queue_Array_Access is access Command_Queue_Array_Type with Storage_Pool => Pool;
   type Corner_Extra_Data_Queue_Access is access Corner_Extra_Data_Queues.Queue with Storage_Pool => Pool;

   type Homing_Boundary_State is
     (No_Homing_Boundary, Waiting_For_Tail_Offset, Tail_Offset_Available, Position_Available);

   protected Command_Queue is
      procedure Setup (Initial_Parameters : Kinematic_Parameters; Start_Position : Position);
      entry Enqueue
        (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null)
      with Pre => (if Comm.Kind = Corner_Extra_Data_Kind then Extra /= null else Extra = null);
      entry High_Priority_Enqueue
        (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null)
      with Pre => (if Comm.Kind = Corner_Extra_Data_Kind then Extra /= null else Extra = null);
      entry Wait_For_Input_Space;
      procedure Change_Move_Limits (Limits : Motion_Limits);
      function Get_Move_Limits return Motion_Limits;
      procedure Discard_Input;
      entry Dequeue (Comm : out Command; Reset_Called : out Boolean);
      procedure Append_Extra_Data (Target : in out Corner_Extra_Data_Vectors.Vector; Reset_Called : out Boolean);
      --  Append the dequeued extra data to Target. Raises the vector's error, leaving the transaction open, if it
      --  does not fit.
      function Get_Last_Assigned_Corner_ID return Planner_Corner_ID;
      function Get_State_Anchor_Corner_ID return Planner_Corner_ID;
      entry Wait_For_Corner_Continuation (Has_Extra_Data : out Boolean; Reset_Called : out Boolean);
      procedure Publish_Homing_Tail_Offset (Tail_Offset : Position_Offset);
      entry Wait_For_Homing_Tail_Offset (Tail_Offset : out Position_Offset; Reset_Called : out Boolean);
      procedure Resolve_Homing_Position (Pos : Position);
      entry Wait_For_Resolved_Homing_Position (Pos : out Position; Reset_Called : out Boolean);
      procedure Finish_Dequeue (Reset_Called : out Boolean);
      procedure Cancel_Dequeue (Reset_Called : out Boolean);
      --  Reset may run while the planner holds a dequeue transaction open, discarding that transaction with the rest
      --  of the queue. The transaction operations then do nothing and set Reset_Called.
      procedure Reset;
   private
      procedure Assign_Corner_ID (Kind : Command_Kind);
      procedure Append_To_Queue (Comm : Command);
      function Has_Input_Space return Boolean;

      Setup_Done               : Boolean := False;
      Discarding_Input         : Boolean := False;
      Dropped_Input            : Boolean := False;
      --  Whether a command has been discarded since the last Reset.
      In_Dequeue               : Boolean := False;
      Is_Full                  : Boolean := False;
      Next_Read, Next_Write    : Count_Type := Command_Queue_Array_Type'First;
      Elements                 : Command_Queue_Array_Access := new Command_Queue_Array_Type;
      Current_Params           : Kinematic_Parameters;
      Current_Move_Limits      : Motion_Limits := No_Motion_Limits;
      --  The caps given to each accepted move.
      Extra_Data_Storage       : Corner_Extra_Data_Queue_Access := new Corner_Extra_Data_Queues.Queue;
      Retry_High_Priority      : Boolean := True;
      Last_Assigned_Corner_ID  : Planner_Corner_ID := 0;
      Has_Current_Corner_ID    : Boolean := False;
      Queued_Position          : Position := Initial_Position;
      --  Endpoint of the last accepted motion command.
      Homing_State             : Homing_Boundary_State := No_Homing_Boundary;
      Homing_Tail_Offset       : Position_Offset := [others => 0.0 * mm];
      Resolved_Homing_Position : Position := Initial_Position;
   end Command_Queue;

   type Block_Plain_Corners_Access is access Block_Plain_Corners with Storage_Pool => Pool;
   type Block_Corner_Dwell_Times_Access is access Block_Corner_Dwell_Times with Storage_Pool => Pool;
   type Block_Segment_Feedrates_Access is access Block_Segment_Feedrates with Storage_Pool => Pool;
   type Block_Segment_Limits_Access is access Block_Segment_Limits with Storage_Pool => Pool;
   type Block_Path_Primitives_Access is access Block_Path_Primitives with Storage_Pool => Pool;
   type Block_Corners_Extra_Data_End_Indices_Access is access Block_Corners_Extra_Data_End_Indices
   with Storage_Pool => Pool;

   protected Runner is
      procedure Setup (Initial_Parameters : Kinematic_Parameters);
      procedure Run
        (Block        : not null access Execution_Block;
         Extra_Data   : in out Corner_Extra_Data_Vectors.Vector;
         Start_Pos    : Position;
         Reset_Called : out Boolean);
      procedure Reset (Last_Assigned_ID : Planner_Corner_ID);
   private
      Setup_Done                     : Boolean := False;
      Last_Assigned_Corner_ID        : Planner_Corner_ID := 0;
      Current_Input_Corner_ID        : Planner_Corner_ID := 0;
      Current_Params                 : Kinematic_Parameters;
      Corners                        : Block_Plain_Corners_Access := new Block_Plain_Corners (1 .. Corners_Index'Last);
      Corner_Dwell_Times             : Block_Corner_Dwell_Times_Access :=
        new Block_Corner_Dwell_Times (2 .. Corners_Index'Last);
      Segment_Feedrates              : Block_Segment_Feedrates_Access :=
        new Block_Segment_Feedrates (2 .. Corners_Index'Last);
      Segment_Limits                 : Block_Segment_Limits_Access :=
        new Block_Segment_Limits (2 .. Corners_Index'Last);
      Primitives                     : Block_Path_Primitives_Access :=
        new Block_Path_Primitives (2 .. Corners_Index'Last);
      Corners_Extra_Data_End_Indices : Block_Corners_Extra_Data_End_Indices_Access :=
        new Block_Corners_Extra_Data_End_Indices (1 .. Corners_Index'Last);
   end Runner;

   Natural_End_Corners            : constant Finishing_Corners_Index := Corners_Index (Max_Corners - Max_Corners / 10);
   Natural_End_Extra_Data_Count   : constant Corners_Extra_Data_Index :=
     Corners_Extra_Data_Index (Max_Corners_Extra_Data_Count - Max_Corners_Extra_Data_Count / 10);
   Natural_End_Extra_Data_Storage : constant System.Storage_Elements.Storage_Count :=
     Max_Corners_Extra_Data_Storage - Max_Corners_Extra_Data_Storage / 10;
   --  Once a block holds this many corners, extra data items or storage elements of extra data, it ends before the
   --  next move that does not continue its last extrusion run. A block cut at any of these capacity limits therefore
   --  rarely splits a run that Extrusion_Density_Normalizer could have joined.

   procedure Check_Bounds (Pos : Position; Params : Kinematic_Parameters);
   --  Check if a given position is within the machine's boundaries defined in Params. Raises Out_Of_Bounds_Error
   --  if the check fails.

   function Limit_Higher_Order_Params (Params : Kinematic_Parameters) return Kinematic_Parameters;
   --  Limit the higher order kinematic limits to those reachable within a single interpolation period. This may be
   --  useful if the user chooses to enter an extremely large value.

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   procedure Check_Helix_Bounds
     (Start_Pos, Finish_Pos, Center : Position; Clockwise : Boolean; Params : Kinematic_Parameters);
   --  Check the complete executed helix, including every interior X/Y extremum and the linearly interpolated Z/E axes.

end Prunt.Motion_Planner.Planner.Preprocessor;
