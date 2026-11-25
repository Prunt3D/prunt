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

with Ada.Containers.Vectors;
with Ada.Numerics.Discrete_Random;
with Ada.Streams;           use Ada.Streams;
with Ada.Strings;           use Ada.Strings;
with Ada.Strings.Fixed;     use Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;

package body Prunt_Simulator_Samples is

   use type Interfaces.Integer_64;

   Sample_Capacity                    : constant Positive := 65_536;
   Execution_Response_Sample_Capacity : constant Positive := 8_192;
   Max_Response_Bytes                 : constant Positive := 96 * 1_024 * 1_024;
   --  One-tick fifth differences amplify position roundoff enough to swamp the plotted crackle signal.
   Derivative_Step                    : constant Positive := 5;
   Derivative_Period                  : constant Long_Float := Sample_Period_S * Long_Float (Derivative_Step);

   type Sample is record
      Sequence     : Interfaces.Integer_64 := 0;
      Command      : Command_Index := 0;
      Position     : Axis_Position := [others => 0.0];
      Switch_State : Input_Switch_State := [others => False];
      Velocity     : Axis_Position := [others => 0.0];
      Acceleration : Axis_Position := [others => 0.0];
      Jerk         : Axis_Position := [others => 0.0];
      Snap         : Axis_Position := [others => 0.0];
      Crackle      : Axis_Position := [others => 0.0];
   end record;

   type Sample_Array is array (Positive range <>) of Sample;
   type Sample_Array_Access is access Sample_Array;
   type Position_Array is array (Positive range <>) of Axis_Position;
   type Position_Array_Access is access Position_Array;
   type Response_Access is access Stream_Element_Array;

   Plot_Format_Version : constant := 1;
   Plot_Header_Bytes   : constant := 40;

   package Response_Vectors is new Ada.Containers.Vectors (Positive, Response_Access);
   package Random_Epochs is new Ada.Numerics.Discrete_Random (Positive);

   protected Ring_Buffer is
      procedure Reset (Motor_Position : Axis_Position; Switch_State : Input_Switch_State);
      procedure Append (Motor_Position : Axis_Position; Command : Command_Index; Switch_State : Input_Switch_State);
      procedure Snapshot (Output : out Sample_Array; Length : out Natural; Epoch : out Natural);
      procedure Snapshot_After
        (After_Sequence : Interfaces.Integer_64; Output : out Sample_Array; Length : out Natural; Epoch : out Natural);
      procedure Positions_After
        (Requested_Epoch : Natural;
         After_Sequence  : Interfaces.Integer_64;
         Output          : out Position_Array;
         Length          : out Natural;
         Epoch           : out Natural;
         First_Sequence  : out Interfaces.Integer_64;
         Newest_Sequence : out Interfaces.Integer_64);
      --  Copy the positions of the samples after After_Sequence in Requested_Epoch into Output, as many as fit. If
      --  Requested_Epoch is not the current epoch, or After_Sequence is older than the oldest sample held, start at
      --  the oldest sample. Newest_Sequence is -1 if no samples are held.
   private
      Samples       : Sample_Array (1 .. Sample_Capacity);
      Count         : Natural := 0;
      Next          : Positive := 1;
      Next_Sequence : Interfaces.Integer_64 := 0;
      Current_Epoch : Natural := 0;
      Epoch_Source  : Random_Epochs.Generator;
   end Ring_Buffer;

   protected Response_Builder is
      entry Acquire;
      procedure Release;
   private
      Busy : Boolean := False;
   end Response_Builder;

   protected Live_Responses is
      --  Replies from Plot_Samples_Content that have not been released. Release_Content can be passed arrays that
      --  Plot_Samples_Content did not allocate, so it only frees arrays found here.

      procedure Add (Response : Response_Access);
      procedure Take (Content : not null access constant Stream_Element_Array; Response : out Response_Access);
      --  Remove Content and return it in Response, or return null if Content is not live.
   private
      Responses : Response_Vectors.Vector;
   end Live_Responses;

   function Axis_Label (Axis : Axis_Name) return String;
   function Image (Value : Long_Float) return String;
   procedure Append_Number (Output : in out Unbounded_String; Value : Long_Float);
   procedure Append_Sample_Number_Array
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural);
   procedure Append_Axis_Number_Arrays
     (Output  : in out Unbounded_String;
      Samples : Sample_Array;
      First   : Positive;
      Last    : Natural;
      Choose  : access function (Item : Sample) return Axis_Position);
   procedure Append_Command_Array
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural);
   procedure Append_Switch_State_Arrays
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural);
   function Position_Of (Item : Sample) return Axis_Position;
   function Velocity_Of (Item : Sample) return Axis_Position;
   function Acceleration_Of (Item : Sample) return Axis_Position;
   function Jerk_Of (Item : Sample) return Axis_Position;
   function Snap_Of (Item : Sample) return Axis_Position;
   function Crackle_Of (Item : Sample) return Axis_Position;
   function Build_JSON (Samples : Sample_Array; Count : Natural; Keep : Natural; Epoch : Natural) return String;
   function Build_Execution_JSON (Samples : Sample_Array; Count : Natural; Epoch : Natural) return String;
   function Build_JSON_Content return String;
   function Is_Decimal (Value : String) return Boolean;
   function Build_Plot_Reply
     (Positions       : Position_Array;
      Length          : Natural;
      Epoch           : Natural;
      First_Sequence  : Interfaces.Integer_64;
      Newest_Sequence : Interfaces.Integer_64) return Response_Access;
   procedure Free_Snapshot is new Ada.Unchecked_Deallocation (Sample_Array, Sample_Array_Access);
   procedure Free_Positions is new Ada.Unchecked_Deallocation (Position_Array, Position_Array_Access);
   procedure Free_Response is new Ada.Unchecked_Deallocation (Stream_Element_Array, Response_Access);

   protected body Response_Builder is
      entry Acquire when not Busy is
      begin
         Busy := True;
      end Acquire;

      procedure Release is
      begin
         pragma Assert (Busy);
         Busy := False;
      end Release;
   end Response_Builder;

   protected body Live_Responses is
      procedure Add (Response : Response_Access) is
      begin
         Responses.Append (Response);
      end Add;

      procedure Take (Content : not null access constant Stream_Element_Array; Response : out Response_Access) is
      begin
         Response := null;
         for Index in Responses.First_Index .. Responses.Last_Index loop
            if Responses.Element (Index) = Content then
               Response := Responses.Element (Index);
               Responses.Replace_Element (Index, Responses.Last_Element);
               Responses.Delete_Last;
               exit;
            end if;
         end loop;
      end Take;
   end Live_Responses;

   protected body Ring_Buffer is
      procedure Reset (Motor_Position : Axis_Position; Switch_State : Input_Switch_State) is
      begin
         Count := 0;
         Next := 1;
         Next_Sequence := 0;
         --  The first epoch is random, as a page left open across a restart of the simulator may have followed a run
         --  that was reset as many times as this one, and would then take this run's samples for its own.
         if Current_Epoch = 0 then
            Random_Epochs.Reset (Epoch_Source);
            Current_Epoch := Random_Epochs.Random (Epoch_Source);
         else
            Current_Epoch := (if Current_Epoch = Natural'Last then 1 else Current_Epoch + 1);
         end if;
         Append (Motor_Position, 0, Switch_State);
      end Reset;

      procedure Append (Motor_Position : Axis_Position; Command : Command_Index; Switch_State : Input_Switch_State) is
         New_Sample : Sample;

         function Previous_Index (Steps_Back : Positive) return Positive;

         function Previous_Index (Steps_Back : Positive) return Positive is
         begin
            return ((Next - 1 - Steps_Back + Sample_Capacity) mod Sample_Capacity) + 1;
         end Previous_Index;
      begin
         if Count >= Derivative_Step then
            New_Sample.Velocity :=
              [for Axis in Axis_Name =>
                 (Motor_Position (Axis) - Samples (Previous_Index (Derivative_Step)).Position (Axis))
                 / Derivative_Period];
         end if;

         if Count >= 2 * Derivative_Step then
            New_Sample.Acceleration :=
              [for Axis in Axis_Name =>
                 (New_Sample.Velocity (Axis) - Samples (Previous_Index (Derivative_Step)).Velocity (Axis))
                 / Derivative_Period];
         end if;

         if Count >= 3 * Derivative_Step then
            New_Sample.Jerk :=
              [for Axis in Axis_Name =>
                 (New_Sample.Acceleration (Axis) - Samples (Previous_Index (Derivative_Step)).Acceleration (Axis))
                 / Derivative_Period];
         end if;

         if Count >= 4 * Derivative_Step then
            New_Sample.Snap :=
              [for Axis in Axis_Name =>
                 (New_Sample.Jerk (Axis) - Samples (Previous_Index (Derivative_Step)).Jerk (Axis))
                 / Derivative_Period];
         end if;

         if Count >= 5 * Derivative_Step then
            New_Sample.Crackle :=
              [for Axis in Axis_Name =>
                 (New_Sample.Snap (Axis) - Samples (Previous_Index (Derivative_Step)).Snap (Axis))
                 / Derivative_Period];
         end if;

         New_Sample.Sequence := Next_Sequence;
         New_Sample.Command := Command;
         New_Sample.Position := Motor_Position;
         New_Sample.Switch_State := Switch_State;
         Samples (Next) := New_Sample;
         Next_Sequence := Next_Sequence + 1;

         if Count < Sample_Capacity then
            Count := Count + 1;
         end if;

         Next := (if Next = Sample_Capacity then 1 else Next + 1);
      end Append;

      procedure Snapshot (Output : out Sample_Array; Length : out Natural; Epoch : out Natural) is
         Start : constant Positive := (if Count = Sample_Capacity then Next else 1);
         Index : Positive;
      begin
         Length := Count;
         Epoch := Current_Epoch;
         for I in 1 .. Count loop
            Index := ((Start - 1 + I - 1) mod Sample_Capacity) + 1;
            Output (I) := Samples (Index);
         end loop;
      end Snapshot;

      procedure Snapshot_After
        (After_Sequence : Interfaces.Integer_64; Output : out Sample_Array; Length : out Natural; Epoch : out Natural)
      is
         Start           : constant Positive := (if Count = Sample_Capacity then Next else 1);
         Oldest_Sequence : Interfaces.Integer_64;
         Newest_Sequence : Interfaces.Integer_64;
         First_Sequence  : Interfaces.Integer_64;
         Available       : Natural;
         Start_Offset    : Natural;
         Index           : Positive;
      begin
         Length := 0;
         Epoch := Current_Epoch;
         if Count = 0 then
            return;
         end if;

         Oldest_Sequence := Samples (Start).Sequence;
         Newest_Sequence := Next_Sequence - 1;

         if After_Sequence = Newest_Sequence then
            return;
         elsif After_Sequence < Oldest_Sequence or else After_Sequence > Newest_Sequence then
            First_Sequence := Oldest_Sequence;
         else
            First_Sequence := After_Sequence + 1;
         end if;

         Start_Offset := Natural (First_Sequence - Oldest_Sequence);
         Available := Natural (Newest_Sequence - First_Sequence + 1);
         Length := Natural'Min (Available, Output'Length);
         if Length > 0 then
            for I in 0 .. Length - 1 loop
               Index := ((Start - 1 + Start_Offset + I) mod Sample_Capacity) + 1;
               Output (Output'First + I) := Samples (Index);
            end loop;
         end if;
      end Snapshot_After;

      procedure Positions_After
        (Requested_Epoch : Natural;
         After_Sequence  : Interfaces.Integer_64;
         Output          : out Position_Array;
         Length          : out Natural;
         Epoch           : out Natural;
         First_Sequence  : out Interfaces.Integer_64;
         Newest_Sequence : out Interfaces.Integer_64)
      is
         Start           : constant Positive := (if Count = Sample_Capacity then Next else 1);
         Oldest_Sequence : Interfaces.Integer_64;
         Index           : Positive;
      begin
         Length := 0;
         Epoch := Current_Epoch;
         First_Sequence := Next_Sequence;
         Newest_Sequence := Next_Sequence - 1;
         if Count = 0 then
            return;
         end if;

         Oldest_Sequence := Samples (Start).Sequence;
         if Requested_Epoch /= Current_Epoch or else After_Sequence < Oldest_Sequence then
            First_Sequence := Oldest_Sequence;
         elsif After_Sequence >= Newest_Sequence then
            --  Nothing newer. A sequence beyond the newest one can only come from a client error, and starting it
            --  again at the oldest sample would hand it samples it already has.
            return;
         else
            First_Sequence := After_Sequence + 1;
         end if;

         Length := Natural'Min (Natural (Newest_Sequence - First_Sequence + 1), Output'Length);
         for I in 0 .. Length - 1 loop
            Index := ((Start - 1 + Natural (First_Sequence - Oldest_Sequence) + I) mod Sample_Capacity) + 1;
            Output (Output'First + I) := Samples (Index).Position;
         end loop;
      end Positions_After;
   end Ring_Buffer;

   function Axis_Label (Axis : Axis_Name) return String is
   begin
      case Axis is
         when X_Axis =>
            return "X";

         when Y_Axis =>
            return "Y";

         when Z_Axis =>
            return "Z";

         when E_Axis =>
            return "E";
      end case;
   end Axis_Label;

   function Image (Value : Long_Float) return String is
   begin
      return Trim (Long_Float'Image (Value), Both);
   end Image;

   procedure Append_Number (Output : in out Unbounded_String; Value : Long_Float) is
   begin
      Append (Output, Image (Value));
   end Append_Number;

   procedure Append_Sample_Number_Array
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural) is
   begin
      Append (Output, "[");
      for I in First .. Last loop
         if I /= First then
            Append (Output, ",");
         end if;
         Append_Number (Output, Long_Float (Samples (I).Sequence - Samples (First).Sequence) * Sample_Period_S);
      end loop;
      Append (Output, "]");
   end Append_Sample_Number_Array;

   procedure Append_Axis_Number_Arrays
     (Output  : in out Unbounded_String;
      Samples : Sample_Array;
      First   : Positive;
      Last    : Natural;
      Choose  : access function (Item : Sample) return Axis_Position)
   is
      Values : Axis_Position;
   begin
      Append (Output, "[");
      for Axis in Axis_Name loop
         if Axis /= Axis_Name'First then
            Append (Output, ",");
         end if;

         Append (Output, "[");
         for I in First .. Last loop
            if I /= First then
               Append (Output, ",");
            end if;
            Values := Choose (Samples (I));
            Append_Number (Output, Values (Axis));
         end loop;
         Append (Output, "]");
      end loop;
      Append (Output, "]");
   end Append_Axis_Number_Arrays;

   procedure Append_Command_Array
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural) is
   begin
      Append (Output, "[");
      for I in First .. Last loop
         if I /= First then
            Append (Output, ",");
         end if;
         Append (Output, Command_Index'Image (Samples (I).Command));
      end loop;
      Append (Output, "]");
   end Append_Command_Array;

   procedure Append_Switch_State_Arrays
     (Output : in out Unbounded_String; Samples : Sample_Array; First : Positive; Last : Natural) is
   begin
      Append (Output, "[");
      for Switch in Input_Switch_State'Range loop
         if Switch /= Input_Switch_State'First then
            Append (Output, ",");
         end if;
         Append (Output, "[");
         for I in First .. Last loop
            if I /= First then
               Append (Output, ",");
            end if;
            Append (Output, (if Samples (I).Switch_State (Switch) then "true" else "false"));
         end loop;
         Append (Output, "]");
      end loop;
      Append (Output, "]");
   end Append_Switch_State_Arrays;

   function Position_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Position;
   end Position_Of;

   function Velocity_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Velocity;
   end Velocity_Of;

   function Acceleration_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Acceleration;
   end Acceleration_Of;

   function Jerk_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Jerk;
   end Jerk_Of;

   function Snap_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Snap;
   end Snap_Of;

   function Crackle_Of (Item : Sample) return Axis_Position is
   begin
      return Item.Crackle;
   end Crackle_Of;

   function Build_JSON (Samples : Sample_Array; Count : Natural; Keep : Natural; Epoch : Natural) return String is
      Output : Unbounded_String;
      First  : constant Positive := Count - Keep + 1;
      Last   : constant Natural := Count;
   begin
      Append (Output, "{""protocol_version"":4,""epoch"":" & Natural'Image (Epoch) & ",""axes"":[");
      for Axis in Axis_Name loop
         if Axis /= Axis_Name'First then
            Append (Output, ",");
         end if;
         Append (Output, """" & Axis_Label (Axis) & """");
      end loop;

      Append (Output, "],""dt_s"":");
      Append_Number (Output, Sample_Period_S);
      Append (Output, ",""first_sequence"":");
      Append (Output, Interfaces.Integer_64'Image ((if Keep = 0 then 0 else Samples (First).Sequence)));
      Append (Output, ",""last_sequence"":");
      Append (Output, Interfaces.Integer_64'Image ((if Keep = 0 then -1 else Samples (Last).Sequence)));
      Append (Output, ",""samples"":");
      Append (Output, Natural'Image (Keep));

      Append (Output, ",""t"":");
      if Keep = 0 then
         Append (Output, "[]");
      else
         Append_Sample_Number_Array (Output, Samples, First, Last);
      end if;

      Append (Output, ",""command_index"":");
      if Keep = 0 then
         Append (Output, "[]");
      else
         Append_Command_Array (Output, Samples, First, Last);
      end if;

      Append (Output, ",""position"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Position_Of'Access);
      end if;

      Append (Output, ",""switch_state"":");
      if Keep = 0 then
         Append (Output, "[[],[],[]]");
      else
         Append_Switch_State_Arrays (Output, Samples, First, Last);
      end if;

      Append (Output, ",""velocity"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Velocity_Of'Access);
      end if;

      Append (Output, ",""acceleration"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Acceleration_Of'Access);
      end if;

      Append (Output, ",""jerk"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Jerk_Of'Access);
      end if;

      Append (Output, ",""snap"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Snap_Of'Access);
      end if;

      Append (Output, ",""crackle"":");
      if Keep = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Crackle_Of'Access);
      end if;

      Append (Output, "}");
      return To_String (Output);
   end Build_JSON;

   function Build_Execution_JSON (Samples : Sample_Array; Count : Natural; Epoch : Natural) return String is
      Output : Unbounded_String;
      First  : constant Positive := Samples'First;
      Last   : constant Natural := (if Count = 0 then 0 else First + Count - 1);
   begin
      Append (Output, "{""protocol_version"":4,""epoch"":" & Natural'Image (Epoch));
      Append (Output, ",""dt_s"":");
      Append_Number (Output, Sample_Period_S);
      Append (Output, ",""first_sequence"":");
      Append (Output, Interfaces.Integer_64'Image ((if Count = 0 then 0 else Samples (First).Sequence)));
      Append (Output, ",""last_sequence"":");
      Append (Output, Interfaces.Integer_64'Image ((if Count = 0 then -1 else Samples (Last).Sequence)));
      Append (Output, ",""samples"":" & Natural'Image (Count));

      Append (Output, ",""command_index"":");
      if Count = 0 then
         Append (Output, "[]");
      else
         Append_Command_Array (Output, Samples, First, Last);
      end if;

      Append (Output, ",""position"":");
      if Count = 0 then
         Append (Output, "[[],[],[],[]]");
      else
         Append_Axis_Number_Arrays (Output, Samples, First, Last, Position_Of'Access);
      end if;

      Append (Output, ",""switch_state"":");
      if Count = 0 then
         Append (Output, "[[],[],[]]");
      else
         Append_Switch_State_Arrays (Output, Samples, First, Last);
      end if;

      Append (Output, "}");
      return To_String (Output);
   end Build_Execution_JSON;

   procedure Reset (Motor_Position : Axis_Position; Switch_State : Input_Switch_State) is
   begin
      Ring_Buffer.Reset (Motor_Position, Switch_State);
   end Reset;

   procedure Append (Motor_Position : Axis_Position; Command : Command_Index; Switch_State : Input_Switch_State) is
   begin
      Ring_Buffer.Append (Motor_Position, Command, Switch_State);
   end Append;

   function Build_JSON_Content return String is
      Snapshot    : Sample_Array_Access := null;
      Has_Builder : Boolean := False;
      Count       : Natural;
      Keep        : Natural;
      Epoch       : Natural;
   begin
      Response_Builder.Acquire;
      Has_Builder := True;
      Snapshot := new Sample_Array (1 .. Sample_Capacity);
      Ring_Buffer.Snapshot (Snapshot.all, Count, Epoch);
      Keep := Count;

      declare
         JSON : Unbounded_String;
      begin
         loop
            JSON := To_Unbounded_String (Build_JSON (Snapshot.all, Count, Keep, Epoch));
            exit when Ada.Strings.Unbounded.Length (JSON) <= Max_Response_Bytes or else Keep = 0;
            Keep := Keep / 2;
         end loop;

         Free_Snapshot (Snapshot);
         Response_Builder.Release;
         Has_Builder := False;
         return To_String (JSON);
      end;
   exception
      when others =>
         Free_Snapshot (Snapshot);
         if Has_Builder then
            Response_Builder.Release;
         end if;
         raise;
   end Build_JSON_Content;

   function Is_Decimal (Value : String) return Boolean is
   begin
      return Value'Length > 0 and then (for all C of Value => C in '0' .. '9');
   end Is_Decimal;

   function Build_Plot_Reply
     (Positions       : Position_Array;
      Length          : Natural;
      Epoch           : Natural;
      First_Sequence  : Interfaces.Integer_64;
      Newest_Sequence : Interfaces.Integer_64) return Response_Access
   is
      use type Interfaces.Unsigned_64;

      function To_Bits is new Ada.Unchecked_Conversion (Interfaces.Integer_64, Interfaces.Unsigned_64);
      function To_Bits is new Ada.Unchecked_Conversion (Long_Float, Interfaces.Unsigned_64);

      Reply  : constant Response_Access :=
        new Stream_Element_Array (1 .. Plot_Header_Bytes + 8 * 4 * Stream_Element_Offset (Length));
      Offset : Stream_Element_Offset := Reply'First;

      procedure Put (Bits : Interfaces.Unsigned_64; Bytes : Positive := 8);
      --  Append the low Bytes bytes of Bits, least significant first, so the reply is little-endian on any host.

      procedure Put (Bits : Interfaces.Unsigned_64; Bytes : Positive := 8) is
         Rest : Interfaces.Unsigned_64 := Bits;
      begin
         for I in 1 .. Bytes loop
            Reply (Offset) := Stream_Element (Rest and 16#FF#);
            Rest := Interfaces.Shift_Right (Rest, 8);
            Offset := @ + 1;
         end loop;
      end Put;
   begin
      Put (Plot_Format_Version, Bytes => 4);
      Put (Interfaces.Unsigned_64 (Epoch), Bytes => 4);
      Put (To_Bits (Sample_Period_S));
      Put (To_Bits (First_Sequence));
      Put (Interfaces.Unsigned_64 (Length));
      Put (To_Bits (Newest_Sequence));
      pragma Assert (Offset = Reply'First + Plot_Header_Bytes);

      for Axis in Axis_Name loop
         for I in Positions'First .. Positions'First + Length - 1 loop
            Put (To_Bits (Positions (I) (Axis)));
         end loop;
      end loop;
      pragma Assert (Offset = Reply'Last + 1);

      return Reply;
   end Build_Plot_Reply;

   function Plot_Samples_Content (Request : String) return Content_Access is
      Prefix : constant String := "samples/";
      Suffix : constant String := ".bin";
   begin
      if Request'Length <= Prefix'Length + Suffix'Length
        or else Request (Request'First .. Request'First + Prefix'Length - 1) /= Prefix
        or else Request (Request'Last - Suffix'Length + 1 .. Request'Last) /= Suffix
      then
         return null;
      end if;

      declare
         Arguments   : constant String :=
           Request (Request'First + Prefix'Length .. Request'Last - Suffix'Length);
         Slash       : constant Natural := Index (Arguments, "/");
         Epoch_Image : constant String := (if Slash = 0 then "" else Arguments (Arguments'First .. Slash - 1));
         After_Image : constant String := (if Slash = 0 then "" else Arguments (Slash + 1 .. Arguments'Last));
         Sign_Length : constant Natural :=
           (if After_Image'Length > 0 and then After_Image (After_Image'First) = '-' then 1 else 0);
         Epoch_Value     : Long_Long_Integer;
         Requested_Epoch : Natural;
         After_Sequence  : Interfaces.Integer_64;
         Positions       : Position_Array_Access := null;
         Reply           : Response_Access := null;
         Length          : Natural;
         Epoch           : Natural;
         First           : Interfaces.Integer_64;
         Newest          : Interfaces.Integer_64;
      begin
         if not Is_Decimal (Epoch_Image)
           or else not Is_Decimal (After_Image (After_Image'First + Sign_Length .. After_Image'Last))
         then
            return null;
         end if;

         --  An epoch or sequence too large for its type names no samples, so it is not found. 'Value raises for values
         --  outside the base type even in release builds, but the range check on the conversion to Natural is
         --  suppressed there, hence the explicit test.
         begin
            Epoch_Value := Long_Long_Integer'Value (Epoch_Image);
            After_Sequence := Interfaces.Integer_64'Value (After_Image);
         exception
            when Constraint_Error =>
               return null;
         end;
         if Epoch_Value > Long_Long_Integer (Natural'Last) then
            return null;
         end if;
         Requested_Epoch := Natural (Epoch_Value);

         Positions := new Position_Array (1 .. Plot_Reply_Sample_Capacity);
         Ring_Buffer.Positions_After (Requested_Epoch, After_Sequence, Positions.all, Length, Epoch, First, Newest);
         Reply := Build_Plot_Reply (Positions.all, Length, Epoch, First, Newest);
         Free_Positions (Positions);
         Live_Responses.Add (Reply);
         return Content_Access (Reply);
      exception
         when others =>
            Free_Positions (Positions);
            Free_Response (Reply);
            raise;
      end;
   end Plot_Samples_Content;

   procedure Release_Content (Content : not null access constant Stream_Element_Array) is
      Response : Response_Access;
   begin
      Live_Responses.Take (Content, Response);
      Free_Response (Response);
   end Release_Content;

   function JSON_String_Content return String is
   begin
      return Build_JSON_Content;
   end JSON_String_Content;

   function Execution_JSON_Content (After_Sequence : Interfaces.Integer_64) return String is
      Snapshot    : Sample_Array_Access := null;
      Has_Builder : Boolean := False;
      Count       : Natural;
      Epoch       : Natural;
   begin
      Response_Builder.Acquire;
      Has_Builder := True;
      Snapshot := new Sample_Array (1 .. Execution_Response_Sample_Capacity);
      Ring_Buffer.Snapshot_After (After_Sequence, Snapshot.all, Count, Epoch);
      declare
         JSON : constant String := Build_Execution_JSON (Snapshot.all, Count, Epoch);
      begin
         Free_Snapshot (Snapshot);
         Response_Builder.Release;
         Has_Builder := False;
         return JSON;
      end;
   exception
      when others =>
         Free_Snapshot (Snapshot);
         if Has_Builder then
            Response_Builder.Release;
         end if;
         raise;
   end Execution_JSON_Content;

begin
   Ring_Buffer.Reset ([others => 0.0], [others => False]);
end Prunt_Simulator_Samples;
