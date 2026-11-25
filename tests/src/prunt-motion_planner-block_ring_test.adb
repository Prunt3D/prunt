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

with Ada.Assertions;
with Ada.Exceptions;
with Ada.Finalization;
with Ada.Task_Identification;
with Prunt.Motion_Planner.Planner;

package body Prunt.Motion_Planner.Block_Ring_Test is

   pragma Extensions_Allowed (On);

   function Block_Allows_Blended_Entry (Data : Integer) return Boolean is
      pragma Unreferenced (Data);
   begin
      return True;
   end Block_Allows_Blended_Entry;

   procedure Test_Block_Ring_Cleanup (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         protected Gate is
            procedure Arm (Value : Positive);
            procedure Enter_Finalizer (Value : Natural; Wait : out Boolean);
            entry Wait_For_Finalizer;
            entry Continue_Finalizer;
            procedure Open;
            procedure Finish;
            function Finished return Boolean;
         private
            Target                            : Natural := 0;
            Started, Can_Finish, Has_Finished : Boolean := False;
         end Gate;

         protected body Gate is
            procedure Arm (Value : Positive) is
            begin
               Target := Value;
               Started := False;
               Can_Finish := False;
               Has_Finished := False;
            end Arm;

            procedure Enter_Finalizer (Value : Natural; Wait : out Boolean) is
            begin
               Wait := Value /= 0 and then Value = Target;
               if Wait then
                  Target := 0;
                  Started := True;
               end if;
            end Enter_Finalizer;

            entry Wait_For_Finalizer when Started is
            begin
               null;
            end Wait_For_Finalizer;

            entry Continue_Finalizer when Can_Finish is
            begin
               null;
            end Continue_Finalizer;

            procedure Finish is
            begin
               Has_Finished := True;
            end Finish;

            function Finished return Boolean
            is (Has_Finished);

            procedure Open is
            begin
               Can_Finish := True;
            end Open;
         end Gate;

         type Data is new Ada.Finalization.Controlled with record
            Value : Natural := 0;
         end record;
         overriding
         procedure Finalize (Object : in out Data);

         overriding
         procedure Finalize (Object : in out Data) is
            Wait : Boolean;
         begin
            Gate.Enter_Finalizer (Object.Value, Wait);
            if Wait then
               --  Bound the wait so a lock regression fails instead of hanging the test's cleanup.
               select
                  Gate.Continue_Finalizer;
               or
                  delay 5.0;
               end select;
               Gate.Finish;
            end if;
         end Finalize;

         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;

         function Block_Allows_Blended_Entry (Value : Data) return Boolean is
            pragma Unreferenced (Value);
         begin
            return True;
         end Block_Allows_Blended_Entry;

         Empty_Data : constant Data := (Ada.Finalization.Controlled with Value => 0);
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Data,
              Empty_Data,
              Data,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 4,
              Max_Corners_Extra_Data_Storage => 512,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);

         Blocks               : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
         Spare                : Planner.Block_Handle;
         Params               : Kinematic_Parameters := (others => <>);
         Timed_Out, Succeeded : Boolean;

         task Worker is
            entry Start (Discard : Boolean);
            entry Done (Succeeded : out Boolean);
         end Worker;

         task body Worker is
            Discard   : Boolean;
            Succeeded : Boolean;
         begin
            loop
               select
                  accept Start (Discard : Boolean) do
                     Worker.Discard := Discard;
                  end Start;
               or
                  terminate;
               end select;
               Succeeded := True;
               begin
                  if Discard then
                     Planner.Reset;
                  else
                     Planner.Release (Blocks (1));
                  end if;
               exception
                  when others =>
                     Succeeded := False;
               end;
               accept Done (Succeeded : out Boolean) do
                  Succeeded := Worker.Succeeded;
               end Done;
            end loop;
         end Worker;

         procedure Reset is
         begin
            select
               delay 5.0;
               T.Fail ("Reset must finish while a borrowed slot is being cleaned");
            then abort
               Planner.Reset;
            end select;
         end Reset;

         procedure Take (Block : in out Planner.Block_Handle) is
         begin
            Planner.Dequeue (Block, Timed_Out);
            T.Assert
              (not Timed_Out and then not Planner.Is_Empty (Block), "Planning and dequeue proceed during cleanup");
         end Take;

         procedure Wait_For_Finalizer is
         begin
            select
               Gate.Wait_For_Finalizer;
            or
               delay 5.0;
               T.Fail ("Block cleanup must enter the controlled data finalizer");
            end select;
         end Wait_For_Finalizer;

      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);

         for Value in 1 .. 2 loop
            if Value = 1 then
               Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => Value));
               Planner.Enqueue_Flush (Empty_Data);
            else
               Planner.Enqueue_Flush ((Ada.Finalization.Controlled with Value => Value));
            end if;
            Take (Blocks (1));
            Planner.Enqueue_Flush (Empty_Data);
            Gate.Arm (Value);
            Worker.Start (False);
            Wait_For_Finalizer;
            Take (Blocks (2));
            for I in 3 .. Blocks'Last loop
               Planner.Enqueue_Flush (Empty_Data);
               Take (Blocks (I));
            end loop;
            T.Assert (not Gate.Finished, "Corner and flush finalizers run without holding the ring lock");

            Reset;
            T.Assert (not Gate.Finished, "Reset preserves a slot whose borrower is still finalizing it");
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
            Planner.Enqueue_Flush (Empty_Data);
            Planner.Dequeue (Spare, Timed_Out);
            T.Assert (Timed_Out and then Planner.Is_Empty (Spare), "A cleaning slot cannot be reused across reset");
            Gate.Open;
            Worker.Done (Succeeded);
            T.Assert (Succeeded, "Release finishes successfully");
            Take (Blocks (1));
            for Block of Blocks loop
               Planner.Release (Block);
            end loop;
         end loop;

         Planner.Enqueue_Flush (Empty_Data);
         Take (Blocks (1));
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => 3));
         declare
            Tail : constant Position_Offset := Planner.Enqueue_Homing_Flush (Empty_Data);
            pragma Unreferenced (Tail);
         begin
            --  The homing handshake proves the data is in the planning slot, not still in the input queue.
            Gate.Arm (3);
            Worker.Start (True);
            Wait_For_Finalizer;
            Planner.Release (Blocks (1));
            T.Assert (not Gate.Finished, "Discard finalizers do not prevent another borrower from releasing");
            Gate.Open;
            Worker.Done (Succeeded);
            T.Assert (Succeeded, "Discard finishes successfully");
         end;
         abort Planner.Runner;
      exception
         when others =>
            Gate.Open;
            abort Worker;
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when Tasking_Error =>
                  null;
            end;
            abort Planner.Runner;
            for Block of Blocks loop
               Planner.Release (Block);
            end loop;
            Planner.Release (Spare);
            raise;
      end;
   end Test_Block_Ring_Cleanup;

   procedure Test_Block_Ring_Cleanup_Exceptions (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Counts is array (Positive range 1 .. 3) of Natural;
         protected Faults is
            procedure Arm (Mode : Positive);
            procedure Finalized (Value : Positive; Fail : out Boolean);
            procedure Snapshot (Result : out Counts);
         private
            Active_Mode   : Natural := 0;
            Finalizations : Counts := [others => 0];
         end Faults;

         protected body Faults is
            procedure Arm (Mode : Positive) is
            begin
               Active_Mode := Mode;
               Finalizations := [others => 0];
            end Arm;

            procedure Finalized (Value : Positive; Fail : out Boolean) is
            begin
               Fail := False;
               if Active_Mode /= 0 then
                  Finalizations (Value) := @ + 1;
                  Fail := Active_Mode = 3 or else (if Active_Mode = 1 then Value < 3 else Value = 3);
               end if;
            end Finalized;

            procedure Snapshot (Result : out Counts) is
            begin
               Result := Finalizations;
               Active_Mode := 0;
            end Snapshot;
         end Faults;

         type Data is new Ada.Finalization.Controlled with record
            Value : Natural := 0;
         end record;
         overriding
         procedure Finalize (Object : in out Data);

         overriding
         procedure Finalize (Object : in out Data) is
            Value : constant Natural := Object.Value;
            Fail  : Boolean;
         begin
            Object.Value := 0;
            if Value /= 0 then
               Faults.Finalized (Value, Fail);
               if Fail then
                  raise Constraint_Error with "Injected block data finalizer failure";
               end if;
            end if;
         end Finalize;

         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;

         function Block_Allows_Blended_Entry (Value : Data) return Boolean is
            pragma Unreferenced (Value);
         begin
            return True;
         end Block_Allows_Blended_Entry;

         Empty_Data : constant Data := (Ada.Finalization.Controlled with Value => 0);
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Data,
              Empty_Data,
              Data,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 4,
              Max_Corners_Extra_Data_Storage => 512,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);

         Block         : Planner.Block_Handle;
         Blocks        : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
         Params        : Kinematic_Parameters := (others => <>);
         Finalizations : Counts;
         Timed_Out     : Boolean;

         procedure Take (Block : in out Planner.Block_Handle) is
         begin
            Planner.Dequeue (Block, Timed_Out);
            T.Assert
              (not Timed_Out and then not Planner.Is_Empty (Block),
               "Every ring slot remains available after cleanup errors");
         end Take;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);

         for Mode in 1 .. 3 loop
            for Value in 1 .. 2 loop
               Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => Value));
            end loop;
            Planner.Enqueue_Flush ((Ada.Finalization.Controlled with Value => 3));
            Take (Block);
            Faults.Arm (Mode);
            begin
               Planner.Release (Block);
               T.Fail ("Release must propagate the finalizer failure");
            exception
               when Program_Error =>
                  null;
            end;
            Faults.Snapshot (Finalizations);
            T.Assert (Planner.Is_Empty (Block), "Exceptional release must clear the caller's handle");
            T.Assert (Finalizations = Counts'[others => 1], "All corner and flush data is finalized despite errors");
            Planner.Release (Block);

            Planner.Reset;
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
            for I in Blocks'Range loop
               Planner.Enqueue_Flush (Empty_Data);
            end loop;
            for B of Blocks loop
               Take (B);
            end loop;
            for B of Blocks loop
               Planner.Release (B);
            end loop;
         end loop;

         --  Automatic cleanup must finalize all handles even if one data finalizer raises.
         begin
            declare
               Owned : array (Counts'Range) of Planner.Block_Handle;
            begin
               for I in Owned'Range loop
                  Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => I));
                  Planner.Enqueue_Flush (Empty_Data);
                  Take (Owned (I));
               end loop;
               Faults.Arm (3);
            end;
            T.Fail ("Handle finalization must propagate the cleanup failure");
         exception
            when Program_Error =>
               null;
         end;
         Faults.Snapshot (Finalizations);
         T.Assert (Finalizations = Counts'[others => 1], "Automatic cleanup visits every owned slot despite errors");
         for B of Blocks loop
            Planner.Enqueue_Flush (Empty_Data);
            Take (B);
         end loop;
         for B of Blocks loop
            Planner.Release (B);
         end loop;

         --  Also fail while discarding two ready slots and one planning slot. The homing handshake establishes
         --  that all three blocks have consumed their corner data before the faults are armed.
         for Value in 1 .. 2 loop
            Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => Value));
            Planner.Enqueue_Flush (Empty_Data);
         end loop;
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => 3));
         declare
            Tail : constant Position_Offset := Planner.Enqueue_Homing_Flush (Empty_Data);
            pragma Unreferenced (Tail);
         begin
            Faults.Arm (3);
            begin
               Planner.Reset;
               T.Fail ("Discard must propagate the finalizer failure");
            exception
               when Program_Error =>
                  null;
            end;
            Faults.Snapshot (Finalizations);
            T.Assert (Finalizations = Counts'[others => 1], "Discard cleans every reserved slot before raising");
         end;
         select
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         or
            delay 5.0;
            T.Fail ("A failed reset must leave the planner accepting Setup");
         end select;
         for I in Blocks'Range loop
            Planner.Enqueue_Flush (Empty_Data);
         end loop;
         for B of Blocks loop
            Take (B);
         end loop;
         for B of Blocks loop
            Planner.Release (B);
         end loop;
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            Faults.Snapshot (Finalizations);
            --  A regression may leave a handle in Cleaning. Do not let a second release failure prevent the
            --  runner from being stopped while unwinding the failed assertion.
            begin
               Planner.Release (Block);
            exception
               when others =>
                  null;
            end;
            for B of Blocks loop
               begin
                  Planner.Release (B);
               exception
                  when others =>
                     null;
               end;
            end loop;
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when others =>
                  null;
            end;
            abort Planner.Runner;
            raise;
      end;
   end Test_Block_Ring_Cleanup_Exceptions;

   procedure Test_Block_Ring_Lifetime (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                       => 4,
              Max_Corners_Extra_Data_Count      => 2,
              Max_Corners_Extra_Data_Storage    => 128,
              Max_Corners_Extra_Data_Per_Corner => 2,
              Input_Queue_Length                => 64,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         use type Planner.Execution_Block_Kind;
         use type Planner.Corners_Index;

         Blocks               : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
         Spare                : Planner.Block_Handle;
         Params               : Kinematic_Parameters := (others => <>);
         Timed_Out            : Boolean;
         Seen_Count, Seen_Sum : Natural := 0;
         Last_ID              : Planner_Corner_ID := 0;

         procedure Check_Data (Block : Planner.Block_Handle; Count, Sum : Natural);
         procedure Enqueue_Block (Value : Positive);
         procedure Reset;
         procedure Setup;
         procedure Stop_Runner;
         procedure Take (Block : in out Planner.Block_Handle);
         procedure Visit (Data : in out Integer);

         procedure Check_Data (Block : Planner.Block_Handle; Count, Sum : Natural) is
         begin
            Seen_Count := 0;
            Seen_Sum := 0;
            for Corner in 1 .. Planner.Corner_Count (Block) loop
               Planner.Corner_Extra_Data (Block, Corner, Visit'Access);
            end loop;
            T.Assert (Seen_Count = Count and then Seen_Sum = Sum, "Only this block's extra data is retained");
         end Check_Data;

         procedure Enqueue_Block (Value : Positive) is
         begin
            Planner.Enqueue_Move ([X_Axis => Dimensionless (Value) * mm, others => 0.0 * mm], 10.0 * mm / s);
            Planner.Enqueue_Corner_Extra_Data (Value);
            Planner.Enqueue_Flush (Value);
         end Enqueue_Block;

         procedure Reset is
         begin
            select
               delay 5.0;
               T.Fail ("Reset must wake a planner waiting for a free ring slot or input");
            then abort
               Planner.Reset;
            end select;
         end Reset;

         procedure Setup is
         begin
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         end Setup;

         procedure Stop_Runner is
         begin
            --  Reset wakes a task blocked inside protected preprocessing. Its rendezvous may then wait forever
            --  if the task was already reset, so cleanup must also work while it is waiting for Setup or has died.
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when Tasking_Error =>
                  null;
            end;
            abort Planner.Runner;
            for Block of Blocks loop
               Planner.Release (Block);
            end loop;
            Planner.Release (Spare);
         end Stop_Runner;

         procedure Take (Block : in out Planner.Block_Handle) is
         begin
            for Attempt in 1 .. 5 loop
               Planner.Dequeue (Block, Timed_Out);
               exit when not Timed_Out;
            end loop;
            T.Assert (not Timed_Out and then not Planner.Is_Empty (Block), "A completed block must be available");
         end Take;

         procedure Visit (Data : in out Integer) is
         begin
            Seen_Count := @ + 1;
            Seen_Sum := @ + Data;
         end Visit;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Setup;

         for I in Blocks'Range loop
            Enqueue_Block (I);
         end loop;
         for I in Blocks'Range loop
            Take (Blocks (I));
            T.Assert (Planner.Flush_Resetting_Data (Blocks (I)) = I, "Blocks are dequeued in input order");
            T.Assert
              (Planner.Block_Start_Pos (Blocks (I)) (X_Axis) = Dimensionless (I - 1) * mm,
               "Planning the next slot carries forward the previous endpoint");
            Check_Data (Blocks (I), 1, I);
         end loop;

         begin
            Planner.Dequeue (Blocks (1), Timed_Out);
            T.Fail ("Dequeue must reject a populated handle");
         exception
            when Program_Error | Ada.Assertions.Assertion_Error =>
               null;
         end;
         T.Assert (Planner.Flush_Resetting_Data (Blocks (1)) = 1, "A rejected dequeue keeps the handle's slot");

         Enqueue_Block (Planner.Block_Capacity + 1);
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert (Timed_Out and then Planner.Is_Empty (Spare), "All borrowed slots apply backpressure");
         Planner.Release (Blocks (2));
         T.Assert (Planner.Is_Empty (Blocks (2)), "Release clears the caller's reference");
         Planner.Release (Blocks (2));
         Take (Spare);
         T.Assert
           (Planner.Flush_Resetting_Data (Spare) = Planner.Block_Capacity + 1, "The next block survives a full ring");
         Check_Data (Spare, 1, Planner.Block_Capacity + 1);
         Check_Data (Blocks (1), 1, 1);
         Check_Data (Blocks (3), 1, 3);

         Reset;
         T.Assert (Planner.Flush_Resetting_Data (Blocks (1)) = 1, "Reset preserves borrowed metadata");
         Check_Data (Blocks (1), 1, 1);
         Setup;
         Enqueue_Block (Planner.Block_Capacity + 2);
         Planner.Dequeue (Blocks (2), Timed_Out);
         T.Assert
           (Timed_Out and then Planner.Is_Empty (Blocks (2)), "Setup cannot overwrite slots borrowed before reset");
         Planner.Release (Blocks (3));
         Take (Blocks (2));
         T.Assert
           (Planner.Flush_Resetting_Data (Blocks (2)) = Planner.Block_Capacity + 2,
            "Only new input executes after reset");
         T.Assert
           (Planner.Block_Start_Pos (Blocks (2)) = Position'[others => 0.0 * mm],
            "Reset restores the initial position");
         Check_Data (Blocks (1), 1, 1);
         Planner.Release (Spare);
         for Block of Blocks loop
            Planner.Release (Block);
         end loop;

         --  Ownership is released by the handle itself, both on normal exit and during exception unwinding.
         for Raise_Error in Boolean loop
            declare
               Test_Error : exception;
            begin
               declare
                  Owned : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
               begin
                  for I in Owned'Range loop
                     T.Assert (Planner.Is_Empty (Owned (I)), "A new handle is empty");
                     Enqueue_Block (I);
                     Take (Owned (I));
                  end loop;
                  if Raise_Error then
                     raise Test_Error;
                  end if;
               end;
            exception
               when Test_Error =>
                  null;
            end;
            for I in Blocks'Range loop
               Enqueue_Block (I);
               Take (Blocks (I));
               T.Assert (Planner.Flush_Resetting_Data (Blocks (I)) = I, "Scope exit returns every slot");
            end loop;
            for Block of Blocks loop
               Planner.Release (Block);
            end loop;
         end loop;

         --  Wrap repeatedly through the same storage, changing the discriminant and populated array ranges.
         for I in 1 .. 180 loop
            for Move in 1 .. I mod 3 loop
               Planner.Enqueue_Move ([X_Axis => Dimensionless (10 + Move) * mm, others => 0.0 * mm], 10.0 * mm / s);
            end loop;
            Planner.Enqueue_Corner_Extra_Data (I);
            Planner.Enqueue_Flush (I);
            Take (Spare);
            T.Assert
              (Planner.Corner_Count (Spare) = Planner.Corners_Index (1 + I mod 3),
               "Reused slots have the new corner count");
            T.Assert (Planner.Flush_Resetting_Data (Spare) = I, "Wraparound preserves FIFO metadata");
            Check_Data (Spare, 1, I);
            T.Assert
              (Planner.Corner_ID (Spare, Planner.Corner_Count (Spare)) > Last_ID,
               "Corner IDs advance across ring reuse");
            Last_ID := Planner.Corner_ID (Spare, Planner.Corner_Count (Spare));
            for Corner in 2 .. Planner.Corner_Count (Spare) loop
               T.Assert
                 (Planner.Segment_Pos_At_Time (Spare, Corner, Planner.Segment_Time (Spare, Corner)) (X_Axis)
                  = Dimensionless (9 + Integer (Corner)) * mm,
                  "Reused geometry has the new segment endpoint");
            end loop;
            Planner.Release (Spare);
         end loop;

         --  Leave the producer idle at both a motion-block limit and an overflow-block limit. Neither block
         --  can be published until the next command establishes whether the corner has more extra data.
         Planner.Enqueue_Move ([X_Axis => 20.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         for I in 1 .. 2 loop
            Planner.Enqueue_Corner_Extra_Data (10 * I);
         end loop;
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert (Timed_Out and then Planner.Is_Empty (Spare), "A full motion block waits for corner continuation");
         for I in 3 .. 4 loop
            Planner.Enqueue_Corner_Extra_Data (10 * I);
         end loop;
         Take (Blocks (1));
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert (Timed_Out and then Planner.Is_Empty (Spare), "A full overflow block waits for corner continuation");
         Planner.Enqueue_Corner_Extra_Data (50);
         Planner.Enqueue_Flush (60);
         for I in 2 .. 3 loop
            Take (Blocks (I));
         end loop;
         T.Assert (Planner.Block_Kind (Blocks (1)) = Planner.Motion_Block_Kind, "Motion precedes overflow");
         T.Assert (Planner.Has_Associated_Overflow_Block (Blocks (1)), "Motion delays publication for overflow");
         T.Assert
           (Planner.Block_Kind (Blocks (2)) = Planner.Extra_Data_Overflow_Block_Kind,
            "Extra data uses its own ring slot");
         T.Assert
           (Planner.Corner_ID (Blocks (1), Planner.Corner_Count (Blocks (1))) = Planner.Corner_ID (Blocks (2), 1),
            "Overflow keeps the motion corner's identifier");
         T.Assert (Planner.Has_Associated_Overflow_Block (Blocks (2)), "Overflow delays publication for more data");
         T.Assert
           (not Planner.Has_Associated_Overflow_Block (Blocks (3))
            and then Planner.Corner_ID (Blocks (2), 1) = Planner.Corner_ID (Blocks (3), 1),
            "Only the last overflow block publishes the shared corner identifier");
         Check_Data (Blocks (1), 2, 30);
         Check_Data (Blocks (2), 2, 70);
         Check_Data (Blocks (3), 1, 50);
         for Block of Blocks loop
            Planner.Release (Block);
         end loop;
         Take (Spare);
         Check_Data (Spare, 0, 0);
         T.Assert (Planner.Flush_Resetting_Data (Spare) = 60, "Flush follows all overflow data");
         Planner.Release (Spare);

         --  The corner-count limit also leaves the final corner open for data arriving later.
         for I in 21 .. 23 loop
            Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * mm, others => 0.0 * mm], 10.0 * mm / s);
         end loop;
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert
           (Timed_Out and then Planner.Is_Empty (Spare), "The corner-count limit waits for corner continuation");
         Planner.Enqueue_Corner_Extra_Data (70);
         Planner.Enqueue_Flush (80);
         for I in 1 .. 3 loop
            Take (Blocks (I));
         end loop;
         T.Assert (Planner.Has_Associated_Overflow_Block (Blocks (1)), "Late data follows a full motion block");
         Check_Data (Blocks (2), 1, 70);
         for Block of Blocks loop
            Planner.Release (Block);
         end loop;

         Planner.Enqueue_Corner_Extra_Data (90);
         Planner.Enqueue_Corner_Extra_Data (91);
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert
           (Timed_Out and then Planner.Is_Empty (Spare), "The planner is waiting for a capacity-boundary lookahead");
         Reset;
         Setup;

         --  Reset also discards work in the ready queue and any partially assembled next block.
         Enqueue_Block (30);
         Enqueue_Block (31);
         Enqueue_Block (32);
         Take (Spare);
         Planner.Release (Spare);
         Planner.Enqueue_Move ([X_Axis => 33.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Corner_Extra_Data (33);
         Reset;
         Setup;
         Enqueue_Block (40);
         Take (Spare);
         T.Assert (Planner.Flush_Resetting_Data (Spare) = 40, "Reset discards all pending blocks and input");
         Check_Data (Spare, 1, 40);
         Planner.Release (Spare);
         Reset;
         abort Planner.Runner;
      exception
         when others =>
            Stop_Runner;
            raise;
      end;
   end Test_Block_Ring_Lifetime;

   procedure Test_Block_Ring_Reset_During_Dequeue (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 4,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Block     : Planner.Block_Handle;
         Params    : Kinematic_Parameters := (others => <>);
         Timed_Out : Boolean;

         procedure Reset;
         procedure Setup;

         procedure Reset is
         begin
            select
               delay 5.0;
               T.Fail ("Reset must wake a planner holding a dequeue transaction");
            then abort
               Planner.Reset;
            end select;
         exception
            when Tasking_Error =>
               T.Fail ("A reset during a dequeue transaction terminated the planner");
         end Reset;

         procedure Setup is
         begin
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         end Setup;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Setup;

         --  Each command wakes the idle planner with its dequeue transaction already open. Resetting immediately
         --  usually clears the queue before the planner commits, so every command kind is exercised many times.
         for I in 1 .. 600 loop
            case I mod 3 is
               when 0      =>
                  Planner.Enqueue_Move ([X_Axis => 1.0 * mm, others => 0.0 * mm], 10.0 * mm / s);

               when 1      =>
                  Planner.Enqueue_Corner_Extra_Data (I);

               when others =>
                  Planner.Enqueue_Flush (I);
            end case;
            Reset;
            Setup;
         end loop;

         Planner.Enqueue_Flush (-1);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert
           (not Timed_Out and then Planner.Flush_Resetting_Data (Block) = -1,
            "The planner keeps working after resets during dequeue transactions");
         Planner.Release (Block);
         Reset;
         abort Planner.Runner;
      exception
         when others =>
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when Tasking_Error =>
                  null;
            end;
            abort Planner.Runner;
            Planner.Release (Block);
            raise;
      end;
   end Test_Block_Ring_Reset_During_Dequeue;

   procedure Test_Block_Ring_Termination (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is range 1 .. 1;
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 4,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Block            : Planner.Block_Handle;
         Timed_Out        : Boolean;
         Failure_Reported : Boolean := False;
         task Stopper;
         task body Stopper is
         begin
            --  Allow Dequeue to block before terminating the idle runner. No preprocessing wakeup is needed.
            delay 0.1;
            abort Planner.Runner;
         end Stopper;
      begin
         select
            delay 0.75;
         then abort
            begin
               Planner.Dequeue (Block, Timed_Out);
            exception
               when Tasking_Error =>
                  Failure_Reported := True;
            end;
         end select;
         T.Assert (Failure_Reported, "Termination wakes a pending dequeue before its one-second polling timeout");
      exception
         when others =>
            abort Planner.Runner;
            raise;
      end;
   end Test_Block_Ring_Termination;

   procedure Test_Discarded_Input_Releases_Blocked_Enqueue (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 4,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry,
              Input_Queue_Wait_Threshold     => 4);

         Move_Pairs : constant := 100;
         --  Far more stopped blocks than the five ring slots and four queue entries hold while nothing is dequeued.

         protected Producer_State is
            procedure Finish (Without_Exception : Boolean);
            function Finished return Boolean;
            function Finished_Without_Exception return Boolean;
            entry Wait_Until_Finished;
         private
            Done      : Boolean := False;
            Completed : Boolean := False;
         end Producer_State;

         protected body Producer_State is
            procedure Finish (Without_Exception : Boolean) is
            begin
               Done := True;
               Completed := Without_Exception;
            end Finish;

            function Finished return Boolean is
            begin
               return Done;
            end Finished;

            function Finished_Without_Exception return Boolean is
            begin
               return Completed;
            end Finished_Without_Exception;

            entry Wait_Until_Finished when Done is
            begin
               null;
            end Wait_Until_Finished;
         end Producer_State;

         Params           : Kinematic_Parameters := (others => <>);
         Block            : Planner.Block_Handle;
         Timed_Out        : Boolean;
         Space_Returned   : Boolean := False;
         Producer_Stopped : Boolean := False;
         Discarded_ID     : Planner_Corner_ID;

         procedure Reset;
         procedure Setup;

         procedure Reset is
         begin
            select
               delay 5.0;
               T.Fail ("Reset must not wait for the blocked producer");
            then abort
               Planner.Reset;
            end select;
         end Reset;

         procedure Setup is
         begin
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         end Setup;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Setup;

         declare
            task Producer;

            task body Producer is
            begin
               for I in 1 .. Move_Pairs loop
                  Planner.Enqueue_Move
                    ([X_Axis => (if I mod 2 = 0 then 0.0 * mm else 1.0 * mm), others => 0.0 * mm], 10.0 * mm / s);
                  Planner.Enqueue_Flush (I);
               end loop;
               Producer_State.Finish (Without_Exception => True);
            exception
               when others =>
                  Producer_State.Finish (Without_Exception => False);
            end Producer;
         begin
            --  Nothing dequeues, so the producer fills the ring and the input queue and then waits for space.
            delay 0.5;
            T.Assert (not Producer_State.Finished, "Enqueue waits for space while nothing consumes planned blocks");

            select
               delay 0.2;
            then abort
               Planner.Wait_For_Input_Space;
               Space_Returned := True;
            end select;
            T.Assert (not Space_Returned, "Waiting for input space blocks while the input queue is full");

            Discarded_ID := Planner.Get_Last_Assigned_Corner_ID;
            T.Assert
              (Planner.Get_State_Anchor_Corner_ID = Discarded_ID,
               "State is anchored at the last assigned corner while input is accepted");
            Planner.Discard_Input;

            select
               delay 5.0;
            then abort
               Producer_State.Wait_Until_Finished;
               Producer_Stopped := True;
            end select;
            T.Assert (Producer_Stopped, "Discarding input releases an enqueue waiting for queue space");
            T.Assert
              (Producer_State.Finished_Without_Exception,
               "A discarded enqueue returns, so the producer's later enqueues return too");
            T.Assert
              (Planner.Get_Last_Assigned_Corner_ID = Discarded_ID, "Discarded commands are not assigned corner IDs");
            T.Assert
              (Planner.Get_State_Anchor_Corner_ID = Planner.Discarded_Input_Anchor_ID,
               "State planned with discarded input is anchored at a corner that never executes");

            Space_Returned := False;
            select
               delay 5.0;
            then abort
               Planner.Wait_For_Input_Space;
               Space_Returned := True;
            end select;
            T.Assert (Space_Returned, "Waiting for input space returns while input is discarded");
         exception
            when others =>
               --  Leaving this block waits for Producer, which may still be waiting for queue space.
               Planner.Discard_Input;
               raise;
         end;

         Reset;
         Setup;
         T.Assert
           (Planner.Get_State_Anchor_Corner_ID = Planner.Get_Last_Assigned_Corner_ID,
            "Reset anchors state at the last assigned corner again");

         Space_Returned := False;
         select
            delay 5.0;
         then abort
            Planner.Wait_For_Input_Space;
            Space_Returned := True;
         end select;
         T.Assert (Space_Returned, "A reset planner has its whole input queue free");

         Planner.Enqueue_Move ([X_Axis => 1.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (-1);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert
           (not Timed_Out and then Planner.Flush_Resetting_Data (Block) = -1,
            "Reset ends discarding so the planner accepts input again");
         Planner.Release (Block);
         Reset;
         abort Planner.Runner;
      exception
         when others =>
            Planner.Discard_Input;
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when Tasking_Error =>
                  null;
            end;
            abort Planner.Runner;
            Planner.Release (Block);
            raise;
      end;
   end Test_Discarded_Input_Releases_Blocked_Enqueue;

   procedure Test_Input_Space_Waits_For_Extra_Data_Storage (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                       => 4,
              Max_Corners_Extra_Data_Count      => 2,
              Max_Corners_Extra_Data_Storage    => 512,
              Input_Queue_Length                => 64,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry,
              Input_Queue_Wait_Threshold        => 4,
              Extra_Data_Storage_Wait_Threshold => 480);

         Max_Items : constant := 8;
         --  Each item takes a node of three pointers and an Integer, so a few items leave less than the threshold free
         --  while the store still has room for more than this many and the input queue is nearly empty.

         Blocks    : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
         Params    : Kinematic_Parameters := (others => <>);
         Timed_Out : Boolean;
         Enqueued  : Natural := 0;

         procedure Reset;
         procedure Setup;
         procedure Stop_Runner;
         procedure Take (Block : in out Planner.Block_Handle);
         function Wait_Returns (Timeout : Duration) return Boolean;

         procedure Reset is
         begin
            select
               delay 5.0;
               T.Fail ("Reset must wake a planner waiting for a free ring slot or input");
            then abort
               Planner.Reset;
            end select;
         end Reset;

         procedure Setup is
         begin
            Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         end Setup;

         procedure Stop_Runner is
         begin
            begin
               select
                  delay 5.0;
               then abort
                  Planner.Reset;
               end select;
            exception
               when Tasking_Error =>
                  null;
            end;
            abort Planner.Runner;
            for Block of Blocks loop
               Planner.Release (Block);
            end loop;
         end Stop_Runner;

         procedure Take (Block : in out Planner.Block_Handle) is
         begin
            for Attempt in 1 .. 5 loop
               Planner.Dequeue (Block, Timed_Out);
               exit when not Timed_Out;
            end loop;
            T.Assert (not Timed_Out and then not Planner.Is_Empty (Block), "A completed block must be available");
         end Take;

         function Wait_Returns (Timeout : Duration) return Boolean is
         begin
            select
               delay Timeout;
               return False;
            then abort
               Planner.Wait_For_Input_Space;
            end select;
            return True;
         end Wait_Returns;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Setup;

         --  Holding every ring slot stops the planner from taking input, so queued extra data stays in the store.
         for I in Blocks'Range loop
            Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * mm, others => 0.0 * mm], 10.0 * mm / s);
            Planner.Enqueue_Flush (I);
            Take (Blocks (I));
         end loop;

         T.Assert (Wait_Returns (5.0), "Input space is available while the extra data store is empty");

         for I in 1 .. Max_Items loop
            exit when not Wait_Returns (0.2);
            Planner.Enqueue_Corner_Extra_Data (I);
            Enqueued := I;
         end loop;
         T.Assert (Enqueued > 0, "A little extra data leaves the threshold free");
         T.Assert
           (Enqueued < Max_Items,
            "Waiting for input space blocks once too little extra data storage is free, while queue entries are free");

         for Block of Blocks loop
            Planner.Release (Block);
         end loop;
         T.Assert (Wait_Returns (5.0), "The wait returns once the planner takes the queued extra data");

         Reset;
         abort Planner.Runner;
      exception
         when others =>
            Stop_Runner;
            raise;
      end;
   end Test_Input_Space_Waits_For_Extra_Data_Storage;

   procedure Test_Inter_Block_Chain_Lifetime (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Params       : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         Block, Spare : Planner.Block_Handle;
         Timed_Out    : Boolean;
         Tail         : Position_Offset;
         Seam         : Position;
      begin
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         for I in 1 .. 2 loop
            Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
            Planner.Enqueue_Flush (0);
         end loop;
         Planner.Enqueue_Move ([X_Axis => 30.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         --  This handshake occurs after the preceding two blocks were published. It gives a deterministic
         --  publication barrier without relying on the scheduler or a timed delay.
         Tail := Planner.Enqueue_Homing_Flush (1);
         T.Assert (Tail (X_Axis) > 0.0 * mm, "The following homing block reached its planning handshake");
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The first prepared block can be borrowed");
         Planner.Prepare_Segment (Block, 2);
         T.Assert (Planner.Has_Next_Block (Block), "The prepared successor is accepted at the tail decision");
         Seam := Planner.Segment_Pos_At_Time (Block, 2, Planner.Segment_Time (Block, 2));
         Planner.Reset;
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Flush (1);
         Planner.Dequeue (Spare, Timed_Out);
         T.Assert (not Timed_Out, "Setup can use free slots while the old chain remains borrowed");
         Planner.Advance_Block (Block);
         T.Assert (not Planner.Has_Next_Block (Block), "The chain stops before the homing boundary");
         T.Assert
           (abs (Seam - Planner.Block_Start_Pos (Block)) < 1.0E-8 * mm,
            "The chain remains continuous after reset and another setup");
         Planner.Release (Block);
         Planner.Release (Spare);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Inter_Block_Chain_Lifetime;

   procedure Test_Inter_Block_Streaming (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         Total_Blocks         : constant Positive := 1_000;
         Policy_Calls         : Natural := 0
         with Atomic;
         First_Started        : Boolean := False
         with Atomic;
         Publication_Complete : Boolean := False
         with Atomic;
         Producer_Failed      : Boolean := False
         with Atomic;
         function Allow_Entry (Data : Integer) return Boolean is
            pragma Unreferenced (Data);
         begin
            Policy_Calls := @ + 1;
            return True;
         end Allow_Entry;
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 80,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Allow_Entry);
         Params               : Kinematic_Parameters := (others => <>);
         Block                : Planner.Block_Handle;
         Timed_Out            : Boolean;
         Seam                 : Position;
         Completed            : Natural := 0;
         Prefix_Time          : Time;
         task Producer is
            entry Start;
         end Producer;
         task body Producer is
            Tail : Position_Offset;
         begin
            accept Start;
            for I in 1 .. Total_Blocks loop
               if I = 1 then
                  for J in 1 .. 40 loop
                     Planner.Enqueue_Move
                       ([X_Axis => Dimensionless (J) * 0.25 * mm, others => 0.0 * mm], 10.0 * mm / s);
                  end loop;
               else
                  Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
               end if;
               Planner.Enqueue_Flush (if I = Total_Blocks then 1 else 0);
               if I = 1 then
                  while not First_Started loop
                     delay 0.001;
                  end loop;
               end if;
            end loop;
            Planner.Enqueue_Move
              ([X_Axis => Dimensionless (Total_Blocks + 1) * 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
            Tail := Planner.Enqueue_Homing_Flush (1);
            Publication_Complete := Tail (X_Axis) > 0.0 * mm;
         exception
            when others =>
               Producer_Failed := True;
         end Producer;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100_000.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100_000.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Producer.Start;
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The streaming root is available");
         Prefix_Time := Planner.Segment_Time (Block, 2);
         Planner.Prepare_Segment (Block, 2);
         T.Assert (not Planner.Has_Next_Block (Block), "The long first block begins before a successor exists");
         First_Started := True;
         for I in 1 .. Total_Blocks loop
            --  Entering the next boundary's policy proves this boundary was published. This keeps the producer
            --  deliberately ahead without relying on a fixed sleep or requiring the entire stream to fit in memory.
            if I < Total_Blocks then
               select
                  delay 5.0;
                  T.Fail ("Producer failed to prepare streaming boundary" & I'Image);
               then abort
                  loop
                     exit when
                       Producer_Failed
                       or else (if I < Total_Blocks - 1 then Policy_Calls > I else Publication_Complete);
                     delay 0.001;
                  end loop;
               end select;
               T.Assert (not Producer_Failed, "The streaming producer stays alive");
            end if;
            for Corner in Planner.Finishing_Corners_Index'First .. Planner.Corner_Count (Block) loop
               Planner.Prepare_Segment (Block, Corner);
            end loop;
            if I = 1 then
               T.Assert
                 (Planner.Segment_Time (Block, 2) = Prefix_Time,
                  "A blend prepared after execution starts preserves the already consumed prefix");
            end if;
            T.Assert
              (Planner.Has_Next_Block (Block) = (I < Total_Blocks),
               "Only the stream's terminal block has a stopped exit");
            Seam :=
              Planner.Segment_Pos_At_Time
                (Block, Planner.Corner_Count (Block), Planner.Segment_Time (Block, Planner.Corner_Count (Block)));
            if I < Total_Blocks then
               T.Assert
                 (Planner.Segment_Vel_Ratio_At_Time
                    (Block, Planner.Corner_Count (Block), Planner.Segment_Time (Block, Planner.Corner_Count (Block)))
                  > 0.0,
                  "Every moving boundary retains nonzero speed");
               Planner.Advance_Block (Block);
               T.Assert
                 (abs (Seam - Planner.Block_Start_Pos (Block)) < 1.0E-8 * mm,
                  "Position remains continuous through slot reuse");
            end if;
            Completed := @ + 1;
         end loop;
         T.Assert
           (Planner.Block_Capacity = 5 and then Completed = Total_Blocks,
            "A thousand-block stream executes through five reusable slots with one dequeue");
         T.Assert (Seam (X_Axis) = Dimensionless (Total_Blocks) * 10.0 * mm, "The final endpoint is exact");
         Planner.Release (Block);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            abort Producer;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Inter_Block_Streaming;

   procedure Test_Inter_Block_Missed_Deadline (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         Entered, Continue_Planning : Boolean := False
         with Atomic;
         function Allow_Entry (Data : Integer) return Boolean is
            pragma Unreferenced (Data);
         begin
            Entered := True;
            while not Continue_Planning loop
               delay 0.001;
            end loop;
            return True;
         end Allow_Entry;
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Allow_Entry);
         Params                     : Kinematic_Parameters := (others => <>);
         Block                      : Planner.Block_Handle;
         Timed_Out                  : Boolean;
         Original_Time              : Time;
         Tail                       : Position_Offset;
      begin
         Params.Bounds :=
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm);
         Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "Borrow the first block before its successor is planned");
         Original_Time := Planner.Segment_Time (Block, 2);
         Planner.Enqueue_Move ([X_Axis => 20.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         select
            delay 5.0;
            T.Fail ("Planner did not enter the controlled blend preparation");
         then abort
            while not Entered loop
               delay 0.001;
            end loop;
         end select;
         --  Must return while the planner remains blocked inside the policy, using the immutable stopping plan.
         Planner.Prepare_Segment (Block, 2);
         T.Assert (not Planner.Has_Next_Block (Block), "An unfinished blend cannot be selected");
         T.Assert (Planner.Segment_Time (Block, 2) = Original_Time, "The original stopping profile is untouched");
         Continue_Planning := True;
         Planner.Enqueue_Move ([X_Axis => 30.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Tail := Planner.Enqueue_Homing_Flush (1);
         T.Assert (Tail (X_Axis) > 0.0 * mm, "The losing producer completes and publishes its stopped successor");
         T.Assert (not Planner.Has_Next_Block (Block), "A late publication cannot change the chosen trajectory");
         Planner.Release (Block);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The rejected blend's successor remains queued");
         T.Assert
           (Planner.Segment_Vel_Ratio_At_Time (Block, 2, 0.0 * s) = 0.0,
            "The successor's stopped entry is restored when publication loses the deadline");
         T.Assert
           (Planner.Block_Start_Pos (Block) = Position'[X_Axis => 10.0 * mm, others => 0.0 * mm],
            "The successor starts at the original stopped endpoint");
         Planner.Release (Block);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            Continue_Planning := True;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Inter_Block_Missed_Deadline;

   procedure Test_Inter_Block_Declined_Successor (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Params    : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         Block     : Planner.Block_Handle;
         Blocks    : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
         Timed_Out : Boolean;
         Tail      : Position_Offset;
      begin
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         for I in 1 .. 2 loop
            Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
            Planner.Enqueue_Flush (0);
         end loop;
         Planner.Enqueue_Move ([X_Axis => 30.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         --  The homing handshake occurs after the first two blocks were published, so the first offers the second.
         Tail := Planner.Enqueue_Homing_Flush (1);
         T.Assert (Tail (X_Axis) > 0.0 * mm, "The following homing block reached its planning handshake");
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The first block can be borrowed");
         --  A reset pause can stop before the tail is chosen, releasing the block with its successor still offered.
         Planner.Release (Block);
         Planner.Resolve_Homing_Position ([X_Axis => 30.0 * mm, others => 0.0 * mm]);
         --  The homing block starts where the discarded successor ended, which execution never reached.
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (Timed_Out, "Blocks queued after a discarded successor are withheld until reset");
         Planner.Reset;
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         for I in Blocks'Range loop
            Planner.Enqueue_Flush (1);
         end loop;
         for B of Blocks loop
            Planner.Dequeue (B, Timed_Out);
            T.Assert (not Timed_Out, "Declining a successor does not leak its slot");
         end loop;
         for B of Blocks loop
            Planner.Release (B);
         end loop;
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Inter_Block_Declined_Successor;

   procedure Test_Inter_Block_Retired_Cleanup_Error (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         Armed, Failed  : Boolean := False
         with Atomic;
         Finalizer_Task : Ada.Task_Identification.Task_Id;
         --  Written before Failed is set, so reading it after observing Failed is ordered by that atomic store.

         type Data is new Ada.Finalization.Controlled with record
            Value : Natural := 0;
         end record;
         overriding
         procedure Finalize (Object : in out Data);

         overriding
         procedure Finalize (Object : in out Data) is
            Value : constant Natural := Object.Value;
         begin
            Object.Value := 0;
            if Value /= 0 and then Armed then
               Finalizer_Task := Ada.Task_Identification.Current_Task;
               Failed := True;
               raise Constraint_Error with "Injected retired block data finalizer failure";
            end if;
         end Finalize;

         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Data,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 512,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Params              : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         Block, Homing, Last : Planner.Block_Handle;
         Timed_Out           : Boolean;
         Tail                : Position_Offset;

         procedure Release_Quietly (Handle : in out Planner.Block_Handle) is
         begin
            Planner.Release (Handle);
         exception
            when others =>
               null;
         end Release_Quietly;
      begin
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Value => 1));
         for I in 1 .. 2 loop
            Planner.Enqueue_Move ([X_Axis => Dimensionless (I) * 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
            Planner.Enqueue_Flush (0);
         end loop;
         Planner.Enqueue_Move ([X_Axis => 30.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Tail := Planner.Enqueue_Homing_Flush (1);
         T.Assert (Tail (X_Axis) > 0.0 * mm, "The following homing block reached its planning handshake");
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The first block can be borrowed");
         Planner.Prepare_Segment (Block, 2);
         T.Assert (Planner.Has_Next_Block (Block), "The prepared successor is accepted");
         Armed := True;
         Planner.Advance_Block (Block);
         Planner.Resolve_Homing_Position ([X_Axis => 30.0 * mm, others => 0.0 * mm]);
         Planner.Enqueue_Move ([X_Axis => 40.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (1);
         Planner.Dequeue (Homing, Timed_Out);
         T.Assert (not Timed_Out and then Planner.Is_Homing_Move (Homing), "The homing block is published");
         Planner.Dequeue (Last, Timed_Out);
         T.Assert (not Timed_Out, "Runner keeps planning while the retired slot is cleaned in the background");
         --  The background cleaner polls for retired slots. Keep the failure armed until it has finalized this one.
         select
            delay 5.0;
            T.Fail ("The background cleaner did not finalize the retired slot");
         then abort
            while not Failed loop
               delay 0.001;
            end loop;
         end select;
         declare
            use type Ada.Task_Identification.Task_Id;
         begin
            T.Assert
              (Finalizer_Task /= Planner.Runner'Identity,
               "Retired extra data is not finalized on Runner, which a waiting finalizer could block");
         end;
         Armed := False;
         begin
            Planner.Release (Block);
            T.Fail ("Release must report the deferred retired-slot cleanup failure");
         exception
            when Program_Error =>
               null;
         end;
         T.Assert (Planner.Is_Empty (Block), "Reporting a deferred failure still empties the handle");
         Planner.Release (Homing);
         Planner.Release (Last);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            Armed := False;
            Release_Quietly (Block);
            Release_Quietly (Homing);
            Release_Quietly (Last);
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Inter_Block_Retired_Cleanup_Error;

   procedure Test_Restart_Start_Position (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Params    : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         use type Planner.Corners_Index;
         Motor_Zero : constant Motor_Map := [others => [Motor => 0.0 / mm]];
         --  Stopped and Finish are 60 degrees apart on a 60 mm circle around Center, and so is the origin, on the
         --  far side. The counter-clockwise arc from Stopped to Finish stays in bounds. The same arc from the origin
         --  passes X = 120, outside the workspace.
         Arc_Y      : constant Length := 51.961_524_227_066_32 * mm;
         Stopped    : constant Position := [X_Axis => 90.0 * mm, Y_Axis => Arc_Y, others => 0.0 * mm];
         Finish     : constant Position := [X_Axis => 30.0 * mm, Y_Axis => Arc_Y, others => 0.0 * mm];
         Center     : constant Position := [X_Axis => 60.0 * mm, others => 0.0 * mm];
         Block      : Planner.Block_Handle;
         Timed_Out  : Boolean;
      begin
         --  Startup leaves the planner at the origin. Move away from it before restarting.
         Planner.Runner.Setup (Params, Motor_Zero);
         Planner.Enqueue_Move (Stopped, 100.0 * mm / s);
         Planner.Enqueue_Flush (1);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The move away from the origin is planned");
         T.Assert (Planner.Next_Block_Pos (Block) = Stopped, "The move away from the origin ends at Stopped");
         Planner.Release (Block);

         --  Cancellation resets the planner and restarts it where the machine stopped, with no motion in flight.
         Planner.Reset;
         Planner.Runner.Setup (Params, Motor_Zero, In_Start_Position => Stopped);

         --  A command that flushes without moving, such as M106, leaves the hardware at the block's end position.
         Planner.Enqueue_Flush (2);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The empty block after the restart is planned");
         T.Assert (Planner.Block_Start_Pos (Block) = Stopped, "The empty block starts where the machine stopped");
         T.Assert (Planner.Next_Block_Pos (Block) = Stopped, "The empty block leaves the machine where it stopped");
         Planner.Release (Block);

         --  The preprocessor checks an arc's bounds from where the previous command ended.
         begin
            Planner.Enqueue_Helix (Pos => Finish, Center => Center, Clockwise => False, Feedrate => 100.0 * mm / s);
         exception
            when Planner.Out_Of_Bounds_Error =>
               T.Fail ("The first arc after the restart is bounds checked from where the machine stopped");
               raise;
         end;
         Planner.Enqueue_Flush (3);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The arc after the restart is planned");
         T.Assert (Planner.Block_Start_Pos (Block) = Stopped, "The first move after the restart starts at Stopped");
         T.Assert (Planner.Corner_Count (Block) = 2, "The arc is the block's only segment");
         Planner.Prepare_Segment (Block, 2);
         T.Assert
           (abs (Planner.Segment_Pos_At_Time (Block, 2, 0.0 * s) - Stopped) < 1.0E-9 * mm,
            "The first move after the restart is planned from where the machine stopped");
         T.Assert (Planner.Next_Block_Pos (Block) = Finish, "The arc ends at its target");
         Planner.Release (Block);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            begin
               Planner.Release (Block);
            exception
               when others =>
                  null;
            end;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Restart_Start_Position;

   procedure Test_Helix_Endpoint_On_Center (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Block_Allows_Blended_Entry);
         Params     : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         use type Planner.Corners_Index;
         Motor_Zero : constant Motor_Map := [others => [Motor => 0.0 / mm]];
         --  The origin is within Helix_Radius_Tolerance of Center, so the first helix's radii agree although it
         --  finishes on its centre. The second helix starts on its centre.
         Center     : constant Position := [X_Axis => 5.0E-7 * mm, others => 0.0 * mm];
         Finish     : constant Position := [X_Axis => 1.0 * mm, others => 0.0 * mm];
         Block      : Planner.Block_Handle;
         Timed_Out  : Boolean;
      begin
         Planner.Runner.Setup (Params, Motor_Zero);
         Planner.Enqueue_Helix (Pos => Center, Center => Center, Clockwise => False, Feedrate => 100.0 * mm / s);
         Planner.Enqueue_Helix (Pos => Finish, Center => Center, Clockwise => True, Feedrate => 100.0 * mm / s);
         Planner.Enqueue_Flush (1);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "Helices with an endpoint on their centre are planned");
         T.Assert (Planner.Corner_Count (Block) = 3, "Each helix is one segment");
         T.Assert (Planner.Next_Block_Pos (Block) = Finish, "The helices end at the last target");
         for Corner in Planner.Finishing_Corners_Index range 2 .. 3 loop
            Planner.Prepare_Segment (Block, Corner);
            declare
               Total : constant Time := Planner.Segment_Time (Block, Corner);
            begin
               for Step in 0 .. 8 loop
                  T.Assert
                    (abs Planner.Segment_Pos_At_Time (Block, Corner, Total * (Dimensionless (Step) / 8.0)) (Y_Axis)
                     < 1.0E-12 * mm,
                     "Each helix with an endpoint on its centre runs as the line between its endpoints");
               end loop;
            end;
         end loop;
         Planner.Release (Block);
         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            begin
               Planner.Release (Block);
            exception
               when others =>
                  null;
            end;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Helix_Endpoint_On_Center;

   procedure Test_Estimation_Waits_For_Blend_Decisions (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      declare
         use type Ada.Task_Identification.Task_Id;

         function Allow_Entry (Data : Integer) return Boolean
         is (Data /= 2);

         type Task_IDs is array (1 .. 2) of Ada.Task_Identification.Task_Id;

         protected Task_Hooks is
            procedure Record_Task;
            function Count return Natural;
            function Distinct_From (Other : Ada.Task_Identification.Task_Id) return Boolean;
         private
            Calls : Natural := 0;
            IDs   : Task_IDs;
         end Task_Hooks;

         protected body Task_Hooks is
            procedure Record_Task is
            begin
               Calls := @ + 1;
               if Calls <= IDs'Last then
                  IDs (Calls) := Ada.Task_Identification.Current_Task;
               end if;
            end Record_Task;

            function Count return Natural
            is (Calls);

            function Distinct_From (Other : Ada.Task_Identification.Task_Id) return Boolean
            is (Calls = 2 and then IDs (1) /= IDs (2) and then IDs (1) /= Other and then IDs (2) /= Other);
         end Task_Hooks;

         procedure Record_Planner_Task is
         begin
            Task_Hooks.Record_Task;
         end Record_Planner_Task;

         type Motor_Name is (Motor);
         type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Limits is array (Motor_Name) of Dimensionless;
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Allow_Entry,
              Estimation_Mode                => True,
              Prepare_Planner_Task           => Record_Planner_Task);
         Params    : constant Kinematic_Parameters :=
           (Bounds                   =>
              (Kind                                  => Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
               Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
            Tangential_Velocity_Max  => 100.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
            others                   => <>);
         Block     : Planner.Block_Handle;
         Timed_Out : Boolean;

         type Producer_Action is (Blending_Successor, Declined_Successor, Reset_Planner);

         task Producer is
            entry Start (Action : Producer_Action; X : Length);
            entry Done;
         end Producer;

         task body Producer is
            Action : Producer_Action;
            X      : Length;
         begin
            loop
               select
                  accept Start (Action : Producer_Action; X : Length) do
                     Producer.Action := Action;
                     Producer.X := X;
                  end Start;
               or
                  terminate;
               end select;
               --  Let the consumer reach its tail decision first, so that only a wait there can take the blend.
               delay 0.05;
               case Action is
                  when Blending_Successor =>
                     Planner.Enqueue_Move ([X_Axis => X, others => 0.0 * mm], 10.0 * mm / s);
                     Planner.Enqueue_Flush (1);

                  when Declined_Successor =>
                     Planner.Enqueue_Move ([X_Axis => X, others => 0.0 * mm], 10.0 * mm / s);
                     Planner.Enqueue_Flush (2);

                  when Reset_Planner =>
                     Planner.Reset;
               end case;
               accept Done;
            end loop;
         end Producer;

         procedure Take is
         begin
            Planner.Dequeue (Block, Timed_Out);
            T.Assert (not Timed_Out and then not Planner.Is_Empty (Block), "The next block can be borrowed");
         end Take;

         procedure Prepare_All_Segments is
         begin
            select
               delay 5.0;
               T.Fail ("The tail decision must not wait forever");
            then abort
               for Corner in Planner.Finishing_Corners_Index'First .. Planner.Corner_Count (Block) loop
                  Planner.Prepare_Segment (Block, Corner);
               end loop;
            end select;
         end Prepare_All_Segments;

         procedure Wait_For_Task_Hooks is
         begin
            select
               delay 5.0;
               T.Fail ("Runner and the retired-block cleaner must both call the task hook");
            then abort
               while Task_Hooks.Count < 2 loop
                  delay 0.001;
               end loop;
            end select;
         end Wait_For_Task_Hooks;
      begin
         Wait_For_Task_Hooks;
         T.Assert
           (Task_Hooks.Distinct_From (Ada.Task_Identification.Current_Task),
            "The task hook runs once on each planner task's own thread");

         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);

         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Take;
         Producer.Start (Blending_Successor, 20.0 * mm);
         Prepare_All_Segments;
         T.Assert (Planner.Has_Next_Block (Block), "The tail waits for a successor planned later and takes its blend");
         Producer.Done;
         Planner.Advance_Block (Block);
         Prepare_All_Segments;
         T.Assert (not Planner.Has_Next_Block (Block), "A stopped end is decided without waiting");
         Planner.Release (Block);

         Planner.Enqueue_Move ([X_Axis => 30.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Take;
         Producer.Start (Declined_Successor, 40.0 * mm);
         Prepare_All_Segments;
         T.Assert (not Planner.Has_Next_Block (Block), "A declined blend ends the wait without a successor");
         Producer.Done;
         Planner.Release (Block);
         Take;
         T.Assert
           (Planner.Block_Start_Pos (Block) = Position'[X_Axis => 30.0 * mm, others => 0.0 * mm],
            "The declined successor starts at the stopped end");
         Planner.Release (Block);

         Planner.Enqueue_Move ([X_Axis => 50.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Take;
         Producer.Start (Reset_Planner, 0.0 * mm);
         Prepare_All_Segments;
         T.Assert (not Planner.Has_Next_Block (Block), "Reset ends the wait without a successor");
         Producer.Done;
         Planner.Release (Block);

         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Take;
         Planner.Reset;
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Prepare_All_Segments;
         T.Assert
           (not Planner.Has_Next_Block (Block), "A block borrowed before Reset does not wait once planning restarts");
         Planner.Release (Block);

         --  Nothing can blend into a dwell, so the tail is decided before any successor is queued.
         Planner.Enqueue_Move ([X_Axis => 20.0 * mm, others => 0.0 * mm], 10.0 * mm / s, Dwell_After => 0.1 * s);
         Planner.Enqueue_Flush (0);
         Take;
         Prepare_All_Segments;
         T.Assert (not Planner.Has_Next_Block (Block), "A block that ends with a dwell does not wait for a successor");
         Planner.Release (Block);

         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            abort Producer;
            begin
               Planner.Release (Block);
            exception
               when others =>
                  null;
            end;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;
   end Test_Estimation_Waits_For_Blend_Decisions;

   procedure Test_Planning_Failure_Handling (T : in out Trendy_Test.Operation'Class) is
      function Allow_Entry (Data : Integer) return Boolean is
      begin
         if Data = 3 then
            raise Constraint_Error with "Injected planning failure";
         end if;
         return True;
      end Allow_Entry;

      type Motor_Name is (Motor);
      type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
      type Motor_Limits is array (Motor_Name) of Dimensionless;

      Params : constant Kinematic_Parameters :=
        (Bounds                   =>
           (Kind                                  => Rectangular_Workspace,
            Lower_X | Lower_Y | Lower_Z | Lower_E => -100.0 * mm,
            Upper_X | Upper_Y | Upper_Z | Upper_E => 100.0 * mm),
         Tangential_Velocity_Max  => 100.0 * mm / s,
         Axial_Velocity_Maxes     => [others => 100.0 * mm / s],
         Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
         Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
         Axial_Snap_Maxes         => [others => 100_000.0 * mm / s**4],
         Axial_Crackle_Maxes      => [others => 1_000_000.0 * mm / s**5],
         others                   => <>);
   begin
      T.Register;

      declare
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Allow_Entry,
              Estimation_Mode                => True);
         Block     : Planner.Block_Handle;
         Timed_Out : Boolean;
         Raised    : Natural := 0;
      begin
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Planner.Enqueue_Move ([X_Axis => 20.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (3);

         Planner.Dequeue (Block, Timed_Out);
         T.Assert (not Timed_Out, "The block planned before the failure can be borrowed");
         select
            delay 5.0;
            T.Fail ("A failed successor must end the tail wait");
         then abort
            Planner.Prepare_Segment (Block, 2);
         end select;
         T.Assert (not Planner.Has_Next_Block (Block), "The block before a failed successor stops at its end");
         --  Runner failed while it had this slot pinned for the blend, so release depends on the failure unpinning it.
         Planner.Release (Block);

         for Attempt in 1 .. 2 loop
            begin
               Planner.Dequeue (Block, Timed_Out);
               T.Fail ("Dequeue must report the planning failure");
            exception
               when E : Planner.Planning_Failed_Error =>
                  T.Assert
                    (Ada.Exceptions.Exception_Message (E) = "CONSTRAINT_ERROR: Injected planning failure",
                     "The failure names the original exception and its message");
                  Raised := @ + 1;
            end;
         end loop;
         T.Assert (Raised = 2, "Every dequeue reports the failure until Reset");

         Planner.Reset;
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Move ([X_Axis => 5.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (1);
         Planner.Dequeue (Block, Timed_Out);
         T.Assert
           (not Timed_Out and then not Planner.Is_Empty (Block),
            "Runner survives the failure and plans again after Reset");
         T.Assert
           (Planner.Block_Start_Pos (Block) = Position'[others => 0.0 * mm],
            "Planning restarts from the new Setup position");
         Planner.Release (Block);

         Planner.Reset;
         abort Planner.Runner;
      exception
         when others =>
            begin
               Planner.Release (Block);
            exception
               when others =>
                  null;
            end;
            select
               delay 2.0;
            then abort
               Planner.Reset;
            end select;
            abort Planner.Runner;
            raise;
      end;

      declare
         package Planner is new
           Motion_Planner.Planner
             (Motor_Name,
              Motor_Map,
              Motor_Limits,
              [others => 1.0],
              Integer,
              0,
              Integer,
              0.005 * s,
              1.0 * s,
              0.001 * s,
              Max_Corners                    => 4,
              Max_Corners_Extra_Data_Count   => 2,
              Max_Corners_Extra_Data_Storage => 128,
              Input_Queue_Length             => 16,
              Allow_Blended_Entry            => Allow_Entry);
         Block      : Planner.Block_Handle;
         Timed_Out  : Boolean;
         Terminated : Boolean := False;
      begin
         Planner.Runner.Setup (Params, [others => [Motor => 0.0 / mm]]);
         Planner.Enqueue_Move ([X_Axis => 10.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (0);
         Planner.Enqueue_Move ([X_Axis => 20.0 * mm, others => 0.0 * mm], 10.0 * mm / s);
         Planner.Enqueue_Flush (3);
         select
            delay 5.0;
            T.Fail ("Runner must terminate on a planning failure outside Estimation_Mode");
         then abort
            while not Planner.Runner'Terminated loop
               delay 0.001;
            end loop;
         end select;
         begin
            loop
               Planner.Dequeue (Block, Timed_Out);
               Planner.Release (Block);
            end loop;
         exception
            when Tasking_Error =>
               Terminated := True;
         end;
         T.Assert (Terminated, "Outside Estimation_Mode a planning failure still terminates Runner");
      exception
         when others =>
            abort Planner.Runner;
            raise;
      end;
   end Test_Planning_Failure_Handling;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Restart_Start_Position'Access,
        Test_Helix_Endpoint_On_Center'Access,
        Test_Inter_Block_Streaming'Access,
        Test_Inter_Block_Missed_Deadline'Access,
        Test_Inter_Block_Chain_Lifetime'Access,
        Test_Inter_Block_Declined_Successor'Access,
        Test_Inter_Block_Retired_Cleanup_Error'Access,
        Test_Block_Ring_Cleanup'Access,
        Test_Block_Ring_Cleanup_Exceptions'Access,
        Test_Block_Ring_Lifetime'Access,
        Test_Block_Ring_Reset_During_Dequeue'Access,
        Test_Block_Ring_Termination'Access,
        Test_Discarded_Input_Releases_Blocked_Enqueue'Access,
        Test_Input_Space_Waits_For_Extra_Data_Storage'Access,
        Test_Estimation_Waits_For_Blend_Decisions'Access,
        Test_Planning_Failure_Handling'Access]);

end Prunt.Motion_Planner.Block_Ring_Test;
