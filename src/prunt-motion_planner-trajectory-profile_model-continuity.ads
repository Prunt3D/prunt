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

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

--  How fast the exact ramp can change: what a small error of the time costs each quantity.
--
--  The functions of Prunt.Motion_Planner.Trajectory.Profiles which evaluate a ramp at a time find the stage of the
--  time by comparing it with rounded sums of phase times, and evaluate the polynomial of that stage at a rounded
--  offset. So what they evaluate is the exact ramp at a time which is slightly off, and near a boundary it is the
--  polynomial of a neighbouring stage, a little outside that stage. This unit bounds what that changes:
--
--    - between any two instants of a ramp, each quantity changes by at most the time between them times the
--      largest magnitude of the quantity which it is the integral of (Lemma_Lipschitz);
--    - the polynomial of a stage continued beyond the stage changes by at most the time times a coarser bound,
--      in terms of the crackle and of a time which is at least the duration of the ramp (Lemma_Extension);
--    - the state at a time does not depend on which of two stages a boundary is counted to (Lemma_State_At),
--      so State_At, which picks one, is the state of the ramp as a function of the time alone.

package Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   function Time_Of (R : Ramp; Stage : Stage_Index; DT : Real) return Real
   is (Boundary_Time (R, Stage) + DT);
   --  The time, from the start of the ramp, of the instant DT into a stage.

   function Speed_Bound (R : Ramp) return Real
   is (abs R.Vs + abs Velocity_Gain (R));
   --  No instant of the ramp is faster: the velocity is between its starting and final values.

   ------------------------------------------------------------------------------------------------------------------
   --  The state as a function of the time
   ------------------------------------------------------------------------------------------------------------------

   function Stage_Of (R : Ramp; T : Real) return Stage_Index
   is (if T < Boundary_Time (R, 2)
       then 1
       elsif T < Boundary_Time (R, 3)
       then 2
       elsif T < Boundary_Time (R, 4)
       then 3
       elsif T < Boundary_Time (R, 5)
       then 4
       elsif T < Boundary_Time (R, 6)
       then 5
       elsif T < Boundary_Time (R, 7)
       then 6
       elsif T < Boundary_Time (R, 8)
       then 7
       elsif T < Boundary_Time (R, 9)
       then 8
       elsif T < Boundary_Time (R, 10)
       then 9
       elsif T < Boundary_Time (R, 11)
       then 10
       elsif T < Boundary_Time (R, 12)
       then 11
       elsif T < Boundary_Time (R, 13)
       then 12
       elsif T < Boundary_Time (R, 14)
       then 13
       elsif T < Boundary_Time (R, 15)
       then 14
       else 15);
   --  The first stage which a time is before the end of, and the last stage for a time at the end of the ramp or
   --  later.

   function Offset_Of (R : Ramp; T : Real) return Real
   is (T - Boundary_Time (R, Stage_Of (R, T)));

   function State_At (R : Ramp; T : Real) return State
   is (State_In (R, Stage_Of (R, T), Offset_Of (R, T)));
   --  The state of the ramp at the time T from its start.

   procedure Lemma_Next_Boundary (R : Ramp; Stage : Stage_Index)
   with Post => Boundary_Time (R, Stage + 1) = Boundary_Time (R, Stage) + Stage_Time (R, Stage);
   --  A stage ends where the next begins.

   procedure Lemma_Boundary_Range (R : Ramp; Boundary : Boundary_Index)
   with
     Pre  => Is_Ramp (R),
     Post => Boundary_Time (R, Boundary) >= 0.0 and then Boundary_Time (R, Boundary) <= Total_Time (R);
   --  Every boundary is within the ramp.

   procedure Lemma_Time_In_Ramp (R : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  => Is_Ramp (R) and then In_Stage (R, Stage, DT),
     Post =>
       Time_Of (R, Stage, DT) >= 0.0
       and then Time_Of (R, Stage, DT) >= Boundary_Time (R, Stage)
       and then Time_Of (R, Stage, DT) <= Boundary_Time (R, Stage + 1)
       and then Time_Of (R, Stage, DT) <= Total_Time (R);

   procedure Lemma_Stage_Of (R : Ramp; T : Real)
   with
     Pre  => Is_Ramp (R) and then T >= 0.0 and then T <= Total_Time (R),
     Post =>
       In_Stage (R, Stage_Of (R, T), Offset_Of (R, T)) and then Time_Of (R, Stage_Of (R, T), Offset_Of (R, T)) = T;
   --  A time within the ramp is within the stage which Stage_Of gives it.

   ------------------------------------------------------------------------------------------------------------------
   --  Between two instants of a ramp
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Lipschitz (R : Ramp; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Ramp (R) and then In_Stage (R, Stage_1, DT_1) and then In_Stage (R, Stage_2, DT_2),
     Post =>
       abs (State_In (R, Stage_2, DT_2).Snap - State_In (R, Stage_1, DT_1).Snap)
       <= abs R.C * abs (Time_Of (R, Stage_2, DT_2) - Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Jerk - State_In (R, Stage_1, DT_1).Jerk)
         <= abs Peak_Snap (R) * abs (Time_Of (R, Stage_2, DT_2) - Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Accel - State_In (R, Stage_1, DT_1).Accel)
         <= abs Peak_Jerk (R) * abs (Time_Of (R, Stage_2, DT_2) - Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Vel - State_In (R, Stage_1, DT_1).Vel)
         <= abs Peak_Accel (R) * abs (Time_Of (R, Stage_2, DT_2) - Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Dist - State_In (R, Stage_1, DT_1).Dist)
         <= Speed_Bound (R) * abs (Time_Of (R, Stage_2, DT_2) - Time_Of (R, Stage_1, DT_1));
   --  Between any two instants of a ramp, in the same stage or not, snap changes by at most the crackle times the
   --  time between them, jerk by at most the peak of snap times it, acceleration by at most the peak of jerk times
   --  it, velocity by at most the peak of acceleration times it, and distance by at most the highest speed times
   --  it.

   procedure Lemma_State_At (R : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  => Is_Ramp (R) and then In_Stage (R, Stage, DT),
     Post =>
       State_In (R, Stage, DT).Snap = State_At (R, Time_Of (R, Stage, DT)).Snap
       and then State_In (R, Stage, DT).Jerk = State_At (R, Time_Of (R, Stage, DT)).Jerk
       and then State_In (R, Stage, DT).Accel = State_At (R, Time_Of (R, Stage, DT)).Accel
       and then State_In (R, Stage, DT).Vel = State_At (R, Time_Of (R, Stage, DT)).Vel
       and then State_In (R, Stage, DT).Dist = State_At (R, Time_Of (R, Stage, DT)).Dist;
   --  The state at an instant of a stage is the state at its time: where two stages meet, or a stage takes no
   --  time, the stages which a time can be counted to agree.

   ------------------------------------------------------------------------------------------------------------------
   --  Coarse bounds, in terms of the crackle and the duration
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Peaks (R : Ramp)
   with
     Pre  => Is_Ramp (R),
     Post =>
       Total_Time (R) >= 0.0
       and then abs Peak_Snap (R) <= abs R.C * Total_Time (R)
       and then abs Peak_Jerk (R) <= abs R.C * (Total_Time (R) * Total_Time (R))
       and then abs Peak_Accel (R) <= abs R.C * (Total_Time (R) * Total_Time (R) * Total_Time (R))
       and then abs Velocity_Gain (R) <= abs R.C * (Total_Time (R) * Total_Time (R) * Total_Time (R) * Total_Time (R));
   --  The peaks of a ramp and its change of speed are products of the crackle and of sums of phase times, none
   --  of which is longer than the ramp.

   procedure Lemma_Coarse (R : Ramp; Stage : Stage_Index; DT, W : Real)
   with
     Pre  => Is_Ramp (R) and then DT >= 0.0 and then DT <= W and then Total_Time (R) <= W,
     Post =>
       abs State_In (R, Stage, DT).Snap <= 2.0 * (abs R.C * W)
       and then abs State_In (R, Stage, DT).Jerk <= 3.0 * (abs R.C * (W * W))
       and then abs State_In (R, Stage, DT).Accel <= 3.0 * (abs R.C * (W * W * W))
       and then abs (State_In (R, Stage, DT).Vel - R.Vs) <= 3.0 * (abs R.C * (W * W * W * W));
   --  The polynomials of a stage, at a time DT which need not be within the stage but is at most W, a time which
   --  is at least the duration of the ramp.

   procedure Lemma_Extension (R : Ramp; Stage : Stage_Index; DT_1, DT_2, W : Real)
   with
     Pre  => Is_Ramp (R) and then DT_1 >= 0.0 and then DT_1 <= DT_2 and then DT_2 <= W and then Total_Time (R) <= W,
     Post =>
       abs (State_In (R, Stage, DT_2).Snap - State_In (R, Stage, DT_1).Snap) <= abs R.C * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Jerk - State_In (R, Stage, DT_1).Jerk) <= 2.0 * (abs R.C * W) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel)
         <= 3.0 * (abs R.C * (W * W)) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel)
         <= 3.0 * (abs R.C * (W * W * W)) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist)
         <= (abs R.Vs + 3.0 * (abs R.C * (W * W * W * W))) * (DT_2 - DT_1);
   --  The polynomials of a stage between two times which need not be within the stage: each changes by at most
   --  the time between them times the coarse bound of the one before it.

end Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
