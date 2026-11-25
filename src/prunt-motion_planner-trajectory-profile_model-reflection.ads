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

--  Two symmetries of the exact ramp, which Distance_At_Time of Prunt.Motion_Planner.Trajectory.Profiles relies on.
--
--  A ramp from a starting velocity is the ramp from rest with travel at that velocity added, and a ramp of the
--  opposite crackle is the opposite of the ramp from rest: Distance_At_Time evaluates the ramp which speeds up
--  from rest and adds or subtracts it itself (Lemma_From_Rest).
--
--  A ramp is the same backwards: the stage K as far from the end as stage 16 - K is from the start has the same
--  length and the opposite crackle, so that at two instants as far from the two ends of the ramp snap and
--  acceleration are the same, jerk is opposite, the two velocities add up to the sum of the starting and the
--  final velocity, and the distance which is left after the later instant is travel at that sum for the time of
--  the earlier, less the distance by the earlier (Lemma_Reflected). Distance_At_Time evaluates a ramp which slows
--  down from its end with this.

package Prunt.Motion_Planner.Trajectory.Profile_Model.Reflection
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   function Is_From_Rest (R, Rest : Ramp; Sign : Real) return Boolean
   is (Rest.T1 = R.T1
       and then Rest.T2 = R.T2
       and then Rest.T3 = R.T3
       and then Rest.T4 = R.T4
       and then Rest.Vs = 0.0
       and then (Sign = 1.0 or else Sign = 0.0 - 1.0)
       and then R.C = Sign * Rest.C);
   --  Rest is the ramp from rest with the phase times of R and its crackle, or the opposite crackle if Sign is
   --  minus one.

   procedure Lemma_From_Rest (R, Rest : Ramp; Sign : Real; Stage : Stage_Index; DT : Real)
   with
     Pre  => Is_From_Rest (R, Rest, Sign),
     Post =>
       Stage_Time (Rest, Stage) = Stage_Time (R, Stage)
       and then Boundary_Time (Rest, Stage) = Boundary_Time (R, Stage)
       and then Total_Time (Rest) = Total_Time (R)
       and then Velocity_Gain (R) = Sign * Velocity_Gain (Rest)
       and then State_In (R, Stage, DT).Snap = Sign * State_In (Rest, Stage, DT).Snap
       and then State_In (R, Stage, DT).Jerk = Sign * State_In (Rest, Stage, DT).Jerk
       and then State_In (R, Stage, DT).Accel = Sign * State_In (Rest, Stage, DT).Accel
       and then State_In (R, Stage, DT).Vel = R.Vs + Sign * State_In (Rest, Stage, DT).Vel
       and then
         State_In (R, Stage, DT).Dist
         = R.Vs * (Boundary_Time (R, Stage) + DT) + Sign * State_In (Rest, Stage, DT).Dist;
   --  The starting velocity adds itself to the velocity and travel at itself to the distance, and nothing else;
   --  and the opposite crackle makes the opposite of everything which the ramp from rest does.

   function Mirror (Stage : Stage_Index) return Stage_Index
   is (16 - Stage);
   --  The stage as far from the end of a ramp as Stage is from its start.

   function Speed_Sum (R : Ramp) return Real
   is (2.0 * R.Vs + Velocity_Gain (R));
   --  The starting velocity and the final velocity of a ramp, added.

   procedure Lemma_Reflected (R : Ramp; Stage : Stage_Index; DT : Real)
   with
     Post =>
       Stage_Time (R, Mirror (Stage)) = Stage_Time (R, Stage)
       and then
         Boundary_Time (R, Mirror (Stage)) + (Stage_Time (R, Stage) - DT)
         = Total_Time (R) - (Boundary_Time (R, Stage) + DT)
       and then State_In (R, Mirror (Stage), Stage_Time (R, Stage) - DT).Snap = State_In (R, Stage, DT).Snap
       and then State_In (R, Mirror (Stage), Stage_Time (R, Stage) - DT).Jerk = 0.0 - State_In (R, Stage, DT).Jerk
       and then State_In (R, Mirror (Stage), Stage_Time (R, Stage) - DT).Accel = State_In (R, Stage, DT).Accel
       and then
         State_In (R, Mirror (Stage), Stage_Time (R, Stage) - DT).Vel = Speed_Sum (R) - State_In (R, Stage, DT).Vel
       and then
         State_In (R, Mirror (Stage), Stage_Time (R, Stage) - DT).Dist
         = State_In (R, Stage, DT).Dist + Travel (R) - Speed_Sum (R) * (Boundary_Time (R, Stage) + DT);
   --  The instant as long before the end of a ramp as the time DT into Stage is after its start is the time which
   --  is left of Stage into the mirrored stage, and the state there is the state here reflected. Neither time
   --  need be within its stage.

end Prunt.Motion_Planner.Trajectory.Profile_Model.Reflection;
