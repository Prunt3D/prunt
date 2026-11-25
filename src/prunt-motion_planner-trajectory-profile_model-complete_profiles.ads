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
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile. The
--  ghost code among them computes with exact rationals and would be far too slow to run.

--  A complete feedrate profile as exact mathematics: a ramp which speeds up, a coast at the speed which that ramp
--  ends at, and a ramp which slows down from there, for specification and proof only.
--
--  An instant of a profile is in one of its three parts. In a ramp it is a time into a stage, as for a ramp alone,
--  and in the coast it is a time into the coast. The quantities at an instant are those of the ramp it is in, and
--  in the coast snap, jerk and acceleration are zero and the velocity is the one which the first ramp ends at. A
--  ramp starts and ends with no snap, jerk or acceleration, so the parts join without a step, and Lemma_Lipschitz
--  bounds how far each quantity moves between any two instants of a profile, in the same part or not.

with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;

package Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   type Complete_Profile is record
      Accel : Ramp;
      --  The ramp which the profile starts with.
      Coast : Real;
      --  The time for which it then keeps its speed.
      Decel : Ramp;
      --  The ramp which it ends with.
   end record;

   function Is_Profile (P : Complete_Profile) return Boolean
   is (Is_Ramp (P.Accel)
       and then Is_Ramp (P.Decel)
       and then P.Coast >= 0.0
       and then P.Decel.C = 0.0 - P.Accel.C
       and then P.Decel.Vs = P.Accel.Vs + Velocity_Gain (P.Accel));
   --  The times are not negative, the second ramp has the opposite crackle, and it starts at the speed which the
   --  first ramp ends at.

   type Profile_Part is (Speeding_Up, Coasting, Slowing_Down);

   function In_Part (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Boolean
   is (case Part is
         when Speeding_Up  => In_Stage (P.Accel, Stage, DT),
         when Coasting     => DT >= 0.0 and then DT <= P.Coast,
         when Slowing_Down => In_Stage (P.Decel, Stage, DT));
   --  DT is a time into Stage of the ramp of Part, or a time into the coast, for which Stage means nothing.

   function Time_Of (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => Continuity.Time_Of (P.Accel, Stage, DT),
         when Coasting     => Total_Time (P.Accel) + DT,
         when Slowing_Down => Total_Time (P.Accel) + P.Coast + Continuity.Time_Of (P.Decel, Stage, DT));
   --  The time of that instant from the start of the profile.

   function Whole_Time (P : Complete_Profile) return Real
   is (Total_Time (P.Accel) + P.Coast + Total_Time (P.Decel));

   function Snap_In (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => State_In (P.Accel, Stage, DT).Snap,
         when Coasting     => 0.0,
         when Slowing_Down => State_In (P.Decel, Stage, DT).Snap);

   function Jerk_In (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => State_In (P.Accel, Stage, DT).Jerk,
         when Coasting     => 0.0,
         when Slowing_Down => State_In (P.Decel, Stage, DT).Jerk);

   function Acceleration_In (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => State_In (P.Accel, Stage, DT).Accel,
         when Coasting     => 0.0,
         when Slowing_Down => State_In (P.Decel, Stage, DT).Accel);

   function Velocity_In (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => State_In (P.Accel, Stage, DT).Vel,
         when Coasting     => P.Decel.Vs,
         when Slowing_Down => State_In (P.Decel, Stage, DT).Vel);
   --  Snap, jerk, acceleration and velocity at an instant of the profile.

   function Distance_In (P : Complete_Profile; Part : Profile_Part; Stage : Stage_Index; DT : Real) return Real
   is (case Part is
         when Speeding_Up  => State_In (P.Accel, Stage, DT).Dist,
         when Coasting     => Travel (P.Accel) + P.Decel.Vs * DT,
         when Slowing_Down => Travel (P.Accel) + P.Decel.Vs * P.Coast + State_In (P.Decel, Stage, DT).Dist);
   --  The distance from the start of the profile at an instant: that of the first ramp, the whole of it and the
   --  coast so far, or the whole of both and that of the second ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  The instant of a time
   ------------------------------------------------------------------------------------------------------------------

   function Part_Of (P : Complete_Profile; T : Real) return Profile_Part
   is (if T <= Total_Time (P.Accel)
       then Speeding_Up
       elsif T <= Total_Time (P.Accel) + P.Coast
       then Coasting
       else Slowing_Down);

   function Stage_Of (P : Complete_Profile; T : Real) return Stage_Index
   is (case Part_Of (P, T) is
         when Speeding_Up  => Continuity.Stage_Of (P.Accel, T),
         when Coasting     => 1,
         when Slowing_Down => Continuity.Stage_Of (P.Decel, T - Total_Time (P.Accel) - P.Coast));

   function Offset_Of (P : Complete_Profile; T : Real) return Real
   is (case Part_Of (P, T) is
         when Speeding_Up  => Continuity.Offset_Of (P.Accel, T),
         when Coasting     => T - Total_Time (P.Accel),
         when Slowing_Down => Continuity.Offset_Of (P.Decel, T - Total_Time (P.Accel) - P.Coast));
   --  An instant of the profile at the time T: where two parts meet, the earlier of them.

   procedure Lemma_Whole_Time (P : Complete_Profile)
   with
     Pre  => Is_Profile (P),
     Post =>
       Total_Time (P.Accel) >= 0.0
       and then Total_Time (P.Decel) >= 0.0
       and then Total_Time (P.Accel) <= Whole_Time (P)
       and then Total_Time (P.Decel) <= Whole_Time (P)
       and then Whole_Time (P) >= 0.0;

   procedure Lemma_Part_Of (P : Complete_Profile; T : Real)
   with
     Pre  => Is_Profile (P) and then T >= 0.0 and then T <= Whole_Time (P),
     Post =>
       In_Part (P, Part_Of (P, T), Stage_Of (P, T), Offset_Of (P, T))
       and then Time_Of (P, Part_Of (P, T), Stage_Of (P, T), Offset_Of (P, T)) = T;
   --  Every time of a profile is the time of an instant of it.

   ------------------------------------------------------------------------------------------------------------------
   --  Between two instants of a profile
   ------------------------------------------------------------------------------------------------------------------

   function Snap_Rate (P : Complete_Profile) return Real
   is (abs P.Accel.C);

   function Jerk_Rate (P : Complete_Profile) return Real
   is (abs P.Accel.C * Whole_Time (P));

   function Acceleration_Rate (P : Complete_Profile) return Real
   is (abs P.Accel.C * (Whole_Time (P) * Whole_Time (P)));

   function Velocity_Rate (P : Complete_Profile) return Real
   is (abs P.Accel.C * (Whole_Time (P) * Whole_Time (P) * Whole_Time (P)));
   --  No quantity of the profile changes faster than this: the crackle, and the crackle times powers of the
   --  duration of the whole profile, which bound the peaks of snap, jerk and acceleration of either ramp.

   procedure Lemma_Rates (P : Complete_Profile)
   with
     Pre  => Is_Profile (P),
     Post =>
       Snap_Rate (P) >= 0.0
       and then Jerk_Rate (P) >= 0.0
       and then Acceleration_Rate (P) >= 0.0
       and then Velocity_Rate (P) >= 0.0;

   procedure Lemma_Lipschitz
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   with
     Pre  => Is_Profile (P) and then In_Part (P, Part_1, Stage_1, DT_1) and then In_Part (P, Part_2, Stage_2, DT_2),
     Post =>
       abs (Snap_In (P, Part_2, Stage_2, DT_2) - Snap_In (P, Part_1, Stage_1, DT_1))
       <= Snap_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Jerk_In (P, Part_2, Stage_2, DT_2) - Jerk_In (P, Part_1, Stage_1, DT_1))
         <= Jerk_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Acceleration_In (P, Part_2, Stage_2, DT_2) - Acceleration_In (P, Part_1, Stage_1, DT_1))
         <= Acceleration_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Velocity_In (P, Part_2, Stage_2, DT_2) - Velocity_In (P, Part_1, Stage_1, DT_1))
         <= Velocity_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1));
   --  Between any two instants of a profile, in the same part or not, each quantity changes by at most its rate
   --  times the time between them.

   function Distance_Rate (P : Complete_Profile) return Real
   is (abs P.Accel.Vs + 2.0 * (abs P.Accel.C * (Whole_Time (P) * Whole_Time (P) * Whole_Time (P) * Whole_Time (P))));
   --  No instant of the profile is faster than this: the starting speed, and twice the crackle times the fourth
   --  power of the duration, which bounds the change of speed of either ramp.

   procedure Lemma_Distance_Lipschitz
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   with
     Pre  => Is_Profile (P) and then In_Part (P, Part_1, Stage_1, DT_1) and then In_Part (P, Part_2, Stage_2, DT_2),
     Post =>
       Distance_Rate (P) >= 0.0
       and then
         abs (Distance_In (P, Part_2, Stage_2, DT_2) - Distance_In (P, Part_1, Stage_1, DT_1))
         <= Distance_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1));
   --  Between any two instants of a profile the distance changes by at most that speed times the time between
   --  them.

   ------------------------------------------------------------------------------------------------------------------
   --  Ramps which differ in their starting speed alone
   ------------------------------------------------------------------------------------------------------------------

   function Same_But_Speed (R1, R2 : Ramp) return Boolean
   is (R1.T1 = R2.T1 and then R1.T2 = R2.T2 and then R1.T3 = R2.T3 and then R1.T4 = R2.T4 and then R1.C = R2.C);

   procedure Lemma_Same_Stages (R1, R2 : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  => Same_But_Speed (R1, R2),
     Post =>
       In_Stage (R1, Stage, DT) = In_Stage (R2, Stage, DT)
       and then Boundary_Time (R1, Stage) = Boundary_Time (R2, Stage)
       and then Total_Time (R1) = Total_Time (R2)
       and then Is_Ramp (R1) = Is_Ramp (R2)
       and then Velocity_Gain (R1) = Velocity_Gain (R2);
   --  They have the same stages.

   procedure Lemma_Same_Instant (R1, R2 : Ramp; T : Real)
   with
     Pre  => Same_But_Speed (R1, R2),
     Post =>
       Continuity.Stage_Of (R1, T) = Continuity.Stage_Of (R2, T)
       and then Continuity.Offset_Of (R1, T) = Continuity.Offset_Of (R2, T);
   --  And a time is in the same stage of either, at the same time into it.

   procedure Lemma_Speed_Offset (R1, R2 : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  => Same_But_Speed (R1, R2),
     Post =>
       State_In (R1, Stage, DT).Snap = State_In (R2, Stage, DT).Snap
       and then State_In (R1, Stage, DT).Jerk = State_In (R2, Stage, DT).Jerk
       and then State_In (R1, Stage, DT).Accel = State_In (R2, Stage, DT).Accel
       and then State_In (R1, Stage, DT).Vel - State_In (R2, Stage, DT).Vel = R1.Vs - R2.Vs;
   --  They have the same snap, jerk and acceleration at every instant, and their velocities differ by what their
   --  starting speeds do.

   procedure Lemma_Distance_Offset (R1, R2 : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  => Same_But_Speed (R1, R2),
     Post =>
       State_In (R1, Stage, DT).Dist - State_In (R2, Stage, DT).Dist
       = (R1.Vs - R2.Vs) * Continuity.Time_Of (R1, Stage, DT);
   --  Their distances differ by the difference of their starting speeds times the time.

end Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles;
