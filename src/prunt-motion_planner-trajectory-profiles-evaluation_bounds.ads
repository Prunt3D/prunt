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

--  How far Snap_At_Time, Jerk_At_Time, Acceleration_At_Time and Velocity_At_Time of a ramp are from the exact ramp.
--
--  Each of those functions finds the stage of its time by comparing it with rounded sums of phase times, and
--  evaluates the polynomial of that stage at a rounded time into it. The lemmas below bound the difference
--  between what such a function returns and the quantity of the exact ramp of Trajectory.Profile_Model at the
--  time which its argument denotes, for a ramp within Rounding_Is_Bounded and every time which the function takes.
--
--  The exact ramp is named by a stage and a time into it, so a lemma takes any stage and time into it which make
--  up the time. Where two stages meet either of them does, and the lemma holds for both. A time may be as late as
--  the duration as Total_Time rounds it, which can be later than the end of the exact ramp: such a time stands for
--  the end of the ramp.
--
--  The bounds are relative to the crackle times a power of the duration of the whole ramp, and for the velocity
--  to the starting speed besides, not to the quantity itself or to its peak. That is what the functions achieve:
--  the time into the stage is known to a few units in the last place of the duration, and in that time snap
--  changes by as much as the crackle times it. A bound relative to the peaks would be false for a ramp whose
--  first phase is short beside the whole.
--
--  Trajectory.Stage_Rounding and its children follow the rounding of the functions, operation by operation,
--  and Trajectory.Profile_Model.Continuity bounds what the error of the time costs.

with Prunt.Motion_Planner.Reals;                    use Prunt.Motion_Planner.Reals;
with Prunt.Motion_Planner.Trajectory.Profile_Model; use Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;

package Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   Snap_Slack         : constant := Stage_Rounding.Snap_Slack;
   Jerk_Slack         : constant := Stage_Rounding.Jerk_Slack;
   Acceleration_Slack : constant := Stage_Rounding.Acceleration_Slack;
   Velocity_Slack     : constant := Stage_Rounding.Velocity_Slack;
   --  How far each quantity as evaluated is from the exact one, as a part of the size of its terms: 2**-40,
   --  2**-39, 2**-38 and 2**-36.

   Snap_Residue         : constant := Stage_Rounding.Snap_Residue;
   Jerk_Residue         : constant := Stage_Rounding.Jerk_Residue;
   Acceleration_Residue : constant := Stage_Rounding.Acceleration_Residue;
   Velocity_Residue     : constant := Stage_Rounding.Velocity_Residue;
   --  How far it is beyond that, in the units of the quantity, where a product underflows: 2**-900, 2**-840,
   --  2**-730 and 2**-630.

   function Exact_Duration (Profile : Feedrate_Profile_Times) return Real
   is (8.0 * R (Profile (1)) + 4.0 * R (Profile (2)) + 2.0 * R (Profile (3)) + R (Profile (4)));
   --  The duration of the exact ramp of Profile.

   function Exact_Time (Profile : Feedrate_Profile_Times; T : Time) return Real
   is (if R (T) <= Exact_Duration (Profile) then R (T) else Exact_Duration (Profile));
   --  The time which T denotes, or the end of the exact ramp for a later time.

   function Is_Instant
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real) return Boolean
   is (In_Stage (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT)
       and then Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage) + DT = Exact_Time (Profile, T));
   --  The time DT into Stage is the time T of the exact ramp.

   function Can_Evaluate
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (Rounding_Is_Bounded (Profile, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Profile));
   --  A ramp for which the rounding is bounded, and a time which the evaluation functions take.

   procedure Lemma_Instant (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel),
     Post =>
       Is_Instant
         (Profile,
          T,
          Max_Crackle,
          Start_Vel,
          Continuity.Stage_Of (To_Ramp (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T)),
          Continuity.Offset_Of (To_Ramp (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T)));
   --  Every time which the functions take is an instant of the exact ramp: the lemmas below are about something.

   procedure Lemma_Snap_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Stage, DT),
     Post =>
       abs (R (Snap_At_Time (Profile, T, Max_Crackle))
            - State_In (To_Ramp (Profile, Max_Crackle, No_Velocity), Stage, DT).Snap)
       <= Snap_Slack * (abs R (Max_Crackle) * Exact_Duration (Profile)) + Snap_Residue;

   procedure Lemma_Jerk_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Stage, DT),
     Post =>
       abs (R (Jerk_At_Time (Profile, T, Max_Crackle))
            - State_In (To_Ramp (Profile, Max_Crackle, No_Velocity), Stage, DT).Jerk)
       <= Jerk_Slack * (abs R (Max_Crackle) * (Exact_Duration (Profile) * Exact_Duration (Profile))) + Jerk_Residue;

   procedure Lemma_Acceleration_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Stage, DT),
     Post =>
       abs (R (Acceleration_At_Time (Profile, T, Max_Crackle))
            - State_In (To_Ramp (Profile, Max_Crackle, No_Velocity), Stage, DT).Accel)
       <= Acceleration_Slack
          * (abs R (Max_Crackle) * (Exact_Duration (Profile) * Exact_Duration (Profile) * Exact_Duration (Profile)))
          + Acceleration_Residue;

   procedure Lemma_Velocity_Error
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Is_Instant (Profile, T, Max_Crackle, Start_Vel, Stage, DT),
     Post =>
       abs (R (Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Vel)
       <= Velocity_Slack
          * (abs R (Start_Vel)
             + abs R (Max_Crackle)
               * (Exact_Duration (Profile)
                  * Exact_Duration (Profile)
                  * Exact_Duration (Profile)
                  * Exact_Duration (Profile)))
          + Velocity_Residue;

   --  What each function returns is within its slack of the size of its terms, and its residue, of the quantity
   --  of the exact ramp at the time: at any stage and time into it which make up that time.

end Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds;
