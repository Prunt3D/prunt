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

--  How far Distance_At_Time of a ramp is from the exact ramp at the time which its argument denotes.
--
--  Lemma_Distance_Is_Local of Profiles bounds the rounding of Distance_At_Time against the stage and the times
--  which it selects, and Lemma_Distance_Selection says how those stand to the time itself. This unit puts them
--  together with what the exact ramp of Trajectory.Profile_Model is: a ramp from a starting speed is the ramp from
--  rest with travel at that speed added, a ramp which slows down is one which speeds up with the opposite
--  crackle, and a ramp is the same backwards (Profile_Model.Reflection); and between two instants it moves by no
--  more than its highest speed times the time between them (Profile_Model.Continuity).
--
--  As for the other evaluation functions (Evaluation_Bounds), the exact ramp is named by a stage and a time
--  into it which make up the time, and a time later than the end of the exact ramp stands for that end. The bound
--  is relative to the travel at the starting speed for the duration and to the crackle times the fifth power of
--  the duration, not to the distance itself.
--
--  A ramp which slows down to a final speed below zero by no more than the tolerance of Distance_At_Time for a
--  ramp which was solved to end at rest is evaluated as ending at rest. The exact ramp of the lemma is the ramp
--  as it is, so the bound has room for that tolerance: 2**-39 of the travel at the starting speed.

with Prunt.Motion_Planner.Reals;                    use Prunt.Motion_Planner.Reals;
with Prunt.Motion_Planner.Trajectory.Profile_Model; use Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds;

package Prunt.Motion_Planner.Trajectory.Profiles.Distance_Bounds
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   Distance_Slack : constant := 2.0**(-37);
   --  How far the distance as evaluated is from the exact one, as a part of the size of its terms.

   Distance_Residue : constant := 2.0**(-148);
   --  How far it is beyond that, in millimetres.

   function Distance_Size (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity) return Real
   is ((abs R (Start_Vel)
        + abs R (Max_Crackle)
          * (Evaluation_Bounds.Exact_Duration (Profile)
             * Evaluation_Bounds.Exact_Duration (Profile)
             * Evaluation_Bounds.Exact_Duration (Profile)
             * Evaluation_Bounds.Exact_Duration (Profile)))
       * Evaluation_Bounds.Exact_Duration (Profile));
   --  The size of the terms of a distance: the starting speed, and the crackle times the fourth power of the
   --  duration, which no change of speed exceeds, for the duration.

   procedure Lemma_Distance_Error
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Evaluation_Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Evaluation_Bounds.Is_Instant (Profile, T, Max_Crackle, Start_Vel, Stage, DT),
     Post =>
       abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Dist)
       <= Distance_Slack * Distance_Size (Profile, Max_Crackle, Start_Vel) + Distance_Residue;
   --  For phase times up to 2**80 s, a crackle up to 2**80 and a starting speed up to 2**400, and any instant of
   --  the exact ramp at the time which T denotes (there is always one, Evaluation_Bounds.Lemma_Instant): the
   --  distance as evaluated, and so by Lemma_Prepared_Distance that of the prepared ramp, is the distance of the
   --  exact ramp there, to within Distance_Slack of the size of its terms.

end Prunt.Motion_Planner.Trajectory.Profiles.Distance_Bounds;
