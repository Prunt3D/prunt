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

--  How far Distance_At_Time of a complete feedrate profile is from the exact profile.
--
--  Lemma_Distance_Error of the parent bounds that distance from a bound of Distance_At_Time of a ramp, which it
--  takes as a hypothesis, and Trajectory.Profiles.Distance_Bounds proves such a bound. This unit puts the two
--  together.
--
--  The bound of a ramp holds for a starting speed of at most 2**400, and the deceleration ramp is evaluated from
--  the speed of the coast as Velocity_At_Time returns it. So the phase times are kept to 2**70 s here, for which
--  that speed is within 2**400. The coast can be as long as for the other functions.

with Prunt.Motion_Planner.Trajectory.Profiles.Distance_Bounds;

package Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds.Distance
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   Narrow_Time_Max : constant Time := Time (2#1.0#E70);
   --  The longest phase time for which the distance of a complete profile is bounded.

   function Times_Are_Narrow (Times : Feedrate_Profile_Times) return Boolean
   is (Times (1) <= Narrow_Time_Max
       and then Times (2) <= Narrow_Time_Max
       and then Times (3) <= Narrow_Time_Max
       and then Times (4) <= Narrow_Time_Max);

   function Can_Evaluate_Distance
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Times_Are_Narrow (Profile.Accel)
       and then Times_Are_Narrow (Profile.Decel));
   --  A profile and a time which the parent's lemmas take, with phase times of at most 2**70 s.

   Whole_Slack : constant := 3.0 * Distance_Bounds.Distance_Slack + Distance_Slack;
   --  How far the distance as evaluated is from the exact one, as a part of the size of its terms: three times
   --  the slack of a ramp and that of the parent, which is 11 parts in 2**37.

   Whole_Residue : constant := 3.0 * Distance_Bounds.Distance_Residue + Distance_Residue;
   --  How far it is beyond that, in millimetres: under 2**-146.

   procedure Lemma_Distance_Is_Near
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Evaluate_Distance (Profile, T, Max_Crackle, Start_Vel)
       and then Is_Instant (Profile, T, Max_Crackle, Start_Vel, Part, Stage, DT),
     Post =>
       abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - Distance_In (Exact_Profile (Profile, Max_Crackle, Start_Vel), Part, Stage, DT))
       <= Whole_Slack * Travel_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile)) + Whole_Residue;
   --  For phase times up to 2**70 s, a coast up to 2**100 s, a crackle up to 2**80 and a starting speed up to
   --  2**100, and any instant of the exact profile at the time which T denotes (there is always one, Lemma_Instant
   --  of the parent): the distance as evaluated is the distance of the exact profile there, to within Whole_Slack
   --  of the size of its terms, which are the starting speed, and the crackle times the fourth power of the
   --  duration of the whole profile, for that duration.

end Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds.Distance;
