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

--  How far Snap_At_Time, Jerk_At_Time, Acceleration_At_Time and Velocity_At_Time of a complete feedrate profile are
--  from the exact profile.
--
--  Each of those functions compares its time with the rounded duration of the acceleration ramp and with the
--  rounded sum of that and the coast, and evaluates the function of the same name for the acceleration ramp at
--  the time, nothing or the speed of the coast, or the function for the deceleration ramp at the time less that
--  sum, as rounded. The lemmas below bound the difference between what such a function returns and the quantity
--  of the exact profile of Trajectory.Profile_Model.Complete_Profiles at the time which its argument denotes:
--  the exact acceleration ramp, a coast at the speed which that ramp ends at, and the exact deceleration ramp from
--  there. They hold for both ramps within Rounding_Is_Bounded, a coast of at most Rounding_Time_Max, a starting
--  speed of at most Start_Velocity_Max, and every time which the function takes.
--
--  An instant of the exact profile is named by its part and, in a ramp, by a stage and a time into it, so a lemma
--  takes any part, stage and time into it which make up the time. Where two parts or two stages meet either of
--  them does. A time may be as late as the duration as Total_Time rounds it, which can be later than the end of
--  the exact profile: such a time stands for the end.
--
--  The bounds are relative to the crackle times a power of the duration of the whole profile, the coast included,
--  and for the velocity to the starting speed besides. The time into the deceleration ramp is a rounded difference
--  of the time and a rounded sum, so it is known to a few units in the last place of the time of the whole
--  profile, and in that time snap changes by as much as the crackle times it. A bound relative to the duration of
--  a ramp alone would be false for a profile which coasts for far longer than it ramps.
--
--  The bounds of the functions of a ramp are those of Trajectory.Profiles.Evaluation_Bounds. What this unit adds
--  is the rounding of the three comparisons and of the time into the deceleration ramp, the continuity of the
--  exact profile where its parts meet, and, for the velocity, that the deceleration ramp is evaluated from the
--  speed at the end of the acceleration ramp as rounded.

with Prunt.Motion_Planner.Reals;                                      use Prunt.Motion_Planner.Reals;
with Prunt.Motion_Planner.Trajectory.Profile_Model;
use Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
with Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds;

package Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   Snap_Slack         : constant := 2.0**(-39);
   Jerk_Slack         : constant := 2.0**(-38);
   Acceleration_Slack : constant := 2.0**(-37);
   Velocity_Slack     : constant := 2.0**(-34);
   --  How far each quantity as evaluated is from the exact one, as a part of the size of its terms. For snap,
   --  jerk and acceleration this is twice what it is for a ramp alone, and for the velocity four times: the speed
   --  at the end of the acceleration ramp is rounded, and the deceleration ramp starts from it.

   Snap_Residue         : constant := 2.0**(-899);
   Jerk_Residue         : constant := 2.0**(-839);
   Acceleration_Residue : constant := 2.0**(-729);
   Velocity_Residue     : constant := 2.0**(-628);
   --  How far it is beyond that, in the units of the quantity, where a product underflows.

   function Exact_Profile
     (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity) return Complete_Profile
   is ((Accel => To_Ramp (Profile.Accel, Max_Crackle, Start_Vel),
        Coast => R (Profile.Coast),
        Decel =>
          (T1 => R (Profile.Decel (1)),
           T2 => R (Profile.Decel (2)),
           T3 => R (Profile.Decel (3)),
           T4 => R (Profile.Decel (4)),
           C  => 0.0 - R (Max_Crackle),
           Vs => R (Start_Vel) + Velocity_Gain (To_Ramp (Profile.Accel, Max_Crackle, Start_Vel)))));
   --  The exact profile which floating-point phase times, coast time, crackle and starting speed denote: its
   --  ramps are those of Certificates.Validity.Accel_Ramp and Decel_Ramp.

   function Exact_Duration (Profile : Feedrate_Profile) return Real
   is (Evaluation_Bounds.Exact_Duration (Profile.Accel)
       + R (Profile.Coast)
       + Evaluation_Bounds.Exact_Duration (Profile.Decel));
   --  The duration of the exact profile.

   function Exact_Time (Profile : Feedrate_Profile; T : Time) return Real
   is (if R (T) <= Exact_Duration (Profile) then R (T) else Exact_Duration (Profile));
   --  The time which T denotes, or the end of the exact profile for a later time.

   function Is_Instant
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real) return Boolean
   is (In_Part (Exact_Profile (Profile, Max_Crackle, Start_Vel), Part, Stage, DT)
       and then Time_Of (Exact_Profile (Profile, Max_Crackle, Start_Vel), Part, Stage, DT) = Exact_Time (Profile, T));
   --  The time DT into Stage of the ramp of Part, or into the coast, is the time T of the exact profile.

   function Is_Bounded (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (Rounding_Is_Bounded (Profile.Accel, Max_Crackle, Start_Vel)
       and then Rounding_Is_Bounded (Profile.Decel, Max_Crackle, Start_Vel)
       and then Profile.Coast >= No_Time
       and then Profile.Coast <= Rounding_Time_Max
       and then abs Start_Vel <= Start_Velocity_Max);
   --  A profile for which the rounding is bounded: phase times and coast of at most 2**100 s, a crackle of at
   --  most 2**80 in magnitude and a starting speed of at most 2**100.

   function Can_Evaluate
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (Is_Bounded (Profile, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Profile));
   --  Such a profile, and a time which the evaluation functions take.

   procedure Lemma_Instant (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel),
     Post =>
       Is_Instant
         (Profile,
          T,
          Max_Crackle,
          Start_Vel,
          Part_Of (Exact_Profile (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T)),
          Stage_Of (Exact_Profile (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T)),
          Offset_Of (Exact_Profile (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T)));
   --  Every time which the functions take is an instant of the exact profile: the lemmas below are about
   --  something.

   procedure Lemma_Snap_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Part, Stage, DT),
     Post =>
       abs (R (Snap_At_Time (Profile, T, Max_Crackle))
            - Snap_In (Exact_Profile (Profile, Max_Crackle, No_Velocity), Part, Stage, DT))
       <= Snap_Slack * (abs R (Max_Crackle) * Exact_Duration (Profile)) + Snap_Residue;

   procedure Lemma_Jerk_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Part, Stage, DT),
     Post =>
       abs (R (Jerk_At_Time (Profile, T, Max_Crackle))
            - Jerk_In (Exact_Profile (Profile, Max_Crackle, No_Velocity), Part, Stage, DT))
       <= Jerk_Slack * (abs R (Max_Crackle) * (Exact_Duration (Profile) * Exact_Duration (Profile))) + Jerk_Residue;

   procedure Lemma_Acceleration_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Is_Instant (Profile, T, Max_Crackle, No_Velocity, Part, Stage, DT),
     Post =>
       abs (R (Acceleration_At_Time (Profile, T, Max_Crackle))
            - Acceleration_In (Exact_Profile (Profile, Max_Crackle, No_Velocity), Part, Stage, DT))
       <= Acceleration_Slack
          * (abs R (Max_Crackle) * (Exact_Duration (Profile) * Exact_Duration (Profile) * Exact_Duration (Profile)))
          + Acceleration_Residue;

   procedure Lemma_Velocity_Error
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Is_Instant (Profile, T, Max_Crackle, Start_Vel, Part, Stage, DT),
     Post =>
       abs (R (Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - Velocity_In (Exact_Profile (Profile, Max_Crackle, Start_Vel), Part, Stage, DT))
       <= Velocity_Slack
          * (abs R (Start_Vel)
             + abs R (Max_Crackle)
               * (Exact_Duration (Profile)
                  * Exact_Duration (Profile)
                  * Exact_Duration (Profile)
                  * Exact_Duration (Profile)))
          + Velocity_Residue;

   --  What each function returns is within its slack of the size of its terms, and its residue, of the quantity
   --  of the exact profile at the time: at any part, stage and time into it which make up that time.

   ------------------------------------------------------------------------------------------------------------------
   --  Distance, given a bound of Distance_At_Time of a ramp
   --
   --  Distance_At_Time of a complete profile adds the distances of the parts before the time: Distance_At_Time of
   --  the acceleration ramp at the time or at its rounded duration, the speed of the coast times the time into the
   --  coast or the whole of it, and Distance_At_Time of the deceleration ramp from the speed of the coast as
   --  evaluated. Lemma_Distance_Error bounds the result against the exact profile from a bound of those
   --  evaluations of a ramp against the exact ramp, which is its hypothesis: nothing here proves such a bound.
   --  The hypothesis has a slack and a residue of its own, relative to the size of the terms of the travel of the
   --  ramp, and the conclusion is three times that slack and residue and a slack and residue of this unit.
   ------------------------------------------------------------------------------------------------------------------

   Distance_Slack   : constant := 2.0**(-34);
   Distance_Residue : constant := 2.0**(-500);
   --  What the profile adds to three times the bound of a ramp, as a part of the size of the terms and beyond
   --  that in millimetres.

   function Travel_Scale (V, C, D : Real) return Real
   is ((abs V + abs C * (D * D * D * D)) * D);
   --  The size of the terms of a distance, for a starting speed V, a crackle C and a duration D.

   function Ramp_Distance_Is_Near
     (Times       : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Slack       : Real;
      Residue     : Real) return Boolean
   is (abs (R (Distance_At_Time (Times, T, Max_Crackle, Start_Vel))
            - Continuity.State_At (To_Ramp (Times, Max_Crackle, Start_Vel), Evaluation_Bounds.Exact_Time (Times, T))
                .Dist)
       <= Slack * Travel_Scale (R (Start_Vel), R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Times)) + Residue)
   with Pre => Ramp_In_Range (Times, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Times);
   --  Distance_At_Time of a ramp is within Slack of the size of its terms, and Residue, of the distance of the
   --  exact ramp at the time which its argument denotes.

   function Ramp_Distances_Are_Near
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
      return Boolean
   is (if T <= Total_Time (Profile.Accel)
       then Ramp_Distance_Is_Near (Profile.Accel, T, Max_Crackle, Start_Vel, Slack, Residue)
       else
         Ramp_Distance_Is_Near (Profile.Accel, Total_Time (Profile.Accel), Max_Crackle, Start_Vel, Slack, Residue)
         and then
           (if not (T < Total_Time (Profile.Accel) + Profile.Coast)
            then
              abs Middle_Speed (Profile, Max_Crackle, Start_Vel) <= Ramp_Velocity_Max
              and then
                Ramp_Distance_Is_Near
                  (Profile.Decel,
                   Decel_Time (Profile, T),
                   -Max_Crackle,
                   Middle_Speed (Profile, Max_Crackle, Start_Vel),
                   Slack,
                   Residue)))
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  That holds of every evaluation of a ramp which Distance_At_Time of the profile makes for the time T.

   procedure Lemma_Distance_Error
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real;
      Slack       : Real;
      Residue     : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Is_Instant (Profile, T, Max_Crackle, Start_Vel, Part, Stage, DT)
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then Ramp_Distances_Are_Near (Profile, T, Max_Crackle, Start_Vel, Slack, Residue),
     Post =>
       abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - Distance_In (Exact_Profile (Profile, Max_Crackle, Start_Vel), Part, Stage, DT))
       <= (3.0 * Slack + Distance_Slack) * Travel_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile))
          + 3.0 * Residue
          + Distance_Residue;
   --  If the evaluations of a ramp are within a bound, what Distance_At_Time of the profile returns is within
   --  three times that bound and Distance_Slack of the size of the terms, and Distance_Residue, of the distance of
   --  the exact profile at the time.

end Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds;
