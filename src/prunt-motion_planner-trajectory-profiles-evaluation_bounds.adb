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

pragma Style_Checks ("-s");
--  Lemmas are declared by their bodies, where they are proved: a separate declaration would only repeat them.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

with Prunt.Motion_Planner.Trajectory.Rounding;

package body Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds
  with SPARK_Mode => On
is

   procedure Lemma_Same_Ramp (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Rounding_Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       To_Ramp (Profile, Max_Crackle, Start_Vel)
       = Stage_Rounding.Model (Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, Start_Vel)
       and then Is_Ramp (To_Ramp (Profile, Max_Crackle, Start_Vel))
       and then Total_Time (To_Ramp (Profile, Max_Crackle, Start_Vel)) = Exact_Duration (Profile)
       and then
         Exact_Duration (Profile) = Stage_Rounding.Exact_Duration (Profile (1), Profile (2), Profile (3), Profile (4))
       and then
         Exact_Time (Profile, T) = Stage_Rounding.Exact_Time (Profile (1), Profile (2), Profile (3), Profile (4), T)
       and then Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Stage_Rounding.Inputs_OK (Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle)
       and then Stage_Rounding.Speed_OK (Start_Vel)
   is
   begin
      Rounding.Lemma_Nonnegative (Profile (1));
      Rounding.Lemma_Nonnegative (Profile (2));
      Rounding.Lemma_Nonnegative (Profile (3));
      Rounding.Lemma_Nonnegative (Profile (4));
   end Lemma_Same_Ramp;
   --  The ramp of Profiles is the ramp of Stage_Rounding.

   procedure Lemma_Instant (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) is
   begin
      Lemma_Same_Ramp (Profile, T, Max_Crackle, Start_Vel);
      Rounding.Lemma_Nonnegative (T);
      Continuity.Lemma_Stage_Of (To_Ramp (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T));
   end Lemma_Instant;

   procedure Lemma_Snap_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, No_Velocity);
      F  : constant Snap := Snap_At_Time (Profile, T, Max_Crackle);
   begin
      pragma Assert (Rounding_Is_Bounded (Profile, Max_Crackle, No_Velocity));
      pragma
        Assert (Stage_Rounding.Snap_Certified (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T));
      Lemma_Same_Ramp (Profile, T, Max_Crackle, No_Velocity);
      Stage_Rounding.Lemma_Snap_Certified (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T);
      Continuity.Lemma_State_At (Ex, Stage, DT);
      pragma Assert (Continuity.Time_Of (Ex, Stage, DT) = Exact_Time (Profile, T));
   end Lemma_Snap_Error;

   procedure Lemma_Jerk_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, No_Velocity);
      F  : constant Jerk := Jerk_At_Time (Profile, T, Max_Crackle);
   begin
      pragma Assert (Rounding_Is_Bounded (Profile, Max_Crackle, No_Velocity));
      pragma
        Assert (Stage_Rounding.Jerk_Certified (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T));
      Lemma_Same_Ramp (Profile, T, Max_Crackle, No_Velocity);
      Stage_Rounding.Lemma_Jerk_Certified (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T);
      Continuity.Lemma_State_At (Ex, Stage, DT);
      pragma Assert (Continuity.Time_Of (Ex, Stage, DT) = Exact_Time (Profile, T));
   end Lemma_Jerk_Error;

   procedure Lemma_Acceleration_Error
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Stage : Stage_Index; DT : Real)
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, No_Velocity);
      F  : constant Acceleration := Acceleration_At_Time (Profile, T, Max_Crackle);
   begin
      pragma Assert (Rounding_Is_Bounded (Profile, Max_Crackle, No_Velocity));
      pragma
        Assert
          (Stage_Rounding.Acceleration_Certified
             (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T));
      Lemma_Same_Ramp (Profile, T, Max_Crackle, No_Velocity);
      Stage_Rounding.Lemma_Acceleration_Certified
        (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, T);
      Continuity.Lemma_State_At (Ex, Stage, DT);
      pragma Assert (Continuity.Time_Of (Ex, Stage, DT) = Exact_Time (Profile, T));
   end Lemma_Acceleration_Error;

   procedure Lemma_Velocity_Error
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
      F  : constant Velocity := Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel);
   begin
      pragma Assert (Rounding_Is_Bounded (Profile, Max_Crackle, Start_Vel));
      pragma
        Assert
          (Stage_Rounding.Velocity_Certified
             (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, Start_Vel, T));
      Lemma_Same_Ramp (Profile, T, Max_Crackle, Start_Vel);
      Stage_Rounding.Lemma_Velocity_Certified
        (F, Profile (1), Profile (2), Profile (3), Profile (4), Max_Crackle, Start_Vel, T);
      Continuity.Lemma_State_At (Ex, Stage, DT);
      pragma Assert (Continuity.Time_Of (Ex, Stage, DT) = Exact_Time (Profile, T));
   end Lemma_Velocity_Error;

end Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds;
