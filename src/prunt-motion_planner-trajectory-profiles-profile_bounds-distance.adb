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

pragma Style_Checks ("-s");
--  The lemmas of this body are declared by their bodies alone.

with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
with Prunt.Motion_Planner.Trajectory.Profiles.Evaluation_Bounds;
with Prunt.Motion_Planner.Trajectory.Rounding;

package body Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds.Distance
  with SPARK_Mode => On
is

   Ramp_Slack   : constant := Distance_Bounds.Distance_Slack;
   Ramp_Residue : constant := Distance_Bounds.Distance_Residue;
   --  The bound of Distance_At_Time of a ramp, under names of this unit.

   Ramp_Velocity_Slack   : constant := Evaluation_Bounds.Velocity_Slack;
   Ramp_Velocity_Residue : constant := Evaluation_Bounds.Velocity_Residue;
   --  And that of Velocity_At_Time of a ramp.

   Two_P70  : constant := 2.0**70;
   Two_P74  : constant := 2.0**74;
   Two_P80  : constant := 2.0**80;
   Two_P100 : constant := 2.0**100;
   Two_P376 : constant := 2.0**376;
   Two_P400 : constant := 2.0**400;

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Product_Cap (A, B, X, Y : Real)
   with Pre => A >= 0.0 and then A <= X and then B >= 0.0 and then B <= Y, Post => A * B >= 0.0 and then A * B <= X * Y
   is
   begin
      pragma Assert (A * B >= 0.0);
      pragma Assert (A * B <= X * B);
      pragma Assert (X * B <= X * Y);
   end Lemma_Product_Cap;

   function Speed_Scale (C, D : Real) return Real
   is (abs C * (D * D * D * D));
   --  The size of a change of speed, for a crackle C and a duration D.

   procedure Lemma_Fourth_Cap (C, D : Real)
   with
     Pre  => abs C <= Two_P80 and then D >= 0.0 and then D <= Two_P74,
     Post => Speed_Scale (C, D) >= 0.0 and then Speed_Scale (C, D) <= Two_P376
   is
   begin
      Lemma_Product_Cap (D, D, Two_P74, Two_P74);
      Lemma_Product_Cap (D * D, D, Two_P74 * Two_P74, Two_P74);
      Lemma_Product_Cap (D * D * D, D, Two_P74 * Two_P74 * Two_P74, Two_P74);
      Lemma_Product_Cap (abs C, D * D * D * D, Two_P80, Two_P74 * Two_P74 * Two_P74 * Two_P74);
   end Lemma_Fourth_Cap;
   --  The largest change of speed of a ramp with phase times of at most 2**70 s.

   procedure Lemma_Speed_Cap (Rm, Qm, V, S4 : Real)
   with
     Pre  =>
       abs (Rm - Qm) <= Ramp_Velocity_Slack * (V + S4) + Ramp_Velocity_Residue
       and then abs Qm <= V + 3.0 * S4
       and then V >= 0.0
       and then V <= Two_P100
       and then S4 >= 0.0
       and then S4 <= Two_P376,
     Post => abs Rm <= Two_P400
   is
   begin
      pragma Assert (Ramp_Velocity_Slack * (V + S4) <= V + S4);
      pragma Assert (abs Rm <= abs Qm + abs (Rm - Qm));
      pragma Assert (abs Rm <= 2.0 * V + 4.0 * S4 + Ramp_Velocity_Residue);
   end Lemma_Speed_Cap;
   --  A speed as evaluated, from one which is within the largest change of speed of the starting speed.

   ------------------------------------------------------------------------------------------------------------------
   --  The domain
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Caps
   with
     Post =>
       R (Narrow_Time_Max) = Two_P70
       and then R (Rounding_Crackle_Max) = Two_P80
       and then R (Start_Velocity_Max) = Two_P100
       and then R (Evaluation_Velocity_Max) = Two_P400
   is
   begin
      null;
   end Lemma_Caps;

   function Is_Narrow (Times : Feedrate_Profile_Times) return Boolean
   is (Times (1) >= No_Time
       and then Times (2) >= No_Time
       and then Times (3) >= No_Time
       and then Times (4) >= No_Time
       and then Times_Are_Narrow (Times));

   procedure Lemma_Narrow_Duration (Times : Feedrate_Profile_Times)
   with
     Pre  => Is_Narrow (Times),
     Post =>
       Evaluation_Bounds.Exact_Duration (Times) >= 0.0
       and then Evaluation_Bounds.Exact_Duration (Times) <= Two_P74
       and then R (Times (1)) >= 0.0
       and then R (Times (2)) >= 0.0
       and then R (Times (3)) >= 0.0
       and then R (Times (4)) >= 0.0
   is
   begin
      Lemma_Caps;
      Rounding.Lemma_Nonnegative (Times (1));
      Rounding.Lemma_Nonnegative (Times (2));
      Rounding.Lemma_Nonnegative (Times (3));
      Rounding.Lemma_Nonnegative (Times (4));
      Rounding.Lemma_Order (Times (1), Narrow_Time_Max);
      Rounding.Lemma_Order (Times (2), Narrow_Time_Max);
      Rounding.Lemma_Order (Times (3), Narrow_Time_Max);
      Rounding.Lemma_Order (Times (4), Narrow_Time_Max);
   end Lemma_Narrow_Duration;
   --  The exact duration of a ramp with such phase times is at most fifteen times 2**70 s.

   ------------------------------------------------------------------------------------------------------------------
   --  The speed which the deceleration ramp is evaluated from
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Middle_Is_Bounded (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Is_Bounded (Profile, Max_Crackle, Start_Vel) and then Times_Are_Narrow (Profile.Accel),
     Post => abs Middle_Speed (Profile, Max_Crackle, Start_Vel) <= Evaluation_Velocity_Max
   is
      A  : constant Ramp := To_Ramp (Profile.Accel, Max_Crackle, Start_Vel);
      Fa : constant Time := Total_Time (Profile.Accel);
      M  : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      Tm : constant Real := Evaluation_Bounds.Exact_Time (Profile.Accel, Fa);
      Sm : constant Stage_Index := Continuity.Stage_Of (A, Tm);
      Om : constant Real := Continuity.Offset_Of (A, Tm);
      Qm : constant Real := State_In (A, Sm, Om).Vel;
      S4 : constant Real := Speed_Scale (R (Max_Crackle), Da);
   begin
      Lemma_Caps;
      Lemma_Narrow_Duration (Profile.Accel);
      Rounding.Lemma_Bounded (Max_Crackle, Rounding_Crackle_Max);
      Rounding.Lemma_Bounded (Start_Vel, Start_Velocity_Max);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, Fa, Max_Crackle, Start_Vel));
      Evaluation_Bounds.Lemma_Instant (Profile.Accel, Fa, Max_Crackle, Start_Vel);
      Evaluation_Bounds.Lemma_Velocity_Error (Profile.Accel, Fa, Max_Crackle, Start_Vel, Sm, Om);
      pragma Assert (Is_Ramp (A));
      pragma Assert (Total_Time (A) = Da);
      pragma Assert (In_Stage (A, Sm, Om));
      Continuity.Lemma_Time_In_Ramp (A, Sm, Om);
      Continuity.Lemma_Boundary_Range (A, Sm);
      pragma Assert (Om <= Da);
      Continuity.Lemma_Coarse (A, Sm, Om, Da);
      pragma Assert (abs (Qm - A.Vs) <= 3.0 * S4);
      pragma Assert (abs Qm <= abs R (Start_Vel) + 3.0 * S4);
      Lemma_Fourth_Cap (R (Max_Crackle), Da);
      Lemma_Speed_Cap (R (M), Qm, abs R (Start_Vel), S4);
      Rounding.Lemma_Magnitude (M);
      Rounding.Lemma_Order (abs M, Evaluation_Velocity_Max);
   end Lemma_Middle_Is_Bounded;
   --  The speed of the coast as evaluated is one which the bound of a ramp takes as a starting speed.

   ------------------------------------------------------------------------------------------------------------------
   --  The hypothesis of the parent's lemma
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Ramp_Is_Near (Times : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Evaluation_Is_Bounded (Times, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Times),
     Post => Ramp_Distance_Is_Near (Times, T, Max_Crackle, Start_Vel, Ramp_Slack, Ramp_Residue)
   is
      A  : constant Ramp := To_Ramp (Times, Max_Crackle, Start_Vel);
      Te : constant Real := Evaluation_Bounds.Exact_Time (Times, T);
      S  : constant Stage_Index := Continuity.Stage_Of (A, Te);
      O  : constant Real := Continuity.Offset_Of (A, Te);
   begin
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Times, T, Max_Crackle, Start_Vel));
      Evaluation_Bounds.Lemma_Instant (Times, T, Max_Crackle, Start_Vel);
      Distance_Bounds.Lemma_Distance_Error (Times, T, Max_Crackle, Start_Vel, S, O);
      pragma Assert (Continuity.State_At (A, Te).Dist = State_In (A, S, O).Dist);
      pragma
        Assert
          (Distance_Bounds.Distance_Size (Times, Max_Crackle, Start_Vel)
           = Travel_Scale (R (Start_Vel), R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Times)));
   end Lemma_Ramp_Is_Near;
   --  The bound of Distance_Bounds, as the parent states its hypothesis: at the instant which Continuity counts
   --  the time to.

   procedure Lemma_Ramps_Are_Near (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Can_Evaluate_Distance (Profile, T, Max_Crackle, Start_Vel),
     Post => Ramp_Distances_Are_Near (Profile, T, Max_Crackle, Start_Vel, Ramp_Slack, Ramp_Residue)
   is
      Fa : constant Time := Total_Time (Profile.Accel);
   begin
      pragma Assert (Evaluation_Is_Bounded (Profile.Accel, Max_Crackle, Start_Vel));
      if T <= Fa then
         Lemma_Ramp_Is_Near (Profile.Accel, T, Max_Crackle, Start_Vel);
      else
         Lemma_Ramp_Is_Near (Profile.Accel, Fa, Max_Crackle, Start_Vel);
         if not (T < Fa + Profile.Coast) then
            Lemma_Middle_Is_Bounded (Profile, Max_Crackle, Start_Vel);
            pragma
              Assert
                (Evaluation_Is_Bounded (Profile.Decel, -Max_Crackle, Middle_Speed (Profile, Max_Crackle, Start_Vel)));
            Lemma_Ramp_Is_Near
              (Profile.Decel, Decel_Time (Profile, T), -Max_Crackle, Middle_Speed (Profile, Max_Crackle, Start_Vel));
         end if;
      end if;
   end Lemma_Ramps_Are_Near;
   --  Every evaluation of a ramp which Distance_At_Time of the profile makes is within the bound of a ramp.

   procedure Lemma_Distance_Is_Near
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real) is
   begin
      Lemma_Ramps_Are_Near (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Distance_Error (Profile, T, Max_Crackle, Start_Vel, Part, Stage, DT, Ramp_Slack, Ramp_Residue);
   end Lemma_Distance_Is_Near;

end Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds.Distance;
