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
pragma Warnings ("F");
--  A lemma or a ghost function can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

with Prunt.Motion_Planner.Trajectory.Rounding;

package body Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds
  with SPARK_Mode => On
is

   Boundary_Slack   : constant := Stage_Rounding.Boundary_Unit_Slack;
   Boundary_Residue : constant := Stage_Rounding.Boundary_Unit_Residue;
   --  How far the rounded duration of a ramp is from the exact one: 2**-46 of it, and 2**-1060 s.

   Time_Slack   : constant := 2.0**(-44);
   Time_Residue : constant := 2.0**(-1050);
   --  How far the time of the instant which a function evaluates is from the time which its argument denotes, as
   --  a part of the duration of the whole profile and beyond that in seconds.

   Ramp_Snap_Slack         : constant := Evaluation_Bounds.Snap_Slack;
   Ramp_Jerk_Slack         : constant := Evaluation_Bounds.Jerk_Slack;
   Ramp_Acceleration_Slack : constant := Evaluation_Bounds.Acceleration_Slack;
   Ramp_Velocity_Slack     : constant := Evaluation_Bounds.Velocity_Slack;

   Ramp_Snap_Residue         : constant := Evaluation_Bounds.Snap_Residue;
   Ramp_Jerk_Residue         : constant := Evaluation_Bounds.Jerk_Residue;
   Ramp_Acceleration_Residue : constant := Evaluation_Bounds.Acceleration_Residue;
   Ramp_Velocity_Residue     : constant := Evaluation_Bounds.Velocity_Residue;
   --  The bounds of the functions of a ramp, under names of this unit.

   Two_P80  : constant := 2.0**80;
   Two_P100 : constant := 2.0**100;
   Two_P104 : constant := 2.0**104;
   Two_P105 : constant := 2.0**105;
   Two_P185 : constant := 2.0**185;
   Two_P290 : constant := 2.0**290;
   Two_P395 : constant := 2.0**395;
   Two_P496 : constant := 2.0**496;
   Two_P497 : constant := 2.0**497;
   Two_P500 : constant := 2.0**500;
   Two_P501 : constant := 2.0**501;

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Product_Order (A, B, X : Real) with Pre => A <= B and then X >= 0.0, Post => A * X <= B * X is
   begin
      null;
   end Lemma_Product_Order;

   procedure Lemma_Product_Sign (A, B : Real) with Pre => A >= 0.0 and then B >= 0.0, Post => A * B >= 0.0 is
   begin
      null;
   end Lemma_Product_Sign;

   procedure Lemma_Product_Cap (A, B, X, Y : Real)
   with Pre => A >= 0.0 and then A <= X and then B >= 0.0 and then B <= Y, Post => A * B >= 0.0 and then A * B <= X * Y
   is
   begin
      Lemma_Product_Sign (A, B);
      Lemma_Product_Order (A => A, B => X, X => B);
      Lemma_Product_Order (A => B, B => Y, X => X);
      pragma Assert (A * B <= X * B);
      pragma Assert (X * B <= X * Y);
   end Lemma_Product_Cap;

   function Least (X, Y : Real) return Real
   is (if X <= Y then X else Y);

   function Snap_Scale (C, D : Real) return Real
   is (abs C * D);

   function Jerk_Scale (C, D : Real) return Real
   is (abs C * (D * D));

   function Acceleration_Scale (C, D : Real) return Real
   is (abs C * (D * D * D));

   function Speed_Scale (C, D : Real) return Real
   is (abs C * (D * D * D * D));

   function Velocity_Scale (V, C, D : Real) return Real
   is (abs V + Speed_Scale (C, D));
   --  The sizes of the terms of each quantity, for a crackle C, a starting speed V and a duration D.

   procedure Lemma_Scales (C, D, W : Real)
   with
     Pre  => D >= 0.0 and then D <= W,
     Post =>
       Snap_Scale (C, D) >= 0.0
       and then Snap_Scale (C, D) <= Snap_Scale (C, W)
       and then Jerk_Scale (C, D) >= 0.0
       and then Jerk_Scale (C, D) <= Jerk_Scale (C, W)
       and then Acceleration_Scale (C, D) >= 0.0
       and then Acceleration_Scale (C, D) <= Acceleration_Scale (C, W)
       and then Speed_Scale (C, D) >= 0.0
       and then Speed_Scale (C, D) <= Speed_Scale (C, W)
   is
      A : constant Real := abs C;
   begin
      Lemma_Product_Cap (D, D, W, W);
      Lemma_Product_Cap (D * D, D, W * W, W);
      Lemma_Product_Cap (D * D * D, D, W * W * W, W);
      Lemma_Product_Sign (A, D);
      Lemma_Product_Sign (A, D * D);
      Lemma_Product_Sign (A, D * D * D);
      Lemma_Product_Sign (A, D * D * D * D);
      Lemma_Product_Order (D, W, A);
      Lemma_Product_Order (D * D, W * W, A);
      Lemma_Product_Order (D * D * D, W * W * W, A);
      Lemma_Product_Order (D * D * D * D, W * W * W * W, A);
      pragma Assert (A * D <= A * W);
      pragma Assert (A * (D * D) <= A * (W * W));
      pragma Assert (A * (D * D * D) <= A * (W * W * W));
      pragma Assert (A * (D * D * D * D) <= A * (W * W * W * W));
   end Lemma_Scales;
   --  A size for a shorter time is the smaller.

   ------------------------------------------------------------------------------------------------------------------
   --  The time of the instant which is evaluated
   --
   --  Ft, Fa, Fb and Fd are the time, the duration of the acceleration ramp, that plus the coast and the duration
   --  of the deceleration ramp as the function has them, and Da, Rc and Dd the exact durations of the three parts.
   --  In each of the three cases of the comparisons the time of the instant evaluated is within Time_Slack of the
   --  whole duration, and Time_Residue, of the time which the argument denotes.
   ------------------------------------------------------------------------------------------------------------------

   function Coast_Offset (Se, Da, Rc : Real) return Real
   is (if Se <= Da then 0.0 elsif Se >= Da + Rc then Rc else Se - Da);
   --  The time into the coast which is nearest to the time Se of the profile.

   procedure Lemma_Time_1 (Ft, Fa, Da, W : Real)
   with
     Pre  =>
       Ft >= 0.0
       and then Ft <= Fa
       and then Da >= 0.0
       and then Da <= W
       and then abs (Fa - Da) <= Boundary_Slack * Da + Boundary_Residue,
     Post => abs (Least (Ft, Da) - Least (Ft, W)) <= Time_Slack * W + Time_Residue
   is
   begin
      null;
   end Lemma_Time_1;
   --  The time is found within the acceleration ramp.

   procedure Lemma_Time_2 (Ft, Fa, Fb, Da, Rc, Dd : Real)
   with
     Pre  =>
       Da >= 0.0
       and then Rc >= 0.0
       and then Dd >= 0.0
       and then Fa >= 0.0
       and then Fa < Ft
       and then Ft < Fb
       and then abs (Fa - Da) <= Boundary_Slack * Da + Boundary_Residue
       and then abs (Fb - (Fa + Rc)) <= Epsilon * (Fa + Rc) + Eta,
     Post =>
       Coast_Offset (Least (Ft, Da + Rc + Dd), Da, Rc) >= 0.0
       and then Coast_Offset (Least (Ft, Da + Rc + Dd), Da, Rc) <= Rc
       and then
         abs (Da + Coast_Offset (Least (Ft, Da + Rc + Dd), Da, Rc) - Least (Ft, Da + Rc + Dd))
         <= Time_Slack * (Da + Rc + Dd) + Time_Residue
   is
      Se : constant Real := Least (Ft, Da + Rc + Dd);
   begin
      pragma Assert (Fa <= Da + Boundary_Slack * Da + Boundary_Residue);
      pragma Assert (Fb <= Fa + Rc + Epsilon * (Fa + Rc) + Eta);
      if Se <= Da then
         pragma Assert (Se = Ft or else Se = Da);
         pragma Assert (Da - Se <= Boundary_Slack * Da + Boundary_Residue);
      elsif Se >= Da + Rc then
         pragma Assert (Se - (Da + Rc) <= Fb - (Da + Rc));
         pragma Assert (Se - (Da + Rc) <= Fa - Da + Epsilon * (Fa + Rc) + Eta);
      end if;
   end Lemma_Time_2;
   --  The time is found within the coast.

   procedure Lemma_Time_3 (Ft, Fa, Fb, Fd, U, Da, Rc, Dd : Real)
   with
     Pre  =>
       Da >= 0.0
       and then Rc >= 0.0
       and then Dd >= 0.0
       and then Fa >= 0.0
       and then Fd >= 0.0
       and then U >= 0.0
       and then Ft >= Fb
       and then abs (Fa - Da) <= Boundary_Slack * Da + Boundary_Residue
       and then abs (Fd - Dd) <= Boundary_Slack * Dd + Boundary_Residue
       and then abs (Fb - (Fa + Rc)) <= Epsilon * (Fa + Rc) + Eta
       and then abs (U - (Ft - Fb)) <= Epsilon * (Ft - Fb) + Eta
       and then Ft <= Fb + Fd + Epsilon * (Fb + Fd) + Eta,
     Post =>
       abs (Da + Rc + Least (Least (U, Fd), Dd) - Least (Ft, Da + Rc + Dd))
       <= Time_Slack * (Da + Rc + Dd) + Time_Residue
   is
      W     : constant Real := Da + Rc + Dd;
      A     : constant Real := Ft - (Da + Rc);
      Err_A : constant Real := Boundary_Slack * Da + Boundary_Residue;
      Err_D : constant Real := Boundary_Slack * Dd + Boundary_Residue;
      Err_B : constant Real := Err_A + Epsilon * (Fa + Rc) + Eta;
      Err_U : constant Real := Err_B + Epsilon * (Ft - Fb) + Eta;
   begin
      pragma Assert (Fa <= Da + Err_A);
      pragma Assert (Fd <= Dd + Err_D);
      pragma Assert (abs (Fb - (Da + Rc)) <= Err_B);
      pragma Assert (abs (U - A) <= Err_U);
      pragma Assert (Least (Ft, W) = Da + Rc + Least (A, Dd));
      pragma Assert (abs (Least (Least (U, Fd), Dd) - Least (A, Dd)) <= Err_U + Err_D);
      pragma Assert (Ft - Fb <= Fd + Epsilon * (Fb + Fd) + Eta);
      pragma Assert (Fb <= Da + Rc + Err_B);
      pragma Assert (Err_U + Err_D <= Time_Slack * W + Time_Residue);
   end Lemma_Time_3;
   --  The time is found within the deceleration ramp, and U is the rounded difference of it and Fb.

   ------------------------------------------------------------------------------------------------------------------
   --  The exact profile, and the durations as the functions have them
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Caps
   with
     Post =>
       R (Rounding_Time_Max) = Two_P100
       and then R (Rounding_Crackle_Max) = Two_P80
       and then R (Start_Velocity_Max) = Two_P100
       and then R (Rounding_Velocity_Max) = Two_P500
   is
   begin
      null;
   end Lemma_Caps;

   procedure Lemma_Negation (F : Dimensioned_Float) with Post => R (-F) = 0.0 - R (F) is
   begin
      null;
   end Lemma_Negation;

   function Times_Are_Short (Times : Feedrate_Profile_Times) return Boolean
   is (Times (1) >= No_Time
       and then Times (1) <= Rounding_Time_Max
       and then Times (2) >= No_Time
       and then Times (2) <= Rounding_Time_Max
       and then Times (3) >= No_Time
       and then Times (3) <= Rounding_Time_Max
       and then Times (4) >= No_Time
       and then Times (4) <= Rounding_Time_Max);
   --  The phase times of a ramp for which the rounding is bounded.

   procedure Lemma_Ramp_Duration (Times : Feedrate_Profile_Times)
   with
     Pre  => Times_Are_Short (Times),
     Post =>
       Evaluation_Bounds.Exact_Duration (Times) >= 0.0
       and then Evaluation_Bounds.Exact_Duration (Times) <= Two_P104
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
      Rounding.Lemma_Order (Times (1), Rounding_Time_Max);
      Rounding.Lemma_Order (Times (2), Rounding_Time_Max);
      Rounding.Lemma_Order (Times (3), Rounding_Time_Max);
      Rounding.Lemma_Order (Times (4), Rounding_Time_Max);
   end Lemma_Ramp_Duration;
   --  The exact duration of such a ramp is at most fifteen times 2**100 s.

   procedure Lemma_Total (Times : Feedrate_Profile_Times)
   with
     Pre  => Times_Are_Short (Times),
     Post =>
       Times_In_Range (Times)
       and then Total_Time (Times) >= No_Time
       and then R (Total_Time (Times)) >= 0.0
       and then
         abs (R (Total_Time (Times)) - Evaluation_Bounds.Exact_Duration (Times))
         <= Boundary_Slack * Evaluation_Bounds.Exact_Duration (Times) + Boundary_Residue
   is
      F : constant Time := Total_Time (Times);
   begin
      pragma Assert (Stage_Rounding.Times_OK (Times (1), Times (2), Times (3), Times (4)));
      pragma Assert (Stage_Rounding.Boundary_Tracked (F, Times (1), Times (2), Times (3), Times (4), 16));
      Stage_Rounding.Lemma_Boundary_Meaning (F, Times (1), Times (2), Times (3), Times (4), 16);
      Rounding.Lemma_Nonnegative (F);
      pragma
        Assert
          (Boundary_Time (Stage_Rounding.Times_Model (Times (1), Times (2), Times (3), Times (4)), 16)
           = Evaluation_Bounds.Exact_Duration (Times));
      pragma
        Assert
          (Stage_Rounding.Exact_Duration (Times (1), Times (2), Times (3), Times (4))
           = Evaluation_Bounds.Exact_Duration (Times));
   end Lemma_Total;
   --  The duration of a ramp as Total_Time rounds it, against the exact one.

   procedure Lemma_Model (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       Is_Profile (Exact_Profile (Profile, Max_Crackle, Start_Vel))
       and then Whole_Time (Exact_Profile (Profile, Max_Crackle, Start_Vel)) = Exact_Duration (Profile)
       and then
         Total_Time (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel)
         = Evaluation_Bounds.Exact_Duration (Profile.Accel)
       and then
         Total_Time (Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel)
         = Evaluation_Bounds.Exact_Duration (Profile.Decel)
       and then Exact_Profile (Profile, Max_Crackle, Start_Vel).Coast = R (Profile.Coast)
       and then Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel.C = R (Max_Crackle)
       and then Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel.Vs = R (Start_Vel)
       and then Evaluation_Bounds.Exact_Duration (Profile.Accel) >= 0.0
       and then Evaluation_Bounds.Exact_Duration (Profile.Accel) <= Exact_Duration (Profile)
       and then Evaluation_Bounds.Exact_Duration (Profile.Decel) >= 0.0
       and then Evaluation_Bounds.Exact_Duration (Profile.Decel) <= Exact_Duration (Profile)
       and then R (Profile.Coast) >= 0.0
       and then Exact_Duration (Profile) >= 0.0
       and then Exact_Duration (Profile) <= Two_P105
       and then Evaluation_Bounds.Exact_Duration (Profile.Accel) <= Two_P104
       and then abs R (Max_Crackle) <= Two_P80
       and then abs R (Start_Vel) <= Two_P100
       and then Profile_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Times_Are_Short (Profile.Accel)
       and then Times_Are_Short (Profile.Decel)
   is
   begin
      Lemma_Caps;
      Lemma_Ramp_Duration (Profile.Accel);
      Lemma_Ramp_Duration (Profile.Decel);
      Rounding.Lemma_Nonnegative (Profile.Coast);
      Rounding.Lemma_Order (Profile.Coast, Rounding_Time_Max);
      Rounding.Lemma_Bounded (Max_Crackle, Rounding_Crackle_Max);
      Rounding.Lemma_Bounded (Start_Vel, Start_Velocity_Max);
   end Lemma_Model;
   --  The exact profile of a profile for which the rounding is bounded, and how large it can be.

   procedure Lemma_Peak_Size (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       abs Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel.Vs
       <= abs R (Start_Vel) + Speed_Scale (R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Profile.Accel))
   is
      A  : constant Ramp := To_Ramp (Profile.Accel, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
   begin
      Lemma_Ramp_Duration (Profile.Accel);
      Continuity.Lemma_Peaks (A);
      pragma Assert (Total_Time (A) = Da);
      pragma Assert (abs Velocity_Gain (A) <= abs A.C * (Da * Da * Da * Da));
      pragma Assert (abs Velocity_Gain (A) <= Speed_Scale (R (Max_Crackle), Da));
      pragma Assert (Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel.Vs = R (Start_Vel) + Velocity_Gain (A));
   end Lemma_Peak_Size;
   --  The speed of the coast is at most the starting speed and the largest change of speed of the first ramp.

   function Accel_End (Profile : Feedrate_Profile) return Time
   is (Total_Time (Profile.Accel))
   with Pre => Times_In_Range (Profile.Accel);

   function Decel_Length (Profile : Feedrate_Profile) return Time
   is (Total_Time (Profile.Decel))
   with Pre => Times_In_Range (Profile.Decel);

   function Coast_End (Profile : Feedrate_Profile) return Time
   is (Total_Time (Profile.Accel) + Profile.Coast)
   with
     Pre => Times_In_Range (Profile.Accel) and then Profile.Coast >= No_Time and then Profile.Coast <= Phase_Time_Max;
   --  The durations of the two ramps, and the time at which the coast ends, as the functions have them.

   function Durations_Are_Near (Profile : Feedrate_Profile) return Boolean
   is (R (Accel_End (Profile)) >= 0.0
       and then R (Decel_Length (Profile)) >= 0.0
       and then
         abs (R (Accel_End (Profile)) - Evaluation_Bounds.Exact_Duration (Profile.Accel))
         <= Boundary_Slack * Evaluation_Bounds.Exact_Duration (Profile.Accel) + Boundary_Residue
       and then
         abs (R (Decel_Length (Profile)) - Evaluation_Bounds.Exact_Duration (Profile.Decel))
         <= Boundary_Slack * Evaluation_Bounds.Exact_Duration (Profile.Decel) + Boundary_Residue
       and then
         abs (R (Coast_End (Profile)) - (R (Accel_End (Profile)) + R (Profile.Coast)))
         <= Epsilon * (R (Accel_End (Profile)) + R (Profile.Coast)) + Eta
       and then
         R (Total_Time (Profile))
         <= R (Coast_End (Profile)) + R (Decel_Length (Profile))
            + Epsilon * (R (Coast_End (Profile)) + R (Decel_Length (Profile)))
            + Eta)
   with
     Pre =>
       Times_In_Range (Profile.Accel)
       and then Times_In_Range (Profile.Decel)
       and then Profile.Coast >= No_Time
       and then Profile.Coast <= Phase_Time_Max;
   --  What the rounding of the three durations comes to.

   procedure Lemma_Durations (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       Profile_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Durations_Are_Near (Profile)
       and then Coast_End (Profile) >= No_Time
       and then R (Coast_End (Profile)) >= 0.0
   is
      Fa : constant Time := Total_Time (Profile.Accel);
      Fd : constant Time := Total_Time (Profile.Decel);
      Fb : constant Time := Fa + Profile.Coast;
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Total (Profile.Accel);
      Lemma_Total (Profile.Decel);
      Rounding.Lemma_Nonnegative (Profile.Coast);
      pragma Assert (Fb >= No_Time);
      Rounding.Lemma_Nonnegative (Fb);
      Float_Lemmas.Lemma_Rounding_Error_Add (Fa, Profile.Coast);
      Float_Lemmas.Lemma_Rounding_Error_Add (Fb, Fd);
      Rounding.Lemma_Same (Total_Time (Profile), Fb + Fd);
   end Lemma_Durations;

   ------------------------------------------------------------------------------------------------------------------
   --  The instant which a function evaluates
   ------------------------------------------------------------------------------------------------------------------

   function Evaluated_Part
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Profile_Part
   is (if T <= Total_Time (Profile.Accel)
       then Speeding_Up
       elsif T < Total_Time (Profile.Accel) + Profile.Coast
       then Coasting
       else Slowing_Down)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  The part which the comparisons of the functions find the time in.

   function Evaluated_Time
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Real
   is (case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  => Evaluation_Bounds.Exact_Time (Profile.Accel, T),
         when Coasting     =>
           Coast_Offset (Exact_Time (Profile, T), Evaluation_Bounds.Exact_Duration (Profile.Accel), R (Profile.Coast)),
         when Slowing_Down => Evaluation_Bounds.Exact_Time (Profile.Decel, Decel_Time (Profile, T)))
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  The time into that part which the function of the ramp is evaluated at, or for the coast, where nothing
   --  depends on the time, the one nearest to the time which the argument denotes.

   function Evaluated_Stage
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Stage_Index
   is (case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  =>
           Continuity.Stage_Of
             (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel,
              Evaluated_Time (Profile, T, Max_Crackle, Start_Vel)),
         when Coasting     => 1,
         when Slowing_Down =>
           Continuity.Stage_Of
             (Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel,
              Evaluated_Time (Profile, T, Max_Crackle, Start_Vel)))
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);

   function Evaluated_Offset
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Real
   is (case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  =>
           Continuity.Offset_Of
             (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel,
              Evaluated_Time (Profile, T, Max_Crackle, Start_Vel)),
         when Coasting     => Evaluated_Time (Profile, T, Max_Crackle, Start_Vel),
         when Slowing_Down =>
           Continuity.Offset_Of
             (Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel,
              Evaluated_Time (Profile, T, Max_Crackle, Start_Vel)))
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  The stage of that time and the time into the stage.

   function Is_Evaluated
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (In_Part
         (Exact_Profile (Profile, Max_Crackle, Start_Vel),
          Evaluated_Part (Profile, T, Max_Crackle, Start_Vel),
          Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
          Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel))
       and then
         abs (Time_Of
                (Exact_Profile (Profile, Max_Crackle, Start_Vel),
                 Evaluated_Part (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel))
              - Exact_Time (Profile, T))
         <= Time_Slack * Exact_Duration (Profile) + Time_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  The instant evaluated is an instant of the exact profile, close in time to the one which the argument
   --  denotes.

   procedure Lemma_Evaluated_Accel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Speeding_Up,
     Post =>
       Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
       and then
         Continuity.Time_Of
           (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel,
            Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
            Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel))
         = Evaluation_Bounds.Exact_Time (Profile.Accel, T)
   is
      P  : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      W  : constant Real := Exact_Duration (Profile);
      Fa : constant Time := Total_Time (Profile.Accel);
      Ta : constant Real := Evaluation_Bounds.Exact_Time (Profile.Accel, T);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Durations (Profile, Max_Crackle, Start_Vel);
      Rounding.Lemma_Nonnegative (T);
      Rounding.Lemma_Order (T, Fa);
      pragma Assert (Ta = Least (R (T), Da));
      pragma Assert (Exact_Time (Profile, T) = Least (R (T), W));
      pragma Assert (Evaluated_Time (Profile, T, Max_Crackle, Start_Vel) = Ta);
      Continuity.Lemma_Stage_Of (P.Accel, Ta);
      Lemma_Time_1 (R (T), R (Fa), Da, W);
   end Lemma_Evaluated_Accel;

   procedure Lemma_Evaluated_Coast (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Coasting,
     Post => Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      Dd : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      Rc : constant Real := R (Profile.Coast);
      Fa : constant Time := Total_Time (Profile.Accel);
      Fb : constant Time := Fa + Profile.Coast;
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Durations (Profile, Max_Crackle, Start_Vel);
      Rounding.Lemma_Nonnegative (T);
      Rounding.Lemma_Order (T, Fa);
      Rounding.Lemma_Order (Fb, T);
      pragma Assert (R (Fa) < R (T));
      pragma Assert (R (T) < R (Fb));
      pragma Assert (Exact_Time (Profile, T) = Least (R (T), Da + Rc + Dd));
      Lemma_Time_2 (R (T), R (Fa), R (Fb), Da, Rc, Dd);
   end Lemma_Evaluated_Coast;

   procedure Lemma_Evaluated_Decel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Slowing_Down,
     Post =>
       Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
       and then
         Continuity.Time_Of
           (Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel,
            Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
            Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel))
         = Evaluation_Bounds.Exact_Time (Profile.Decel, Decel_Time (Profile, T))
   is
      P  : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      Dd : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      Rc : constant Real := R (Profile.Coast);
      Fa : constant Time := Total_Time (Profile.Accel);
      Fd : constant Time := Total_Time (Profile.Decel);
      Fb : constant Time := Fa + Profile.Coast;
      X  : constant Time := T - Fb;
      Td : constant Real := Evaluation_Bounds.Exact_Time (Profile.Decel, Decel_Time (Profile, T));
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Durations (Profile, Max_Crackle, Start_Vel);
      Rounding.Lemma_Nonnegative (T);
      Rounding.Lemma_Order (Fb, T);
      pragma Assert (R (Fb) <= R (T));
      Rounding.Lemma_Order (T, Total_Time (Profile));
      Float_Lemmas.Lemma_Rounding_Error_Sub (T, Fb);
      pragma Assert (X >= No_Time);
      Rounding.Lemma_Nonnegative (X);
      Rounding.Lemma_Order (X, Fd);
      Rounding.Lemma_Order (Fd, X);
      pragma Assert (R (Decel_Time (Profile, T)) = Least (R (X), R (Fd)));
      pragma Assert (Td = Least (Least (R (X), R (Fd)), Dd));
      pragma Assert (Exact_Time (Profile, T) = Least (R (T), Da + Rc + Dd));
      pragma Assert (Evaluated_Time (Profile, T, Max_Crackle, Start_Vel) = Td);
      Continuity.Lemma_Stage_Of (P.Decel, Td);
      Lemma_Time_3 (R (T), R (Fa), R (Fb), R (Fd), R (X), Da, Rc, Dd);
   end Lemma_Evaluated_Decel;

   procedure Lemma_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel),
     Post => Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Is_Evaluated);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  =>
            Lemma_Evaluated_Accel (Profile, T, Max_Crackle, Start_Vel);

         when Coasting     =>
            Lemma_Evaluated_Coast (Profile, T, Max_Crackle, Start_Vel);

         when Slowing_Down =>
            Lemma_Evaluated_Decel (Profile, T, Max_Crackle, Start_Vel);
      end case;
   end Lemma_Evaluated;
   --  Whatever the comparisons find, the instant evaluated is close in time to the one meant.

   procedure Lemma_Instant (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) is
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Rounding.Lemma_Nonnegative (T);
      Lemma_Part_Of (Exact_Profile (Profile, Max_Crackle, Start_Vel), Exact_Time (Profile, T));
   end Lemma_Instant;

   ------------------------------------------------------------------------------------------------------------------
   --  From the instant evaluated to the instant meant
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Finish (F, Qe, Qt, K, Dlt, W, Eval_Bound : Real)
   with
     Pre  =>
       abs (F - Qe) <= Eval_Bound
       and then abs (Qt - Qe) <= K * Dlt
       and then K >= 0.0
       and then W >= 0.0
       and then Dlt <= Time_Slack * W + Time_Residue,
     Post => abs (F - Qt) <= Eval_Bound + Time_Slack * (K * W) + Time_Residue * K
   is
   begin
      Lemma_Product_Order (Dlt, Time_Slack * W + Time_Residue, K);
      pragma Assert (K * Dlt <= K * (Time_Slack * W + Time_Residue));
      pragma Assert (K * (Time_Slack * W + Time_Residue) = Time_Slack * (K * W) + Time_Residue * K);
   end Lemma_Finish;
   --  A value within Eval_Bound of the quantity at the instant evaluated is within that, and the rate K times the
   --  error of the time, of the quantity at the instant meant.

   procedure Lemma_Total_Bound (S, K, Cap, Eval_Slack, Eval_Residue, Slack, Residue : Real)
   with
     Pre  =>
       S >= 0.0
       and then K >= 0.0
       and then K <= Cap
       and then Eval_Slack + Time_Slack <= Slack
       and then Eval_Residue + Time_Residue * Cap <= Residue,
     Post => Eval_Slack * S + Eval_Residue + Time_Slack * S + Time_Residue * K <= Slack * S + Residue
   is
   begin
      Lemma_Product_Order (Eval_Slack + Time_Slack, Slack, S);
      pragma Assert (Time_Residue * K <= Time_Residue * Cap);
   end Lemma_Total_Bound;
   --  The two parts of a bound, in terms of the size S of the terms and of a cap of the rate.

   procedure Lemma_Rate_Caps (C, W : Real)
   with
     Pre  => abs C <= Two_P80 and then W >= 0.0 and then W <= Two_P105,
     Post =>
       abs C * W = Snap_Scale (C, W)
       and then abs C * W * W = Jerk_Scale (C, W)
       and then abs C * (W * W) * W = Acceleration_Scale (C, W)
       and then abs C * (W * W * W) * W = Speed_Scale (C, W)
       and then Snap_Scale (C, W) >= 0.0
       and then Jerk_Scale (C, W) >= 0.0
       and then Acceleration_Scale (C, W) >= 0.0
       and then Speed_Scale (C, W) >= 0.0
       and then abs C * W >= 0.0
       and then abs C * W <= Two_P185
       and then abs C * (W * W) >= 0.0
       and then abs C * (W * W) <= Two_P290
       and then abs C * (W * W * W) >= 0.0
       and then abs C * (W * W * W) <= Two_P395
       and then Speed_Scale (C, W) <= Two_P500
   is
      A : constant Real := abs C;
   begin
      Lemma_Product_Cap (W, W, Two_P105, Two_P105);
      Lemma_Product_Cap (W * W, W, Two_P105 * Two_P105, Two_P105);
      Lemma_Product_Cap (W * W * W, W, Two_P105 * Two_P105 * Two_P105, Two_P105);
      Lemma_Product_Cap (A, W, Two_P80, Two_P105);
      Lemma_Product_Cap (A, W * W, Two_P80, Two_P105 * Two_P105);
      Lemma_Product_Cap (A, W * W * W, Two_P80, Two_P105 * Two_P105 * Two_P105);
      Lemma_Product_Cap (A, W * W * W * W, Two_P80, Two_P105 * Two_P105 * Two_P105 * Two_P105);
      pragma Assert (A * W * W = A * (W * W));
      pragma Assert (A * (W * W) * W = A * (W * W * W));
      pragma Assert (A * (W * W * W) * W = A * (W * W * W * W));
   end Lemma_Rate_Caps;
   --  The rates of a profile times its duration are the sizes of the terms, and how large a rate can be.

   ------------------------------------------------------------------------------------------------------------------
   --  Snap
   ------------------------------------------------------------------------------------------------------------------

   function Snap_Is_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle) return Boolean
   is (abs (R (Snap_At_Time (Profile, T, Max_Crackle))
            - Snap_In
                (Exact_Profile (Profile, Max_Crackle, No_Velocity),
                 Evaluated_Part (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity)))
       <= Ramp_Snap_Slack * Snap_Scale (R (Max_Crackle), Exact_Duration (Profile)) + Ramp_Snap_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity);
   --  What the function returns is within the bound of a ramp of the exact profile at the instant evaluated.

   procedure Lemma_Snap_Accel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Speeding_Up,
     Post => Snap_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F  : constant Snap := Snap_At_Time (Profile, T, Max_Crackle);
      G  : constant Snap := Snap_At_Time (Profile.Accel, T, Max_Crackle);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Accel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Snap_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, T, Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Accel, T, Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Snap_Error (Profile.Accel, T, Max_Crackle, ES, EO);
      Lemma_Scales (R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Profile.Accel), Exact_Duration (Profile));
   end Lemma_Snap_Accel;

   procedure Lemma_Snap_Coast (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Coasting,
     Post => Snap_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F : constant Snap := Snap_At_Time (Profile, T, Max_Crackle);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      pragma Assert (Snap_Is_Selected (Profile, T, Max_Crackle, F));
      Rounding.Lemma_Same (F, 0.0);
      pragma Assert (R (F) = 0.0);
      Lemma_Scales (R (Max_Crackle), 0.0, Exact_Duration (Profile));
   end Lemma_Snap_Coast;

   procedure Lemma_Snap_Decel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Slowing_Down,
     Post => Snap_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F   : constant Snap := Snap_At_Time (Profile, T, Max_Crackle);
      DTF : constant Time := Decel_Time (Profile, T);
      G   : constant Snap := Snap_At_Time (Profile.Decel, DTF, -Max_Crackle);
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      RD  : constant Ramp := To_Ramp (Profile.Decel, -Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      Dd  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      W   : constant Real := Exact_Duration (Profile);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Decel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Snap_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      Lemma_Negation (Max_Crackle);
      pragma Assert (Same_But_Speed (RD, P.Decel));
      Lemma_Same_Stages (RD, P.Decel, ES, EO);
      Lemma_Speed_Offset (RD, P.Decel, ES, EO);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Decel, DTF, -Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Decel, DTF, -Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Snap_Error (Profile.Decel, DTF, -Max_Crackle, ES, EO);
      pragma Assert (abs R (-Max_Crackle) = abs R (Max_Crackle));
      pragma Assert (Snap_Scale (R (-Max_Crackle), Dd) = Snap_Scale (R (Max_Crackle), Dd));
      Lemma_Scales (R (Max_Crackle), Dd, W);
      pragma
        Assert
          (abs (R (G) - State_In (RD, ES, EO).Snap)
           <= Ramp_Snap_Slack * Snap_Scale (R (-Max_Crackle), Dd) + Ramp_Snap_Residue);
      pragma Assert (State_In (RD, ES, EO).Snap = State_In (P.Decel, ES, EO).Snap);
      pragma Assert (Snap_In (P, Slowing_Down, ES, EO) = State_In (P.Decel, ES, EO).Snap);
      pragma
        Assert
          (abs (R (F) - Snap_In (P, Slowing_Down, ES, EO))
           <= Ramp_Snap_Slack * Snap_Scale (R (Max_Crackle), W) + Ramp_Snap_Residue);
   end Lemma_Snap_Decel;

   procedure Lemma_Snap_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity), Post => Snap_Is_Evaluated (Profile, T, Max_Crackle)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Snap_Is_Evaluated);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) is
         when Speeding_Up  =>
            Lemma_Snap_Accel (Profile, T, Max_Crackle);

         when Coasting     =>
            Lemma_Snap_Coast (Profile, T, Max_Crackle);

         when Slowing_Down =>
            Lemma_Snap_Decel (Profile, T, Max_Crackle);
      end case;
   end Lemma_Snap_Evaluated;

   procedure Lemma_Snap_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      W   : constant Real := Exact_Duration (Profile);
      EP  : constant Profile_Part := Evaluated_Part (Profile, T, Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      F   : constant Real := R (Snap_At_Time (Profile, T, Max_Crackle));
      Qe  : constant Real := Snap_In (P, EP, ES, EO);
      Qt  : constant Real := Snap_In (P, Part, Stage, DT);
      K   : constant Real := Snap_Rate (P);
      S   : constant Real := Snap_Scale (R (Max_Crackle), W);
      Dlt : constant Real := abs (Time_Of (P, Part, Stage, DT) - Time_Of (P, EP, ES, EO));
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated (Profile, T, Max_Crackle, No_Velocity);
      Lemma_Snap_Evaluated (Profile, T, Max_Crackle);
      Lemma_Rates (P);
      Lemma_Lipschitz (P, EP, ES, EO, Part, Stage, DT);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      pragma Assert (abs (F - Qe) <= Ramp_Snap_Slack * S + Ramp_Snap_Residue);
      pragma Assert (abs (Qt - Qe) <= K * Dlt);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      Lemma_Finish (F, Qe, Qt, K, Dlt, W, Ramp_Snap_Slack * S + Ramp_Snap_Residue);
      pragma Assert (K = abs R (Max_Crackle));
      pragma Assert (K * W = S);
      pragma Assert (K <= Two_P80);
      Lemma_Total_Bound
        (S            => S,
         K            => K,
         Cap          => Two_P80,
         Eval_Slack   => Ramp_Snap_Slack,
         Eval_Residue => Ramp_Snap_Residue,
         Slack        => Snap_Slack,
         Residue      => Snap_Residue);
   end Lemma_Snap_Error;

   ------------------------------------------------------------------------------------------------------------------
   --  Jerk
   ------------------------------------------------------------------------------------------------------------------

   function Jerk_Is_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle) return Boolean
   is (abs (R (Jerk_At_Time (Profile, T, Max_Crackle))
            - Jerk_In
                (Exact_Profile (Profile, Max_Crackle, No_Velocity),
                 Evaluated_Part (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity)))
       <= Ramp_Jerk_Slack * Jerk_Scale (R (Max_Crackle), Exact_Duration (Profile)) + Ramp_Jerk_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity);
   --  What the function returns is within the bound of a ramp of the exact profile at the instant evaluated.

   procedure Lemma_Jerk_Accel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Speeding_Up,
     Post => Jerk_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F  : constant Jerk := Jerk_At_Time (Profile, T, Max_Crackle);
      G  : constant Jerk := Jerk_At_Time (Profile.Accel, T, Max_Crackle);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Accel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Jerk_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, T, Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Accel, T, Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Jerk_Error (Profile.Accel, T, Max_Crackle, ES, EO);
      Lemma_Scales (R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Profile.Accel), Exact_Duration (Profile));
   end Lemma_Jerk_Accel;

   procedure Lemma_Jerk_Coast (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Coasting,
     Post => Jerk_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F : constant Jerk := Jerk_At_Time (Profile, T, Max_Crackle);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      pragma Assert (Jerk_Is_Selected (Profile, T, Max_Crackle, F));
      Rounding.Lemma_Same (F, 0.0);
      pragma Assert (R (F) = 0.0);
      Lemma_Scales (R (Max_Crackle), 0.0, Exact_Duration (Profile));
   end Lemma_Jerk_Coast;

   procedure Lemma_Jerk_Decel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Slowing_Down,
     Post => Jerk_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F   : constant Jerk := Jerk_At_Time (Profile, T, Max_Crackle);
      DTF : constant Time := Decel_Time (Profile, T);
      G   : constant Jerk := Jerk_At_Time (Profile.Decel, DTF, -Max_Crackle);
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      RD  : constant Ramp := To_Ramp (Profile.Decel, -Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      Dd  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      W   : constant Real := Exact_Duration (Profile);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Decel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Jerk_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      Lemma_Negation (Max_Crackle);
      pragma Assert (Same_But_Speed (RD, P.Decel));
      Lemma_Same_Stages (RD, P.Decel, ES, EO);
      Lemma_Speed_Offset (RD, P.Decel, ES, EO);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Decel, DTF, -Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Decel, DTF, -Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Jerk_Error (Profile.Decel, DTF, -Max_Crackle, ES, EO);
      pragma Assert (abs R (-Max_Crackle) = abs R (Max_Crackle));
      pragma Assert (Jerk_Scale (R (-Max_Crackle), Dd) = Jerk_Scale (R (Max_Crackle), Dd));
      Lemma_Scales (R (Max_Crackle), Dd, W);
      pragma
        Assert
          (abs (R (G) - State_In (RD, ES, EO).Jerk)
           <= Ramp_Jerk_Slack * Jerk_Scale (R (-Max_Crackle), Dd) + Ramp_Jerk_Residue);
      pragma Assert (State_In (RD, ES, EO).Jerk = State_In (P.Decel, ES, EO).Jerk);
      pragma Assert (Jerk_In (P, Slowing_Down, ES, EO) = State_In (P.Decel, ES, EO).Jerk);
      pragma
        Assert
          (abs (R (F) - Jerk_In (P, Slowing_Down, ES, EO))
           <= Ramp_Jerk_Slack * Jerk_Scale (R (Max_Crackle), W) + Ramp_Jerk_Residue);
   end Lemma_Jerk_Decel;

   procedure Lemma_Jerk_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity), Post => Jerk_Is_Evaluated (Profile, T, Max_Crackle)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Jerk_Is_Evaluated);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) is
         when Speeding_Up  =>
            Lemma_Jerk_Accel (Profile, T, Max_Crackle);

         when Coasting     =>
            Lemma_Jerk_Coast (Profile, T, Max_Crackle);

         when Slowing_Down =>
            Lemma_Jerk_Decel (Profile, T, Max_Crackle);
      end case;
   end Lemma_Jerk_Evaluated;

   procedure Lemma_Jerk_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      W   : constant Real := Exact_Duration (Profile);
      EP  : constant Profile_Part := Evaluated_Part (Profile, T, Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      F   : constant Real := R (Jerk_At_Time (Profile, T, Max_Crackle));
      Qe  : constant Real := Jerk_In (P, EP, ES, EO);
      Qt  : constant Real := Jerk_In (P, Part, Stage, DT);
      K   : constant Real := Jerk_Rate (P);
      S   : constant Real := Jerk_Scale (R (Max_Crackle), W);
      Dlt : constant Real := abs (Time_Of (P, Part, Stage, DT) - Time_Of (P, EP, ES, EO));
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated (Profile, T, Max_Crackle, No_Velocity);
      Lemma_Jerk_Evaluated (Profile, T, Max_Crackle);
      Lemma_Rates (P);
      Lemma_Lipschitz (P, EP, ES, EO, Part, Stage, DT);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      pragma Assert (abs (F - Qe) <= Ramp_Jerk_Slack * S + Ramp_Jerk_Residue);
      pragma Assert (abs (Qt - Qe) <= K * Dlt);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      Lemma_Finish (F, Qe, Qt, K, Dlt, W, Ramp_Jerk_Slack * S + Ramp_Jerk_Residue);
      pragma Assert (K = abs R (Max_Crackle) * W);
      pragma Assert (K * W = S);
      pragma Assert (K <= Two_P185);
      Lemma_Total_Bound
        (S            => S,
         K            => K,
         Cap          => Two_P185,
         Eval_Slack   => Ramp_Jerk_Slack,
         Eval_Residue => Ramp_Jerk_Residue,
         Slack        => Jerk_Slack,
         Residue      => Jerk_Residue);
   end Lemma_Jerk_Error;

   ------------------------------------------------------------------------------------------------------------------
   --  Acceleration
   ------------------------------------------------------------------------------------------------------------------

   function Acceleration_Is_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle) return Boolean
   is (abs (R (Acceleration_At_Time (Profile, T, Max_Crackle))
            - Acceleration_In
                (Exact_Profile (Profile, Max_Crackle, No_Velocity),
                 Evaluated_Part (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity),
                 Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity)))
       <= Ramp_Acceleration_Slack
          * Acceleration_Scale (R (Max_Crackle), Exact_Duration (Profile))
          + Ramp_Acceleration_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity);
   --  What the function returns is within the bound of a ramp of the exact profile at the instant evaluated.

   procedure Lemma_Acceleration_Accel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Speeding_Up,
     Post => Acceleration_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F  : constant Acceleration := Acceleration_At_Time (Profile, T, Max_Crackle);
      G  : constant Acceleration := Acceleration_At_Time (Profile.Accel, T, Max_Crackle);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Accel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Acceleration_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, T, Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Accel, T, Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Acceleration_Error (Profile.Accel, T, Max_Crackle, ES, EO);
      Lemma_Scales (R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Profile.Accel), Exact_Duration (Profile));
   end Lemma_Acceleration_Accel;

   procedure Lemma_Acceleration_Coast (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Coasting,
     Post => Acceleration_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F : constant Acceleration := Acceleration_At_Time (Profile, T, Max_Crackle);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      pragma Assert (Acceleration_Is_Selected (Profile, T, Max_Crackle, F));
      Rounding.Lemma_Same (F, 0.0);
      pragma Assert (R (F) = 0.0);
      Lemma_Scales (R (Max_Crackle), 0.0, Exact_Duration (Profile));
   end Lemma_Acceleration_Coast;

   procedure Lemma_Acceleration_Decel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, No_Velocity)
       and then Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) = Slowing_Down,
     Post => Acceleration_Is_Evaluated (Profile, T, Max_Crackle)
   is
      F   : constant Acceleration := Acceleration_At_Time (Profile, T, Max_Crackle);
      DTF : constant Time := Decel_Time (Profile, T);
      G   : constant Acceleration := Acceleration_At_Time (Profile.Decel, DTF, -Max_Crackle);
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      RD  : constant Ramp := To_Ramp (Profile.Decel, -Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      Dd  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      W   : constant Real := Exact_Duration (Profile);
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated_Decel (Profile, T, Max_Crackle, No_Velocity);
      pragma Assert (Acceleration_Is_Selected (Profile, T, Max_Crackle, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      Lemma_Negation (Max_Crackle);
      pragma Assert (Same_But_Speed (RD, P.Decel));
      Lemma_Same_Stages (RD, P.Decel, ES, EO);
      Lemma_Speed_Offset (RD, P.Decel, ES, EO);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Decel, DTF, -Max_Crackle, No_Velocity));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Decel, DTF, -Max_Crackle, No_Velocity, ES, EO));
      Evaluation_Bounds.Lemma_Acceleration_Error (Profile.Decel, DTF, -Max_Crackle, ES, EO);
      pragma Assert (abs R (-Max_Crackle) = abs R (Max_Crackle));
      pragma Assert (Acceleration_Scale (R (-Max_Crackle), Dd) = Acceleration_Scale (R (Max_Crackle), Dd));
      Lemma_Scales (R (Max_Crackle), Dd, W);
      pragma
        Assert
          (abs (R (G) - State_In (RD, ES, EO).Accel)
           <= Ramp_Acceleration_Slack * Acceleration_Scale (R (-Max_Crackle), Dd) + Ramp_Acceleration_Residue);
      pragma Assert (State_In (RD, ES, EO).Accel = State_In (P.Decel, ES, EO).Accel);
      pragma Assert (Acceleration_In (P, Slowing_Down, ES, EO) = State_In (P.Decel, ES, EO).Accel);
      pragma
        Assert
          (abs (R (F) - Acceleration_In (P, Slowing_Down, ES, EO))
           <= Ramp_Acceleration_Slack * Acceleration_Scale (R (Max_Crackle), W) + Ramp_Acceleration_Residue);
   end Lemma_Acceleration_Decel;

   procedure Lemma_Acceleration_Evaluated (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle)
   with
     Pre  => Can_Evaluate (Profile, T, Max_Crackle, No_Velocity),
     Post => Acceleration_Is_Evaluated (Profile, T, Max_Crackle)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Acceleration_Is_Evaluated);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, No_Velocity) is
         when Speeding_Up  =>
            Lemma_Acceleration_Accel (Profile, T, Max_Crackle);

         when Coasting     =>
            Lemma_Acceleration_Coast (Profile, T, Max_Crackle);

         when Slowing_Down =>
            Lemma_Acceleration_Decel (Profile, T, Max_Crackle);
      end case;
   end Lemma_Acceleration_Evaluated;

   procedure Lemma_Acceleration_Error
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Part : Profile_Part; Stage : Stage_Index; DT : Real)
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, No_Velocity);
      W   : constant Real := Exact_Duration (Profile);
      EP  : constant Profile_Part := Evaluated_Part (Profile, T, Max_Crackle, No_Velocity);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, No_Velocity);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, No_Velocity);
      F   : constant Real := R (Acceleration_At_Time (Profile, T, Max_Crackle));
      Qe  : constant Real := Acceleration_In (P, EP, ES, EO);
      Qt  : constant Real := Acceleration_In (P, Part, Stage, DT);
      K   : constant Real := Acceleration_Rate (P);
      S   : constant Real := Acceleration_Scale (R (Max_Crackle), W);
      Dlt : constant Real := abs (Time_Of (P, Part, Stage, DT) - Time_Of (P, EP, ES, EO));
   begin
      Lemma_Model (Profile, Max_Crackle, No_Velocity);
      Lemma_Evaluated (Profile, T, Max_Crackle, No_Velocity);
      Lemma_Acceleration_Evaluated (Profile, T, Max_Crackle);
      Lemma_Rates (P);
      Lemma_Lipschitz (P, EP, ES, EO, Part, Stage, DT);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      pragma Assert (abs (F - Qe) <= Ramp_Acceleration_Slack * S + Ramp_Acceleration_Residue);
      pragma Assert (abs (Qt - Qe) <= K * Dlt);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      Lemma_Finish (F, Qe, Qt, K, Dlt, W, Ramp_Acceleration_Slack * S + Ramp_Acceleration_Residue);
      pragma Assert (K = abs R (Max_Crackle) * (W * W));
      pragma Assert (K * W = S);
      pragma Assert (K <= Two_P290);
      Lemma_Total_Bound
        (S            => S,
         K            => K,
         Cap          => Two_P290,
         Eval_Slack   => Ramp_Acceleration_Slack,
         Eval_Residue => Ramp_Acceleration_Residue,
         Slack        => Acceleration_Slack,
         Residue      => Acceleration_Residue);
   end Lemma_Acceleration_Error;

   ------------------------------------------------------------------------------------------------------------------
   --  Velocity
   --
   --  The speed of the coast is the velocity of the acceleration ramp at its rounded duration, and the deceleration
   --  ramp is evaluated from that speed. So the error of that speed is in every velocity of the coast and of the
   --  deceleration ramp, besides the error of the function of a ramp, whose bound is relative to the speed which the
   --  ramp starts at.
   ------------------------------------------------------------------------------------------------------------------

   Middle_Slack   : constant := Ramp_Velocity_Slack + Time_Slack;
   Middle_Residue : constant := 2.0**(-629);
   --  How far the speed of the coast as evaluated is from the exact one.

   Evaluated_Slack   : constant := 13.0 * 2.0**(-38);
   Evaluated_Residue : constant := 7.0 * 2.0**(-631);
   --  How far a velocity as evaluated is from the exact one at the instant evaluated: three and a quarter times
   --  the slack of a ramp, which covers that of the ramp twice and that of the speed of the coast once.

   procedure Lemma_Fourth_Cap (C, D : Real)
   with
     Pre  => abs C <= Two_P80 and then D >= 0.0 and then D <= Two_P104,
     Post => Speed_Scale (C, D) >= 0.0 and then Speed_Scale (C, D) <= Two_P496
   is
   begin
      Lemma_Product_Cap (D, D, Two_P104, Two_P104);
      Lemma_Product_Cap (D * D, D, Two_P104 * Two_P104, Two_P104);
      Lemma_Product_Cap (D * D * D, D, Two_P104 * Two_P104 * Two_P104, Two_P104);
      Lemma_Product_Cap (abs C, D * D * D * D, Two_P80, Two_P104 * Two_P104 * Two_P104 * Two_P104);
   end Lemma_Fourth_Cap;
   --  The largest change of speed of a ramp for which the rounding is bounded.

   procedure Lemma_Middle_Bound (Err, Sv, S4, Kv : Real)
   with
     Pre  =>
       Err <= Ramp_Velocity_Slack * Sv + Ramp_Velocity_Residue + Time_Slack * S4 + Time_Residue * Kv
       and then S4 >= 0.0
       and then S4 <= Sv
       and then Kv >= 0.0
       and then Kv <= Two_P395,
     Post => Err <= Middle_Slack * Sv + Middle_Residue
   is
   begin
      pragma Assert (Time_Slack * S4 <= Time_Slack * Sv);
      pragma Assert (Time_Residue * Kv <= Time_Residue * Two_P395);
   end Lemma_Middle_Bound;

   procedure Lemma_Middle_Magnitude (Rm, Peak, V0, G, Sv, Err : Real)
   with
     Pre  =>
       abs (Rm - Peak) <= Err
       and then Err <= Middle_Slack * Sv + Middle_Residue
       and then abs Peak <= V0 + G
       and then V0 >= 0.0
       and then V0 <= Two_P100
       and then G >= 0.0
       and then G <= Two_P496
       and then Sv >= 0.0
       and then Sv <= Two_P501,
     Post => abs Rm <= Two_P497
   is
   begin
      pragma Assert (Middle_Slack * Sv <= Middle_Slack * Two_P501);
      pragma Assert (abs Rm <= V0 + G + Err);
   end Lemma_Middle_Magnitude;

   function Middle_Is_Near (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (abs (R (Middle_Speed (Profile, Max_Crackle, Start_Vel))
            - Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel.Vs)
       <= Middle_Slack * Velocity_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile)) + Middle_Residue)
   with Pre => Is_Bounded (Profile, Max_Crackle, Start_Vel);
   --  The speed of the coast as evaluated is close to the speed which the exact acceleration ramp ends at.

   procedure Lemma_Middle_Speed (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       Middle_Is_Near (Profile, Max_Crackle, Start_Vel)
       and then abs R (Middle_Speed (Profile, Max_Crackle, Start_Vel)) <= Two_P497
       and then abs Middle_Speed (Profile, Max_Crackle, Start_Vel) <= Rounding_Velocity_Max
   is
      P    : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      Fa   : constant Time := Total_Time (Profile.Accel);
      M    : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
      Da   : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      W    : constant Real := Exact_Duration (Profile);
      Tm   : constant Real := Evaluation_Bounds.Exact_Time (Profile.Accel, Fa);
      Sm   : constant Stage_Index := Continuity.Stage_Of (P.Accel, Tm);
      Om   : constant Real := Continuity.Offset_Of (P.Accel, Tm);
      Qm   : constant Real := State_In (P.Accel, Sm, Om).Vel;
      Peak : constant Real := P.Decel.Vs;
      Sv   : constant Real := Velocity_Scale (R (Start_Vel), R (Max_Crackle), W);
      S4   : constant Real := Speed_Scale (R (Max_Crackle), W);
      Kv   : constant Real := Velocity_Rate (P);
      Dlt  : constant Real := abs (Time_Of (P, Coasting, 1, 0.0) - Time_Of (P, Speeding_Up, Sm, Om));
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Total (Profile.Accel);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, Fa, Max_Crackle, Start_Vel));
      Evaluation_Bounds.Lemma_Instant (Profile.Accel, Fa, Max_Crackle, Start_Vel);
      Evaluation_Bounds.Lemma_Velocity_Error (Profile.Accel, Fa, Max_Crackle, Start_Vel, Sm, Om);
      Lemma_Scales (R (Max_Crackle), Da, W);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      pragma
        Assert
          (abs (R (M) - Qm)
           <= Ramp_Velocity_Slack * Velocity_Scale (R (Start_Vel), R (Max_Crackle), Da) + Ramp_Velocity_Residue);
      pragma Assert (abs (R (M) - Qm) <= Ramp_Velocity_Slack * Sv + Ramp_Velocity_Residue);
      Lemma_Rates (P);
      Lemma_Lipschitz (P, Speeding_Up, Sm, Om, Coasting, 1, 0.0);
      pragma Assert (Time_Of (P, Speeding_Up, Sm, Om) = Tm);
      pragma Assert (Time_Of (P, Coasting, 1, 0.0) = Da);
      pragma Assert (Dlt <= Boundary_Slack * Da + Boundary_Residue);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      pragma Assert (abs (Peak - Qm) <= Kv * Dlt);
      Lemma_Finish (R (M), Qm, Peak, Kv, Dlt, W, Ramp_Velocity_Slack * Sv + Ramp_Velocity_Residue);
      pragma Assert (Kv * W = S4);
      Lemma_Middle_Bound (abs (R (M) - Peak), Sv, S4, Kv);

      Lemma_Peak_Size (Profile, Max_Crackle, Start_Vel);
      Lemma_Fourth_Cap (R (Max_Crackle), Da);
      pragma Assert (abs Peak <= abs R (Start_Vel) + Speed_Scale (R (Max_Crackle), Da));
      pragma Assert (Sv <= Two_P501);
      Lemma_Middle_Magnitude
        (R (M), Peak, abs R (Start_Vel), Speed_Scale (R (Max_Crackle), Da), Sv, abs (R (M) - Peak));
      Lemma_Caps;
      Rounding.Lemma_Magnitude (M);
      Rounding.Lemma_Order (abs M, Rounding_Velocity_Max);
   end Lemma_Middle_Speed;

   function Velocity_Is_Evaluated
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (abs (R (Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - Velocity_In
                (Exact_Profile (Profile, Max_Crackle, Start_Vel),
                 Evaluated_Part (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       <= Evaluated_Slack
          * Velocity_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile))
          + Evaluated_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);

   procedure Lemma_Velocity_Accel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Speeding_Up,
     Post => Velocity_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      F  : constant Velocity := Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel);
      G  : constant Velocity := Velocity_At_Time (Profile.Accel, T, Max_Crackle, Start_Vel);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated_Accel (Profile, T, Max_Crackle, Start_Vel);
      pragma Assert (Velocity_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, T, Max_Crackle, Start_Vel));
      pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Accel, T, Max_Crackle, Start_Vel, ES, EO));
      Evaluation_Bounds.Lemma_Velocity_Error (Profile.Accel, T, Max_Crackle, Start_Vel, ES, EO);
      Lemma_Scales (R (Max_Crackle), Evaluation_Bounds.Exact_Duration (Profile.Accel), Exact_Duration (Profile));
   end Lemma_Velocity_Accel;

   procedure Lemma_Velocity_Coast (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Coasting,
     Post => Velocity_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      F : constant Velocity := Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel);
      M : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Middle_Speed (Profile, Max_Crackle, Start_Vel);
      pragma Assert (Velocity_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
      pragma Assert (F = M);
      Rounding.Lemma_Same (F, M);
      Lemma_Rate_Caps (R (Max_Crackle), Exact_Duration (Profile));
   end Lemma_Velocity_Coast;

   procedure Lemma_Decel_Bound (Rg, Qrd, Qd, Rm, Peak, V0, Ga, Gd, Sv, S4 : Real)
   with
     Pre  =>
       abs (Rg - Qrd) <= Ramp_Velocity_Slack * (abs Rm + Gd) + Ramp_Velocity_Residue
       and then Qrd - Qd = Rm - Peak
       and then abs (Rm - Peak) <= Middle_Slack * Sv + Middle_Residue
       and then abs Peak <= V0 + Ga
       and then V0 >= 0.0
       and then Ga >= 0.0
       and then Ga <= S4
       and then Gd >= 0.0
       and then Gd <= S4
       and then Sv = V0 + S4,
     Post => abs (Rg - Qd) <= Evaluated_Slack * Sv + Evaluated_Residue
   is
      Merr : constant Real := abs (Rm - Peak);
   begin
      pragma Assert (abs Rm <= V0 + Ga + Merr);
      pragma Assert (abs (Rg - Qd) <= abs (Rg - Qrd) + Merr);
      pragma
        Assert
          (abs (Rg - Qd)
           <= Ramp_Velocity_Slack * (V0 + Ga + Gd) + Ramp_Velocity_Slack * Merr + Ramp_Velocity_Residue + Merr);
      pragma Assert (V0 + Ga + Gd <= 2.0 * Sv);
      pragma Assert (Ramp_Velocity_Slack * Merr <= Ramp_Velocity_Slack * (Middle_Slack * Sv + Middle_Residue));
   end Lemma_Decel_Bound;
   --  A velocity of the deceleration ramp: Rg is what the function of the ramp returns, Qrd the velocity of the
   --  exact ramp from the speed of the coast as evaluated, Rm, and Qd that of the exact ramp from the exact speed,
   --  Peak.

   procedure Lemma_Velocity_Decel (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Slowing_Down,
     Post => Velocity_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      F   : constant Velocity := Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel);
      M   : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
      DTF : constant Time := Decel_Time (Profile, T);
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      RD  : constant Ramp := To_Ramp (Profile.Decel, -Max_Crackle, M);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      Da  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      Dd  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      W   : constant Real := Exact_Duration (Profile);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated_Decel (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Middle_Speed (Profile, Max_Crackle, Start_Vel);
      pragma Assert (abs M <= Ramp_Velocity_Max);
      declare
         G : constant Velocity := Velocity_At_Time (Profile.Decel, DTF, -Max_Crackle, M);
      begin
         pragma Assert (Velocity_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
         pragma Assert (F = G);
         Rounding.Lemma_Same (F, G);
         Lemma_Negation (Max_Crackle);
         pragma Assert (Same_But_Speed (RD, P.Decel));
         Lemma_Same_Stages (RD, P.Decel, ES, EO);
         Lemma_Speed_Offset (RD, P.Decel, ES, EO);
         pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Decel, DTF, -Max_Crackle, M));
         pragma Assert (Evaluation_Bounds.Is_Instant (Profile.Decel, DTF, -Max_Crackle, M, ES, EO));
         Evaluation_Bounds.Lemma_Velocity_Error (Profile.Decel, DTF, -Max_Crackle, M, ES, EO);
         pragma Assert (abs R (-Max_Crackle) = abs R (Max_Crackle));
         Lemma_Scales (R (Max_Crackle), Da, W);
         Lemma_Scales (R (Max_Crackle), Dd, W);
         Lemma_Peak_Size (Profile, Max_Crackle, Start_Vel);
         pragma Assert (abs P.Decel.Vs <= abs R (Start_Vel) + Speed_Scale (R (Max_Crackle), Da));
         pragma
           Assert
             (abs (R (G) - State_In (RD, ES, EO).Vel)
              <= Ramp_Velocity_Slack * (abs R (M) + Speed_Scale (R (Max_Crackle), Dd)) + Ramp_Velocity_Residue);
         Lemma_Decel_Bound
           (Rg   => R (G),
            Qrd  => State_In (RD, ES, EO).Vel,
            Qd   => State_In (P.Decel, ES, EO).Vel,
            Rm   => R (M),
            Peak => P.Decel.Vs,
            V0   => abs R (Start_Vel),
            Ga   => Speed_Scale (R (Max_Crackle), Da),
            Gd   => Speed_Scale (R (Max_Crackle), Dd),
            Sv   => Velocity_Scale (R (Start_Vel), R (Max_Crackle), W),
            S4   => Speed_Scale (R (Max_Crackle), W));
      end;
   end Lemma_Velocity_Decel;

   procedure Lemma_Velocity_Evaluated
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel),
     Post => Velocity_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Velocity_Is_Evaluated);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  =>
            Lemma_Velocity_Accel (Profile, T, Max_Crackle, Start_Vel);

         when Coasting     =>
            Lemma_Velocity_Coast (Profile, T, Max_Crackle, Start_Vel);

         when Slowing_Down =>
            Lemma_Velocity_Decel (Profile, T, Max_Crackle, Start_Vel);
      end case;
   end Lemma_Velocity_Evaluated;

   procedure Lemma_Velocity_Total (Sv, S4, K : Real)
   with
     Pre  => S4 >= 0.0 and then S4 <= Sv and then K >= 0.0 and then K <= Two_P395,
     Post =>
       Evaluated_Slack * Sv + Evaluated_Residue + Time_Slack * S4 + Time_Residue * K
       <= Velocity_Slack * Sv + Velocity_Residue
   is
   begin
      pragma Assert (Time_Slack * S4 <= Time_Slack * Sv);
      pragma Assert (Time_Residue * K <= Time_Residue * Two_P395);
   end Lemma_Velocity_Total;

   procedure Lemma_Velocity_Error
     (Profile     : Feedrate_Profile;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Part        : Profile_Part;
      Stage       : Stage_Index;
      DT          : Real)
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      W   : constant Real := Exact_Duration (Profile);
      EP  : constant Profile_Part := Evaluated_Part (Profile, T, Max_Crackle, Start_Vel);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      F   : constant Real := R (Velocity_At_Time (Profile, T, Max_Crackle, Start_Vel));
      Qe  : constant Real := Velocity_In (P, EP, ES, EO);
      Qt  : constant Real := Velocity_In (P, Part, Stage, DT);
      K   : constant Real := Velocity_Rate (P);
      Sv  : constant Real := Velocity_Scale (R (Start_Vel), R (Max_Crackle), W);
      S4  : constant Real := Speed_Scale (R (Max_Crackle), W);
      Dlt : constant Real := abs (Time_Of (P, Part, Stage, DT) - Time_Of (P, EP, ES, EO));
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Velocity_Evaluated (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Rates (P);
      Lemma_Lipschitz (P, EP, ES, EO, Part, Stage, DT);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      pragma Assert (abs (F - Qe) <= Evaluated_Slack * Sv + Evaluated_Residue);
      pragma Assert (abs (Qt - Qe) <= K * Dlt);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      Lemma_Finish (F, Qe, Qt, K, Dlt, W, Evaluated_Slack * Sv + Evaluated_Residue);
      pragma Assert (K = abs R (Max_Crackle) * (W * W * W));
      pragma Assert (K * W = S4);
      pragma Assert (K <= Two_P395);
      Lemma_Velocity_Total (Sv, S4, K);
   end Lemma_Velocity_Error;

   ------------------------------------------------------------------------------------------------------------------
   --  Distance
   --
   --  The distance of a complete profile is the sum of at most three parts. Each lemma here takes the bound of
   --  Distance_At_Time of a ramp as a hypothesis, with a slack and a residue of the caller's, and follows the
   --  rounding of the sum, the error of the speed of the coast, which the travel of the coast and of the
   --  deceleration ramp scale by their times, and the rounded duration of the acceleration ramp, at which the
   --  whole of that ramp is evaluated.
   ------------------------------------------------------------------------------------------------------------------

   AD_Slack   : constant := 2.0**(-45);
   AD_Residue : constant := 2.0**(-558);
   --  What the rounded duration of the acceleration ramp adds to the bound of the distance of the whole ramp.

   ED_Slack   : constant := 9.0 * 2.0**(-38);
   ED_Residue : constant := 2.0**(-510);
   --  What the profile adds to three times the bound of a ramp, at the instant evaluated.

   Small : constant := 2.0**(-520);
   --  More than any product of a residue and a duration or a speed of a profile for which the rounding is bounded.

   function Same (X, Y : Dimensioned_Float) return Boolean
   is (X = Y);
   --  Equality of two values whatever their dimensions.

   function Bounded_Product (X, Y : Dimensioned_Float) return Dimensioned_Float
   is (X * Y)
   with Pre => abs X <= 2#1.0#E500 and then abs Y <= 2#1.0#E166, Post => abs Bounded_Product'Result <= 2#1.0#E667;

   function Bounded_Sum (X, Y : Dimensioned_Float) return Dimensioned_Float
   is (X + Y)
   with Pre => abs X <= 2#1.0#E953 and then abs Y <= 2#1.0#E953, Post => abs Bounded_Sum'Result <= 2#1.0#E954;
   --  A product and a sum of the sizes which Distance_At_Time of a profile forms, which do not overflow.

   procedure Lemma_Abs_Product (A, B, X, Y : Real)
   with Pre => abs A <= X and then abs B <= Y, Post => abs (A * B) <= X * Y
   is
   begin
      pragma Assert (abs (A * B) = abs A * abs B);
      Lemma_Product_Cap (abs A, abs B, X, Y);
   end Lemma_Abs_Product;

   procedure Lemma_Rewrite (X, Q1, Q2, S, T1, T2, Res : Real)
   with Pre => abs (X - Q1) <= S * T1 + Res and then Q1 = Q2 and then T1 = T2, Post => abs (X - Q2) <= S * T2 + Res
   is
   begin
      null;
   end Lemma_Rewrite;
   --  A bound restated with equal terms.

   procedure Lemma_Travel_Scales (V, C, D, W : Real)
   with
     Pre  => D >= 0.0 and then D <= W,
     Post =>
       Travel_Scale (V, C, D) >= 0.0
       and then Travel_Scale (V, C, D) <= Travel_Scale (V, C, W)
       and then Travel_Scale (V, C, W) = Velocity_Scale (V, C, W) * W
       and then Velocity_Scale (V, C, D) >= 0.0
       and then Velocity_Scale (V, C, D) <= Velocity_Scale (V, C, W)
   is
   begin
      Lemma_Scales (C, D, W);
      Lemma_Product_Cap (Velocity_Scale (V, C, D), D, Velocity_Scale (V, C, W), W);
   end Lemma_Travel_Scales;
   --  The size of the terms of a distance for a shorter time is the smaller.

   ------------------------------------------------------------------------------------------------------------------
   --  The rounding of the sums
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Rounded_Two (Rf, Rad, Rmx, Pe : Real)
   with
     Pre  =>
       abs (Rf - (Rad + Rmx)) <= Epsilon * abs (Rad + Rmx) + Eta and then abs (Rmx - Pe) <= Epsilon * abs Pe + Eta,
     Post => abs (Rf - (Rad + Pe)) <= Epsilon * abs Rad + 3.0 * Epsilon * abs Pe + 3.0 * Eta
   is
   begin
      pragma Assert (abs Rmx <= abs Pe + Epsilon * abs Pe + Eta);
      pragma Assert (abs (Rad + Rmx) <= abs Rad + abs Rmx);
   end Lemma_Rounded_Two;

   procedure Lemma_Rounded_Three (Rf, Rad, Rmc, Pe, Rs, Rdd : Real)
   with
     Pre  =>
       abs (Rmc - Pe) <= Epsilon * abs Pe + Eta
       and then abs (Rs - (Rad + Rmc)) <= Epsilon * abs (Rad + Rmc) + Eta
       and then abs (Rf - (Rs + Rdd)) <= Epsilon * abs (Rs + Rdd) + Eta,
     Post =>
       abs (Rf - (Rad + Pe + Rdd)) <= 3.0 * Epsilon * abs Rad + 4.0 * Epsilon * abs Pe + Epsilon * abs Rdd + 5.0 * Eta
   is
   begin
      pragma Assert (abs Rmc <= abs Pe + Epsilon * abs Pe + Eta);
      pragma Assert (abs (Rad + Rmc) <= abs Rad + abs Rmc);
      pragma Assert (abs Rs <= abs Rad + abs Rmc + Epsilon * (abs Rad + abs Rmc) + Eta);
      pragma Assert (abs (Rs + Rdd) <= abs Rs + abs Rdd);
   end Lemma_Rounded_Three;

   procedure Lemma_Coast_Travel_Value (AD : Length; Mid : Velocity; X : Time)
   with
     Pre  =>
       abs AD <= Selected_Travel_Max and then abs Mid <= Rounding_Velocity_Max and then abs X <= Selected_Coast_Max,
     Post =>
       abs (R (Coast_Travel (AD, Mid, X)) - (R (AD) + R (Mid) * R (X)))
       <= Epsilon * abs R (AD) + 3.0 * Epsilon * abs (R (Mid) * R (X)) + 3.0 * Eta
   is
      MX : constant Dimensioned_Float := Bounded_Product (Mid, X);
   begin
      pragma Assert (Same (MX, Mid * X));
      Float_Lemmas.Lemma_Rounding_Error_Mul (Mid, X);
      Float_Lemmas.Lemma_Rounding_Error_Add (AD, Mid * X);
      Lemma_Rounded_Two (R (Coast_Travel (AD, Mid, X)), R (AD), R (Mid * X), R (Mid) * R (X));
   end Lemma_Coast_Travel_Value;
   --  The distance at a time into the coast as rounded.

   procedure Lemma_Whole_Travel_Value (AD : Length; Mid : Velocity; Coast : Time; DD : Length)
   with
     Pre  =>
       abs AD <= Selected_Travel_Max
       and then abs Mid <= Rounding_Velocity_Max
       and then Coast >= No_Time
       and then Coast <= Phase_Time_Max
       and then abs DD <= Selected_Decel_Travel_Max,
     Post =>
       abs (R (Whole_Travel (AD, Mid, Coast, DD)) - (R (AD) + R (Mid) * R (Coast) + R (DD)))
       <= 3.0 * Epsilon * abs R (AD) + 4.0 * Epsilon * abs (R (Mid) * R (Coast)) + Epsilon * abs R (DD) + 5.0 * Eta
   is
      MC : constant Dimensioned_Float := Bounded_Product (Mid, Coast);
      S  : constant Dimensioned_Float := Bounded_Sum (AD, MC);
   begin
      pragma Assert (Same (MC, Mid * Coast));
      pragma Assert (Same (S, AD + Mid * Coast));
      Float_Lemmas.Lemma_Rounding_Error_Mul (Mid, Coast);
      Float_Lemmas.Lemma_Rounding_Error_Add (AD, Mid * Coast);
      Float_Lemmas.Lemma_Rounding_Error_Add (AD + Mid * Coast, DD);
      Lemma_Rounded_Three
        (Rf  => R (Whole_Travel (AD, Mid, Coast, DD)),
         Rad => R (AD),
         Rmc => R (Mid * Coast),
         Pe  => R (Mid) * R (Coast),
         Rs  => R (AD + Mid * Coast),
         Rdd => R (DD));
   end Lemma_Whole_Travel_Value;
   --  The distance at a time of the deceleration ramp as rounded.

   ------------------------------------------------------------------------------------------------------------------
   --  What the parts before the deceleration ramp come to
   ------------------------------------------------------------------------------------------------------------------

   function Sv_Of (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity) return Real
   is (Velocity_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile)));

   function St_Of (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity) return Real
   is (Travel_Scale (R (Start_Vel), R (Max_Crackle), Exact_Duration (Profile)));
   --  The sizes of the terms of the velocity and of the distance of a profile.

   function Coast_Facts
     (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity; Slack, Residue : Real) return Boolean
   is (abs (R (Accel_Travel (Profile, Max_Crackle, Start_Vel))
            - Travel (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel))
       <= Slack * St_Of (Profile, Max_Crackle, Start_Vel) + Residue
          + AD_Slack * St_Of (Profile, Max_Crackle, Start_Vel)
          + AD_Residue
       and then
         abs Travel (Exact_Profile (Profile, Max_Crackle, Start_Vel).Accel) <= St_Of (Profile, Max_Crackle, Start_Vel)
       and then
         abs (R (Middle_Speed (Profile, Max_Crackle, Start_Vel))
              - Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel.Vs)
         <= Middle_Slack * Sv_Of (Profile, Max_Crackle, Start_Vel) + Middle_Residue
       and then abs Exact_Profile (Profile, Max_Crackle, Start_Vel).Decel.Vs <= Sv_Of (Profile, Max_Crackle, Start_Vel)
       and then abs Middle_Speed (Profile, Max_Crackle, Start_Vel) <= Rounding_Velocity_Max
       and then Sv_Of (Profile, Max_Crackle, Start_Vel) >= 0.0
       and then Sv_Of (Profile, Max_Crackle, Start_Vel) <= Two_P501
       and then
         St_Of (Profile, Max_Crackle, Start_Vel) = Sv_Of (Profile, Max_Crackle, Start_Vel) * Exact_Duration (Profile)
       and then
         Distance_Rate (Exact_Profile (Profile, Max_Crackle, Start_Vel))
         <= 2.0 * Sv_Of (Profile, Max_Crackle, Start_Vel))
   with Pre => Is_Bounded (Profile, Max_Crackle, Start_Vel);
   --  The whole acceleration ramp and the speed of the coast, as evaluated, against the exact ones.

   procedure Lemma_Coast_Facts
     (Profile : Feedrate_Profile; Max_Crackle : Crackle; Start_Vel : Velocity; Slack, Residue : Real)
   with
     Pre  =>
       Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then
         Ramp_Distance_Is_Near (Profile.Accel, Total_Time (Profile.Accel), Max_Crackle, Start_Vel, Slack, Residue),
     Post => Coast_Facts (Profile, Max_Crackle, Start_Vel, Slack, Residue)
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      A   : constant Ramp := To_Ramp (Profile.Accel, Max_Crackle, Start_Vel);
      Fa  : constant Time := Total_Time (Profile.Accel);
      Da  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      W   : constant Real := Exact_Duration (Profile);
      Sv  : constant Real := Sv_Of (Profile, Max_Crackle, Start_Vel);
      St  : constant Real := St_Of (Profile, Max_Crackle, Start_Vel);
      Sd  : constant Real := Travel_Scale (R (Start_Vel), R (Max_Crackle), Da);
      Tm  : constant Real := Evaluation_Bounds.Exact_Time (Profile.Accel, Fa);
      Sm  : constant Stage_Index := Continuity.Stage_Of (A, Tm);
      Om  : constant Real := Continuity.Offset_Of (A, Tm);
      Qm  : constant Real := State_In (A, Sm, Om).Dist;
      Tra : constant Real := Travel (A);
      Rad : constant Real := R (Accel_Travel (Profile, Max_Crackle, Start_Vel));
      K   : constant Real := Distance_Rate (P);
      Dlt : constant Real := abs (Time_Of (P, Coasting, 1, 0.0) - Time_Of (P, Speeding_Up, Sm, Om));
      Eb  : constant Real := Boundary_Slack * W + Boundary_Residue;
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Total (Profile.Accel);
      Lemma_Middle_Speed (Profile, Max_Crackle, Start_Vel);
      Lemma_Peak_Size (Profile, Max_Crackle, Start_Vel);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      Lemma_Travel_Scales (R (Start_Vel), R (Max_Crackle), Da, W);
      pragma Assert (Sv <= Two_P501);
      pragma Assert (K <= 2.0 * Sv);
      pragma Assert (abs P.Decel.Vs <= Sv);

      pragma Assert (Evaluation_Bounds.Can_Evaluate (Profile.Accel, Fa, Max_Crackle, Start_Vel));
      Evaluation_Bounds.Lemma_Instant (Profile.Accel, Fa, Max_Crackle, Start_Vel);
      pragma Assert (Continuity.State_At (A, Tm).Dist = Qm);
      pragma Assert (abs (Rad - Qm) <= Slack * Sd + Residue);
      Lemma_Product_Order (Sd, St, Slack);
      pragma Assert (abs (Rad - Qm) <= Slack * St + Residue);

      Lemma_Distance_Lipschitz (P, Speeding_Up, Sm, Om, Coasting, 1, 0.0);
      pragma Assert (Distance_In (P, Coasting, 1, 0.0) = Tra);
      pragma Assert (Distance_In (P, Speeding_Up, Sm, Om) = Qm);
      pragma Assert (Time_Of (P, Speeding_Up, Sm, Om) = Tm);
      pragma Assert (Time_Of (P, Coasting, 1, 0.0) = Da);
      pragma Assert (Dlt <= Boundary_Slack * Da + Boundary_Residue);
      pragma Assert (Dlt <= Eb);
      Lemma_Product_Cap (K, Dlt, 2.0 * Sv, Eb);
      pragma Assert (2.0 * Sv * Eb = 2.0 * Boundary_Slack * St + 2.0 * Boundary_Residue * Sv);
      pragma Assert (abs (Tra - Qm) <= AD_Slack * St + AD_Residue);

      Continuity.Lemma_Peaks (A);
      pragma Assert (abs (A.Vs + Velocity_Gain (A) / 2.0) <= Velocity_Scale (R (Start_Vel), R (Max_Crackle), Da));
      Lemma_Abs_Product (A.Vs + Velocity_Gain (A) / 2.0, Da, Velocity_Scale (R (Start_Vel), R (Max_Crackle), Da), Da);
      pragma Assert (Total_Time (A) = Da);
      pragma Assert (Tra = (A.Vs + Velocity_Gain (A) / 2.0) * Da);
      pragma Assert (Sd = Velocity_Scale (R (Start_Vel), R (Max_Crackle), Da) * Da);
      pragma Assert (abs Tra <= Sd);
   end Lemma_Coast_Facts;

   ------------------------------------------------------------------------------------------------------------------
   --  The three cases of the comparisons
   ------------------------------------------------------------------------------------------------------------------

   function Travel_Is_Evaluated
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
      return Boolean
   is (abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - Distance_In
                (Exact_Profile (Profile, Max_Crackle, Start_Vel),
                 Evaluated_Part (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
                 Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       <= 3.0 * Slack * St_Of (Profile, Max_Crackle, Start_Vel) + 3.0 * Residue
          + ED_Slack * St_Of (Profile, Max_Crackle, Start_Vel)
          + ED_Residue)
   with Pre => Can_Evaluate (Profile, T, Max_Crackle, Start_Vel);
   --  What the function returns is close to the distance of the exact profile at the instant evaluated.

   procedure Lemma_Travel_Accel
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Speeding_Up
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then Ramp_Distance_Is_Near (Profile.Accel, T, Max_Crackle, Start_Vel, Slack, Residue),
     Post => Travel_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel, Slack, Residue)
   is
      F  : constant Length := Distance_At_Time (Profile, T, Max_Crackle, Start_Vel);
      G  : constant Length := Distance_At_Time (Profile.Accel, T, Max_Crackle, Start_Vel);
      P  : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      W  : constant Real := Exact_Duration (Profile);
      St : constant Real := St_Of (Profile, Max_Crackle, Start_Vel);
      Sd : constant Real := Travel_Scale (R (Start_Vel), R (Max_Crackle), Da);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated_Accel (Profile, T, Max_Crackle, Start_Vel);
      pragma Assert (Distance_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
      pragma Assert (F = G);
      Rounding.Lemma_Same (F, G);
      Lemma_Travel_Scales (R (Start_Vel), R (Max_Crackle), Da, W);
      Lemma_Product_Order (Sd, St, Slack);
      Lemma_Product_Sign (Slack, St);
      pragma
        Assert
          (Continuity.State_At (P.Accel, Evaluation_Bounds.Exact_Time (Profile.Accel, T)).Dist
           = Distance_In (P, Speeding_Up, ES, EO));
      pragma Assert (abs (R (G) - Distance_In (P, Speeding_Up, ES, EO)) <= Slack * Sd + Residue);
      pragma Assert (abs (R (F) - Distance_In (P, Speeding_Up, ES, EO)) <= Slack * St + Residue);
   end Lemma_Travel_Accel;

   procedure Lemma_Coast_Time (Ft, Fa, Fb, Xr, Da, Rc, Dd : Real)
   with
     Pre  =>
       Da >= 0.0
       and then Rc >= 0.0
       and then Dd >= 0.0
       and then Fa >= 0.0
       and then Fa < Ft
       and then Ft < Fb
       and then abs (Fa - Da) <= Boundary_Slack * Da + Boundary_Residue
       and then abs (Fb - (Fa + Rc)) <= Epsilon * (Fa + Rc) + Eta
       and then Xr >= 0.0
       and then abs (Xr - (Ft - Fa)) <= Epsilon * (Ft - Fa) + Eta,
     Post =>
       abs (Xr - Coast_Offset (Least (Ft, Da + Rc + Dd), Da, Rc)) <= 3.0 * (Time_Slack * (Da + Rc + Dd) + Time_Residue)
   is
      Se : constant Real := Least (Ft, Da + Rc + Dd);
   begin
      pragma Assert (Fa <= Da + Boundary_Slack * Da + Boundary_Residue);
      pragma Assert (Fa >= Da - Boundary_Slack * Da - Boundary_Residue);
      pragma Assert (Fb <= Fa + Rc + Epsilon * (Fa + Rc) + Eta);
      pragma Assert (Ft - Fa <= Rc + Epsilon * (Fa + Rc) + Eta);
      if Se <= Da then
         pragma Assert (Se = Ft or else (Rc = 0.0 and then Dd = 0.0));
      elsif Se >= Da + Rc then
         pragma Assert (Ft >= Da + Rc);
      else
         pragma Assert (Se = Ft);
      end if;
   end Lemma_Coast_Time;
   --  The rounded time into the coast against the nearest time of the coast to the time meant.

   procedure Lemma_Coast_Bound (Rf, Rad, Rm, Xr, Tra, Peak, Eoc, Sv, W, St, Slack, Residue : Real)
   with
     Pre  =>
       abs (Rf - (Rad + Rm * Xr)) <= Epsilon * abs Rad + 3.0 * Epsilon * abs (Rm * Xr) + 3.0 * Eta
       and then abs (Rad - Tra) <= Slack * St + Residue + AD_Slack * St + AD_Residue
       and then abs Tra <= St
       and then abs (Rm - Peak) <= Middle_Slack * Sv + Middle_Residue
       and then abs Peak <= Sv
       and then Xr >= 0.0
       and then Eoc >= 0.0
       and then Eoc <= W
       and then abs (Xr - Eoc) <= 3.0 * (Time_Slack * W + Time_Residue)
       and then Sv >= 0.0
       and then Sv <= Two_P501
       and then W >= 0.0
       and then W <= Two_P105
       and then St = Sv * W
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0,
     Post => abs (Rf - (Tra + Peak * Eoc)) <= 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue
   is
      SS  : constant Real := Slack * St;
      MB  : constant Real := Middle_Slack * Sv + Middle_Residue;
      Bx  : constant Real := 2.0 * W + 3.0 * Time_Residue;
      TE3 : constant Real := 3.0 * (Time_Slack * W + Time_Residue);
      E1  : constant Real := (Rm - Peak) * Xr;
      E2  : constant Real := Peak * (Xr - Eoc);
   begin
      Lemma_Product_Sign (Sv, W);
      Lemma_Product_Cap (Slack, St, 1.0, St);
      pragma Assert (SS >= 0.0 and then SS <= St);
      pragma Assert (Xr <= Bx);
      Lemma_Abs_Product (Rm - Peak, Xr, MB, Bx);
      pragma
        Assert
          (MB * Bx
           = 2.0 * Middle_Slack * St + 3.0 * Middle_Slack * Time_Residue * Sv + 2.0 * Middle_Residue * W
             + 3.0 * Middle_Residue * Time_Residue);
      pragma Assert (abs E1 <= 2.0 * Middle_Slack * St + Small);
      Lemma_Abs_Product (Peak, Xr - Eoc, Sv, TE3);
      pragma Assert (Sv * TE3 = 3.0 * Time_Slack * St + 3.0 * Time_Residue * Sv);
      pragma Assert (abs E2 <= 3.0 * Time_Slack * St + Small);
      Lemma_Abs_Product (Peak, Eoc, Sv, W);
      pragma Assert (abs (Peak * Eoc) <= St);
      pragma Assert (Rm * Xr - Peak * Eoc = E1 + E2);
      pragma Assert (abs (Rm * Xr) <= 2.0 * St + 2.0 * Small);
      pragma Assert (abs Rad <= 3.0 * St + Residue + AD_Residue);
      pragma Assert (Rf - (Tra + Peak * Eoc) = (Rf - (Rad + Rm * Xr)) + (Rad - Tra) + E1 + E2);
      pragma
        Assert
          (abs (Rf - (Tra + Peak * Eoc))
           <= Epsilon * (3.0 * St + Residue + AD_Residue) + 3.0 * Epsilon * (2.0 * St + 2.0 * Small)
              + 3.0 * Eta
              + SS
              + Residue
              + AD_Slack * St
              + AD_Residue
              + 2.0 * Middle_Slack * St
              + Small
              + 3.0 * Time_Slack * St
              + Small);
   end Lemma_Coast_Bound;
   --  A distance of the coast: the rounded sum Rf of the whole acceleration ramp Rad and of the speed Rm times
   --  the time Xr, against the exact ones.

   procedure Lemma_Travel_Coast
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Coasting
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then
         Ramp_Distance_Is_Near (Profile.Accel, Total_Time (Profile.Accel), Max_Crackle, Start_Vel, Slack, Residue),
     Post => Travel_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel, Slack, Residue)
   is
      F  : constant Length := Distance_At_Time (Profile, T, Max_Crackle, Start_Vel);
      AD : constant Length := Accel_Travel (Profile, Max_Crackle, Start_Vel);
      M  : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
      Fa : constant Time := Total_Time (Profile.Accel);
      Fb : constant Time := Fa + Profile.Coast;
      X  : constant Time := T - Fa;
      P  : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      ES : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      Da : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Accel);
      Dd : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      Rc : constant Real := R (Profile.Coast);
      W  : constant Real := Exact_Duration (Profile);
      St : constant Real := St_Of (Profile, Max_Crackle, Start_Vel);
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Durations (Profile, Max_Crackle, Start_Vel);
      pragma Assert (Durations_Are_Near (Profile));
      pragma Assert (R (Fa) >= 0.0);
      pragma Assert (abs (R (Fa) - Da) <= Boundary_Slack * Da + Boundary_Residue);
      pragma Assert (abs (R (Fb) - (R (Fa) + Rc)) <= Epsilon * (R (Fa) + Rc) + Eta);
      Lemma_Coast_Facts (Profile, Max_Crackle, Start_Vel, Slack, Residue);
      pragma Assert (Distance_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
      pragma Assert (F = Coast_Travel (AD, M, X));
      Rounding.Lemma_Same (F, Coast_Travel (AD, M, X));
      Lemma_Coast_Travel_Value (AD, M, X);
      Rounding.Lemma_Nonnegative (T);
      Rounding.Lemma_Order (T, Fa);
      Rounding.Lemma_Order (Fb, T);
      pragma Assert (R (Fa) < R (T));
      pragma Assert (R (T) < R (Fb));
      Float_Lemmas.Lemma_Rounding_Error_Sub (T, Fa);
      pragma Assert (X >= No_Time);
      Rounding.Lemma_Nonnegative (X);
      pragma Assert (Exact_Time (Profile, T) = Least (R (T), Da + Rc + Dd));
      pragma Assert (EO = Coast_Offset (Least (R (T), Da + Rc + Dd), Da, Rc));
      Lemma_Time_2 (R (T), R (Fa), R (Fb), Da, Rc, Dd);
      Lemma_Coast_Time (R (T), R (Fa), R (Fb), R (X), Da, Rc, Dd);
      Lemma_Coast_Bound
        (Rf      => R (F),
         Rad     => R (AD),
         Rm      => R (M),
         Xr      => R (X),
         Tra     => Travel (P.Accel),
         Peak    => P.Decel.Vs,
         Eoc     => EO,
         Sv      => Sv_Of (Profile, Max_Crackle, Start_Vel),
         W       => W,
         St      => St,
         Slack   => Slack,
         Residue => Residue);
      pragma Assert (Distance_In (P, Coasting, ES, EO) = Travel (P.Accel) + P.Decel.Vs * EO);
      pragma
        Assert
          (abs (R (F) - Distance_In (P, Coasting, ES, EO))
           <= 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue);
   end Lemma_Travel_Coast;

   procedure Lemma_Decel_Travel_Bound
     (Rf, Rad, Rm, Rc, Rdd, Tra, Peak, Qrd, Qd, Tau, Ddur, Gd, V0, S4, Sv, W, St, Slack, Residue : Real)
   with
     Pre  =>
       abs (Rf - (Rad + Rm * Rc + Rdd))
       <= 3.0 * Epsilon * abs Rad + 4.0 * Epsilon * abs (Rm * Rc) + Epsilon * abs Rdd + 5.0 * Eta
       and then abs (Rad - Tra) <= Slack * St + Residue + AD_Slack * St + AD_Residue
       and then abs Tra <= St
       and then abs (Rm - Peak) <= Middle_Slack * Sv + Middle_Residue
       and then abs Peak <= Sv
       and then abs (Rdd - Qrd) <= Slack * ((abs Rm + Gd) * Ddur) + Residue
       and then Qrd - Qd = (Rm - Peak) * Tau
       and then abs Qd <= 2.0 * St
       and then Tau >= 0.0
       and then Tau <= Ddur
       and then Rc >= 0.0
       and then Rc + Ddur <= W
       and then Gd >= 0.0
       and then Gd <= S4
       and then V0 >= 0.0
       and then Sv = V0 + S4
       and then Sv <= Two_P501
       and then W <= Two_P105
       and then St = Sv * W
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0,
     Post => abs (Rf - (Tra + Peak * Rc + Qd)) <= 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue
   is
      SS : constant Real := Slack * St;
      MB : constant Real := Middle_Slack * Sv + Middle_Residue;
      MW : constant Real := Middle_Slack * St + Middle_Residue * W;
      E1 : constant Real := (Rm - Peak) * Rc;
      E2 : constant Real := (Rm - Peak) * Tau;
      Sd : constant Real := (abs Rm + Gd) * Ddur;
   begin
      pragma Assert (W >= 0.0 and then Sv >= 0.0);
      Lemma_Product_Sign (Sv, W);
      Lemma_Product_Cap (Slack, St, 1.0, St);
      pragma Assert (SS >= 0.0 and then SS <= St);
      pragma Assert (MB * W = MW);
      pragma Assert (Middle_Residue * W <= Small);
      Lemma_Abs_Product (Rm - Peak, Rc, MB, Rc);
      Lemma_Abs_Product (Rm - Peak, Tau, MB, Tau);
      pragma Assert (MB * Rc + MB * Tau = MB * (Rc + Tau));
      Lemma_Product_Order (Rc + Tau, W, MB);
      pragma Assert (abs E1 + abs E2 <= MW);

      pragma Assert (abs Rm <= Sv + MB);
      Lemma_Product_Cap (abs Rm + Gd, Ddur, 2.0 * Sv + MB, W);
      pragma Assert ((2.0 * Sv + MB) * W = 2.0 * St + MW);
      pragma Assert (Sd >= 0.0 and then Sd <= 2.0 * St + MW);
      Lemma_Product_Order (Sd, 2.0 * St + MW, Slack);
      pragma Assert ((2.0 * St + MW) * Slack = 2.0 * SS + MW * Slack);
      Lemma_Product_Order (Slack, 1.0, MW);
      pragma Assert (Slack * Sd <= 2.0 * SS + MW);
      pragma Assert (abs (Rdd - Qd) <= 2.0 * SS + MW + Residue + abs E2);

      pragma Assert (abs Rad <= 3.0 * St + Residue + AD_Residue);
      Lemma_Abs_Product (Rm, Rc, Sv + MB, W);
      pragma Assert ((Sv + MB) * W = St + MW);
      pragma Assert (abs (Rm * Rc) <= 2.0 * St + Small);
      pragma Assert (abs Rdd <= 6.0 * St + Residue + 2.0 * Small);
      pragma Assert (Rm * Rc - Peak * Rc = E1);
      pragma Assert (Rf - (Tra + Peak * Rc + Qd) = (Rf - (Rad + Rm * Rc + Rdd)) + (Rad - Tra) + E1 + (Rdd - Qd));
      pragma
        Assert
          (abs (Rf - (Tra + Peak * Rc + Qd))
           <= 3.0 * Epsilon * (3.0 * St + Residue + AD_Residue) + 4.0 * Epsilon * (2.0 * St + Small)
              + Epsilon * (6.0 * St + Residue + 2.0 * Small)
              + 5.0 * Eta
              + SS
              + Residue
              + AD_Slack * St
              + AD_Residue
              + 2.0 * SS
              + MW
              + Residue
              + MW);
   end Lemma_Decel_Travel_Bound;
   --  A distance of the deceleration ramp: the rounded sum Rf of the whole acceleration ramp Rad, the speed Rm
   --  times the coast Rc and the distance Rdd of the ramp from the speed Rm, against the exact ones. Qrd is the
   --  distance of the exact ramp from Rm and Qd that of the exact ramp from the exact speed Peak, at the time Tau
   --  of a ramp of the duration Ddur.

   procedure Lemma_Travel_Decel
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) = Slowing_Down
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then
         Ramp_Distance_Is_Near (Profile.Accel, Total_Time (Profile.Accel), Max_Crackle, Start_Vel, Slack, Residue)
       and then abs Middle_Speed (Profile, Max_Crackle, Start_Vel) <= Ramp_Velocity_Max
       and then
         Ramp_Distance_Is_Near
           (Profile.Decel,
            Decel_Time (Profile, T),
            -Max_Crackle,
            Middle_Speed (Profile, Max_Crackle, Start_Vel),
            Slack,
            Residue),
     Post => Travel_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel, Slack, Residue)
   is
      F   : constant Length := Distance_At_Time (Profile, T, Max_Crackle, Start_Vel);
      AD  : constant Length := Accel_Travel (Profile, Max_Crackle, Start_Vel);
      M   : constant Velocity := Middle_Speed (Profile, Max_Crackle, Start_Vel);
      DTF : constant Time := Decel_Time (Profile, T);
      DF  : constant Length := Distance_At_Time (Profile.Decel, DTF, -Max_Crackle, M);
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      D   : constant Ramp := P.Decel;
      RD  : constant Ramp := To_Ramp (Profile.Decel, -Max_Crackle, M);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      Dd  : constant Real := Evaluation_Bounds.Exact_Duration (Profile.Decel);
      Rc  : constant Real := R (Profile.Coast);
      W   : constant Real := Exact_Duration (Profile);
      Td  : constant Real := Evaluation_Bounds.Exact_Time (Profile.Decel, DTF);
      Sv  : constant Real := Sv_Of (Profile, Max_Crackle, Start_Vel);
      St  : constant Real := St_Of (Profile, Max_Crackle, Start_Vel);
      Gd  : constant Real := Speed_Scale (R (Max_Crackle), Dd);
      Qrd : constant Real := State_In (RD, ES, EO).Dist;
      Qd  : constant Real := State_In (D, ES, EO).Dist;
      K   : constant Real := Distance_Rate (P);
   begin
      pragma Assert (Ramp_Distance_Is_Near (Profile.Decel, DTF, -Max_Crackle, M, Slack, Residue));
      pragma
        Assert
          (abs (R (DF) - Continuity.State_At (RD, Td).Dist)
           <= Slack * Travel_Scale (R (M), R (-Max_Crackle), Dd) + Residue);
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated_Decel (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Coast_Facts (Profile, Max_Crackle, Start_Vel, Slack, Residue);
      pragma Assert (Distance_Is_Selected (Profile, T, Max_Crackle, Start_Vel, F));
      pragma Assert (F = Whole_Travel (AD, M, Profile.Coast, DF));
      Rounding.Lemma_Same (F, Whole_Travel (AD, M, Profile.Coast, DF));
      Lemma_Whole_Travel_Value (AD, M, Profile.Coast, DF);

      Lemma_Negation (Max_Crackle);
      pragma Assert (Same_But_Speed (RD, D));
      Lemma_Same_Instant (RD, D, Td);
      Lemma_Same_Stages (RD, D, ES, EO);
      Lemma_Distance_Offset (RD, D, ES, EO);
      pragma Assert (Continuity.Time_Of (D, ES, EO) = Td);
      pragma Assert (Continuity.Time_Of (RD, ES, EO) = Td);
      pragma Assert (Continuity.State_At (RD, Td).Dist = Qrd);
      pragma Assert (Qrd - Qd = (R (M) - D.Vs) * Td);
      pragma Assert (abs R (-Max_Crackle) = abs R (Max_Crackle));
      pragma Assert (Travel_Scale (R (M), R (-Max_Crackle), Dd) = (abs R (M) + Gd) * Dd);
      Lemma_Rewrite
        (X   => R (DF),
         Q1  => Continuity.State_At (RD, Td).Dist,
         Q2  => Qrd,
         S   => Slack,
         T1  => Travel_Scale (R (M), R (-Max_Crackle), Dd),
         T2  => (abs R (M) + Gd) * Dd,
         Res => Residue);
      pragma Assert (abs (R (DF) - Qrd) <= Slack * ((abs R (M) + Gd) * Dd) + Residue);

      Rounding.Lemma_Nonnegative (DTF);
      pragma Assert (Td >= 0.0 and then Td <= Dd);
      Lemma_Distance_Lipschitz (P, Slowing_Down, 1, 0.0, Slowing_Down, ES, EO);
      pragma Assert (State_In (D, 1, 0.0).Dist = 0.0);
      pragma Assert (Distance_In (P, Slowing_Down, ES, EO) - Distance_In (P, Slowing_Down, 1, 0.0) = Qd);
      pragma Assert (abs (Time_Of (P, Slowing_Down, ES, EO) - Time_Of (P, Slowing_Down, 1, 0.0)) = Td);
      pragma Assert (abs Qd <= K * Td);
      Lemma_Product_Cap (K, Td, 2.0 * Sv, W);
      pragma Assert (abs Qd <= 2.0 * St);

      Lemma_Scales (R (Max_Crackle), Dd, W);
      Lemma_Decel_Travel_Bound
        (Rf      => R (F),
         Rad     => R (AD),
         Rm      => R (M),
         Rc      => Rc,
         Rdd     => R (DF),
         Tra     => Travel (P.Accel),
         Peak    => D.Vs,
         Qrd     => Qrd,
         Qd      => Qd,
         Tau     => Td,
         Ddur    => Dd,
         Gd      => Gd,
         V0      => abs R (Start_Vel),
         S4      => Speed_Scale (R (Max_Crackle), W),
         Sv      => Sv,
         W       => W,
         St      => St,
         Slack   => Slack,
         Residue => Residue);
      pragma Assert (Distance_In (P, Slowing_Down, ES, EO) = Travel (P.Accel) + D.Vs * Rc + Qd);
      pragma
        Assert
          (abs (R (F) - Distance_In (P, Slowing_Down, ES, EO))
           <= 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue);
   end Lemma_Travel_Decel;

   procedure Lemma_Travel_Evaluated
     (Profile : Feedrate_Profile; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Slack : Real; Residue : Real)
   with
     Pre  =>
       Can_Evaluate (Profile, T, Max_Crackle, Start_Vel)
       and then Slack >= 0.0
       and then Slack <= 1.0
       and then Residue >= 0.0
       and then Ramp_Distances_Are_Near (Profile, T, Max_Crackle, Start_Vel, Slack, Residue),
     Post => Travel_Is_Evaluated (Profile, T, Max_Crackle, Start_Vel, Slack, Residue)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Travel_Is_Evaluated);
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Ramp_Distance_Is_Near);
   begin
      case Evaluated_Part (Profile, T, Max_Crackle, Start_Vel) is
         when Speeding_Up  =>
            Lemma_Travel_Accel (Profile, T, Max_Crackle, Start_Vel, Slack, Residue);

         when Coasting     =>
            Lemma_Travel_Coast (Profile, T, Max_Crackle, Start_Vel, Slack, Residue);

         when Slowing_Down =>
            Lemma_Travel_Decel (Profile, T, Max_Crackle, Start_Vel, Slack, Residue);
      end case;
   end Lemma_Travel_Evaluated;

   procedure Lemma_Distance_Total (F, Qt, K, W, Sv, St, Slack, Residue : Real)
   with
     Pre  =>
       abs (F - Qt)
       <= 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue + Time_Slack * (K * W) + Time_Residue * K
       and then K >= 0.0
       and then K <= 2.0 * Sv
       and then Sv >= 0.0
       and then Sv <= Two_P501
       and then W >= 0.0
       and then St = Sv * W
       and then Slack >= 0.0
       and then Residue >= 0.0,
     Post => abs (F - Qt) <= (3.0 * Slack + Distance_Slack) * St + 3.0 * Residue + Distance_Residue
   is
   begin
      Lemma_Product_Sign (Sv, W);
      Lemma_Product_Order (K, 2.0 * Sv, W);
      pragma Assert (K * W <= 2.0 * St);
      pragma Assert (Time_Residue * K <= Time_Residue * (2.0 * Two_P501));
      pragma Assert ((3.0 * Slack + Distance_Slack) * St = 3.0 * Slack * St + Distance_Slack * St);
   end Lemma_Distance_Total;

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
   is
      P   : constant Complete_Profile := Exact_Profile (Profile, Max_Crackle, Start_Vel);
      W   : constant Real := Exact_Duration (Profile);
      EP  : constant Profile_Part := Evaluated_Part (Profile, T, Max_Crackle, Start_Vel);
      ES  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      EO  : constant Real := Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel);
      F   : constant Real := R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel));
      Qe  : constant Real := Distance_In (P, EP, ES, EO);
      Qt  : constant Real := Distance_In (P, Part, Stage, DT);
      K   : constant Real := Distance_Rate (P);
      Sv  : constant Real := Sv_Of (Profile, Max_Crackle, Start_Vel);
      St  : constant Real := St_Of (Profile, Max_Crackle, Start_Vel);
      Dlt : constant Real := abs (Time_Of (P, Part, Stage, DT) - Time_Of (P, EP, ES, EO));
      Eb  : constant Real := 3.0 * Slack * St + 3.0 * Residue + ED_Slack * St + ED_Residue;
   begin
      Lemma_Model (Profile, Max_Crackle, Start_Vel);
      Lemma_Evaluated (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Travel_Evaluated (Profile, T, Max_Crackle, Start_Vel, Slack, Residue);
      Lemma_Distance_Lipschitz (P, EP, ES, EO, Part, Stage, DT);
      Lemma_Rate_Caps (R (Max_Crackle), W);
      Lemma_Travel_Scales (R (Start_Vel), R (Max_Crackle), W, W);
      pragma Assert (K <= 2.0 * Sv);
      pragma Assert (Sv <= Two_P501);
      pragma Assert (abs (F - Qe) <= Eb);
      pragma Assert (abs (Qt - Qe) <= K * Dlt);
      pragma Assert (Dlt <= Time_Slack * W + Time_Residue);
      Lemma_Finish (F, Qe, Qt, K, Dlt, W, Eb);
      Lemma_Distance_Total (F, Qt, K, W, Sv, St, Slack, Residue);
   end Lemma_Distance_Error;

end Prunt.Motion_Planner.Trajectory.Profiles.Profile_Bounds;
