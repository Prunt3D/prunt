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
--  A lemma can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

with Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;

package body Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles
  with SPARK_Mode => On
is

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

   procedure Lemma_Widen (X, K, D1, D2 : Real)
   with Pre => abs X <= K * D1 and then K >= 0.0 and then D1 <= D2, Post => abs X <= K * D2
   is
   begin
      Lemma_Product_Order (D1, D2, K);
      pragma Assert (K * D1 <= K * D2);
   end Lemma_Widen;
   --  A bound by a rate times a time is a bound by the rate times a longer time.

   procedure Lemma_Chain (X1, X2, K, D1, D2 : Real)
   with Pre => abs X1 <= K * D1 and then abs X2 <= K * D2, Post => abs (X1 + X2) <= K * (D1 + D2)
   is
   begin
      pragma Assert (K * (D1 + D2) = K * D1 + K * D2);
   end Lemma_Chain;
   --  Two changes one after the other.

   procedure Lemma_Coarsen (C, D, W : Real)
   with
     Pre  => C >= 0.0 and then D >= 0.0 and then D <= W,
     Post => C * D <= C * W and then C * (D * D) <= C * (W * W) and then C * (D * D * D) <= C * (W * W * W)
   is
   begin
      Lemma_Product_Order (D, W, C);
      pragma Assert (C * D <= C * W);
      Lemma_Product_Order (D, W, D);
      Lemma_Product_Order (D, W, W);
      pragma Assert (D * D <= W * W);
      Lemma_Product_Order (D * D, W * W, C);
      pragma Assert (C * (D * D) <= C * (W * W));
      Lemma_Product_Order (D * D, W * W, D);
      Lemma_Product_Order (D, W, W * W);
      pragma Assert (D * D * D <= W * W * D);
      pragma Assert (W * W * D <= W * W * W);
      Lemma_Product_Order (D * D * D, W * W * W, C);
      pragma Assert (C * (D * D * D) <= C * (W * W * W));
   end Lemma_Coarsen;
   --  Powers of a time which is at most W, times something which is not negative.

   ------------------------------------------------------------------------------------------------------------------
   --  A profile and its times
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Whole_Time (P : Complete_Profile) is
   begin
      Continuity.Lemma_Peaks (P.Accel);
      Continuity.Lemma_Peaks (P.Decel);
   end Lemma_Whole_Time;

   procedure Lemma_Part_Of (P : Complete_Profile; T : Real) is
   begin
      Lemma_Whole_Time (P);
      case Part_Of (P, T) is
         when Speeding_Up  =>
            Continuity.Lemma_Stage_Of (P.Accel, T);

         when Coasting     =>
            null;

         when Slowing_Down =>
            Continuity.Lemma_Stage_Of (P.Decel, T - Total_Time (P.Accel) - P.Coast);
      end case;
   end Lemma_Part_Of;

   procedure Lemma_Rates (P : Complete_Profile) is
      W : constant Real := Whole_Time (P);
   begin
      Lemma_Whole_Time (P);
      Lemma_Product_Sign (abs P.Accel.C, W);
      Lemma_Product_Sign (W, W);
      Lemma_Product_Sign (abs P.Accel.C, W * W);
      Lemma_Product_Sign (W * W, W);
      Lemma_Product_Sign (abs P.Accel.C, W * W * W);
   end Lemma_Rates;

   ------------------------------------------------------------------------------------------------------------------
   --  Within one ramp, and where the parts meet
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Ramp_Rates
     (R : Ramp; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real; W : Real)
   with
     Pre  =>
       Is_Ramp (R)
       and then In_Stage (R, Stage_1, DT_1)
       and then In_Stage (R, Stage_2, DT_2)
       and then Total_Time (R) <= W,
     Post =>
       abs (State_In (R, Stage_2, DT_2).Snap - State_In (R, Stage_1, DT_1).Snap)
       <= abs R.C * abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Jerk - State_In (R, Stage_1, DT_1).Jerk)
         <= abs R.C * W * abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Accel - State_In (R, Stage_1, DT_1).Accel)
         <= abs R.C * (W * W) * abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1))
       and then
         abs (State_In (R, Stage_2, DT_2).Vel - State_In (R, Stage_1, DT_1).Vel)
         <= abs R.C * (W * W * W) * abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1))
   is
      C   : constant Real := abs R.C;
      D   : constant Real := Total_Time (R);
      Dlt : constant Real := abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1));
   begin
      Continuity.Lemma_Lipschitz (R, Stage_1, DT_1, Stage_2, DT_2);
      Continuity.Lemma_Peaks (R);
      Lemma_Coarsen (C, D, W);
      Lemma_Product_Order (abs Peak_Snap (R), C * W, Dlt);
      Lemma_Product_Order (abs Peak_Jerk (R), C * (W * W), Dlt);
      Lemma_Product_Order (abs Peak_Accel (R), C * (W * W * W), Dlt);
   end Lemma_Ramp_Rates;
   --  Lemma_Lipschitz of a ramp with the peaks replaced by the crackle times powers of a time W which is at least
   --  the duration of the ramp.

   procedure Lemma_End_Instant (R : Ramp)
   with
     Pre  => Is_Ramp (R),
     Post =>
       In_Stage (R, 15, R.T1)
       and then Continuity.Time_Of (R, 15, R.T1) = Total_Time (R)
       and then State_In (R, 15, R.T1).Snap = 0.0
       and then State_In (R, 15, R.T1).Jerk = 0.0
       and then State_In (R, 15, R.T1).Accel = 0.0
       and then State_In (R, 15, R.T1).Vel = R.Vs + Velocity_Gain (R)
   is
   begin
      Derivatives.Lemma_Ends_At_Rest (R);
      Motion.Lemma_End (R);
      pragma Assert (Stage_Time (R, 15) = R.T1);
      pragma Assert (Start_State (R, 16) = Advance (Start_State (R, 15), Stage_Crackle (R, 15), Stage_Time (R, 15)));
      pragma Assert (State_In (R, 15, R.T1) = Start_State (R, 16));
   end Lemma_End_Instant;
   --  The last instant of a ramp: it is at rest but for its speed.

   procedure Lemma_Start_Instant (R : Ramp)
   with
     Pre  => Is_Ramp (R),
     Post =>
       In_Stage (R, 1, 0.0)
       and then Continuity.Time_Of (R, 1, 0.0) = 0.0
       and then State_In (R, 1, 0.0).Snap = 0.0
       and then State_In (R, 1, 0.0).Jerk = 0.0
       and then State_In (R, 1, 0.0).Accel = 0.0
       and then State_In (R, 1, 0.0).Vel = R.Vs
   is
   begin
      null;
   end Lemma_Start_Instant;
   --  The first instant of a ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  Between two instants of a profile
   ------------------------------------------------------------------------------------------------------------------

   function Lipschitz_Holds
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real) return Boolean
   is (abs (Snap_In (P, Part_2, Stage_2, DT_2) - Snap_In (P, Part_1, Stage_1, DT_1))
       <= Snap_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Jerk_In (P, Part_2, Stage_2, DT_2) - Jerk_In (P, Part_1, Stage_1, DT_1))
         <= Jerk_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Acceleration_In (P, Part_2, Stage_2, DT_2) - Acceleration_In (P, Part_1, Stage_1, DT_1))
         <= Acceleration_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1))
       and then
         abs (Velocity_In (P, Part_2, Stage_2, DT_2) - Velocity_In (P, Part_1, Stage_1, DT_1))
         <= Velocity_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1)));
   --  What Lemma_Lipschitz concludes.

   procedure Lemma_Within_Accel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then In_Stage (P.Accel, Stage_2, DT_2),
     Post => Lipschitz_Holds (P, Speeding_Up, Stage_1, DT_1, Speeding_Up, Stage_2, DT_2)
   is
   begin
      Lemma_Whole_Time (P);
      Lemma_Ramp_Rates (P.Accel, Stage_1, DT_1, Stage_2, DT_2, Whole_Time (P));
   end Lemma_Within_Accel;

   procedure Lemma_Within_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Decel, Stage_1, DT_1) and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Lipschitz_Holds (P, Slowing_Down, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
   begin
      Lemma_Whole_Time (P);
      Lemma_Ramp_Rates (P.Decel, Stage_1, DT_1, Stage_2, DT_2, Whole_Time (P));
      pragma Assert (abs P.Decel.C = abs P.Accel.C);
   end Lemma_Within_Decel;

   procedure Lemma_Within_Coast
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with Pre => Is_Profile (P), Post => Lipschitz_Holds (P, Coasting, Stage_1, DT_1, Coasting, Stage_2, DT_2)
   is
      Dlt : constant Real := abs (Time_Of (P, Coasting, Stage_2, DT_2) - Time_Of (P, Coasting, Stage_1, DT_1));
   begin
      Lemma_Rates (P);
      Lemma_Product_Sign (Snap_Rate (P), Dlt);
      Lemma_Product_Sign (Jerk_Rate (P), Dlt);
      Lemma_Product_Sign (Acceleration_Rate (P), Dlt);
      Lemma_Product_Sign (Velocity_Rate (P), Dlt);
   end Lemma_Within_Coast;

   procedure Lemma_Accel_To_Coast
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then DT_2 >= 0.0 and then DT_2 <= P.Coast,
     Post => Lipschitz_Holds (P, Speeding_Up, Stage_1, DT_1, Coasting, Stage_2, DT_2)
   is
      A    : constant Ramp := P.Accel;
      T    : constant Real := Continuity.Time_Of (A, Stage_1, DT_1);
      Near : constant Real := Total_Time (A) - T;
      Far  : constant Real := Total_Time (A) + DT_2 - T;
   begin
      Lemma_Whole_Time (P);
      Lemma_Rates (P);
      Lemma_End_Instant (A);
      Continuity.Lemma_Time_In_Ramp (A, Stage_1, DT_1);
      Lemma_Ramp_Rates (A, Stage_1, DT_1, 15, A.T1, Whole_Time (P));
      pragma Assert (abs (Continuity.Time_Of (A, 15, A.T1) - T) = Near);
      pragma Assert (abs (Time_Of (P, Coasting, Stage_2, DT_2) - Time_Of (P, Speeding_Up, Stage_1, DT_1)) = Far);
      Lemma_Widen (State_In (A, 15, A.T1).Snap - State_In (A, Stage_1, DT_1).Snap, Snap_Rate (P), Near, Far);
      Lemma_Widen (State_In (A, 15, A.T1).Jerk - State_In (A, Stage_1, DT_1).Jerk, Jerk_Rate (P), Near, Far);
      Lemma_Widen (State_In (A, 15, A.T1).Accel - State_In (A, Stage_1, DT_1).Accel, Acceleration_Rate (P), Near, Far);
      Lemma_Widen (State_In (A, 15, A.T1).Vel - State_In (A, Stage_1, DT_1).Vel, Velocity_Rate (P), Near, Far);
   end Lemma_Accel_To_Coast;

   procedure Lemma_Coast_To_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then DT_1 >= 0.0 and then DT_1 <= P.Coast and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Lipschitz_Holds (P, Coasting, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
      D    : constant Ramp := P.Decel;
      Near : constant Real := Continuity.Time_Of (D, Stage_2, DT_2);
      Far  : constant Real := P.Coast - DT_1 + Near;
   begin
      Lemma_Whole_Time (P);
      Lemma_Rates (P);
      Lemma_Start_Instant (D);
      Continuity.Lemma_Time_In_Ramp (D, Stage_2, DT_2);
      Lemma_Ramp_Rates (D, 1, 0.0, Stage_2, DT_2, Whole_Time (P));
      pragma Assert (abs D.C = abs P.Accel.C);
      pragma Assert (abs (Near - Continuity.Time_Of (D, 1, 0.0)) = Near);
      pragma Assert (abs (Time_Of (P, Slowing_Down, Stage_2, DT_2) - Time_Of (P, Coasting, Stage_1, DT_1)) = Far);
      Lemma_Widen (State_In (D, Stage_2, DT_2).Snap - State_In (D, 1, 0.0).Snap, Snap_Rate (P), Near, Far);
      Lemma_Widen (State_In (D, Stage_2, DT_2).Jerk - State_In (D, 1, 0.0).Jerk, Jerk_Rate (P), Near, Far);
      Lemma_Widen (State_In (D, Stage_2, DT_2).Accel - State_In (D, 1, 0.0).Accel, Acceleration_Rate (P), Near, Far);
      Lemma_Widen (State_In (D, Stage_2, DT_2).Vel - State_In (D, 1, 0.0).Vel, Velocity_Rate (P), Near, Far);
   end Lemma_Coast_To_Decel;

   procedure Lemma_Accel_To_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Lipschitz_Holds (P, Speeding_Up, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
      A      : constant Ramp := P.Accel;
      D      : constant Ramp := P.Decel;
      T      : constant Real := Continuity.Time_Of (A, Stage_1, DT_1);
      Before : constant Real := Total_Time (A) - T;
      After  : constant Real := Continuity.Time_Of (D, Stage_2, DT_2);
      Far    : constant Real := Before + P.Coast + After;
   begin
      Lemma_Whole_Time (P);
      Lemma_Rates (P);
      Lemma_End_Instant (A);
      Lemma_Start_Instant (D);
      Continuity.Lemma_Time_In_Ramp (A, Stage_1, DT_1);
      Continuity.Lemma_Time_In_Ramp (D, Stage_2, DT_2);
      Lemma_Ramp_Rates (A, Stage_1, DT_1, 15, A.T1, Whole_Time (P));
      Lemma_Ramp_Rates (D, 1, 0.0, Stage_2, DT_2, Whole_Time (P));
      pragma Assert (abs D.C = abs P.Accel.C);
      pragma Assert (abs (Continuity.Time_Of (A, 15, A.T1) - T) = Before);
      pragma Assert (abs (After - Continuity.Time_Of (D, 1, 0.0)) = After);
      pragma Assert (abs (Time_Of (P, Slowing_Down, Stage_2, DT_2) - Time_Of (P, Speeding_Up, Stage_1, DT_1)) = Far);

      Lemma_Chain
        (State_In (D, Stage_2, DT_2).Snap - State_In (D, 1, 0.0).Snap,
         State_In (A, 15, A.T1).Snap - State_In (A, Stage_1, DT_1).Snap,
         Snap_Rate (P),
         After,
         Before);
      Lemma_Widen
        (State_In (D, Stage_2, DT_2).Snap - State_In (A, Stage_1, DT_1).Snap, Snap_Rate (P), After + Before, Far);

      Lemma_Chain
        (State_In (D, Stage_2, DT_2).Jerk - State_In (D, 1, 0.0).Jerk,
         State_In (A, 15, A.T1).Jerk - State_In (A, Stage_1, DT_1).Jerk,
         Jerk_Rate (P),
         After,
         Before);
      Lemma_Widen
        (State_In (D, Stage_2, DT_2).Jerk - State_In (A, Stage_1, DT_1).Jerk, Jerk_Rate (P), After + Before, Far);

      Lemma_Chain
        (State_In (D, Stage_2, DT_2).Accel - State_In (D, 1, 0.0).Accel,
         State_In (A, 15, A.T1).Accel - State_In (A, Stage_1, DT_1).Accel,
         Acceleration_Rate (P),
         After,
         Before);
      Lemma_Widen
        (State_In (D, Stage_2, DT_2).Accel - State_In (A, Stage_1, DT_1).Accel,
         Acceleration_Rate (P),
         After + Before,
         Far);

      Lemma_Chain
        (State_In (D, Stage_2, DT_2).Vel - State_In (D, 1, 0.0).Vel,
         State_In (A, 15, A.T1).Vel - State_In (A, Stage_1, DT_1).Vel,
         Velocity_Rate (P),
         After,
         Before);
      Lemma_Widen
        (State_In (D, Stage_2, DT_2).Vel - State_In (A, Stage_1, DT_1).Vel, Velocity_Rate (P), After + Before, Far);
   end Lemma_Accel_To_Decel;
   --  From the first ramp to the second: to the end of the first, through the coast, in which nothing changes,
   --  and from the start of the second.

   procedure Lemma_Ordered
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   with
     Pre  =>
       Is_Profile (P)
       and then In_Part (P, Part_1, Stage_1, DT_1)
       and then In_Part (P, Part_2, Stage_2, DT_2)
       and then Part_1 <= Part_2,
     Post => Lipschitz_Holds (P, Part_1, Stage_1, DT_1, Part_2, Stage_2, DT_2)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Lipschitz_Holds);
      --  Each case below concludes it for its two parts: nothing here needs what it says.
   begin
      case Part_1 is
         when Speeding_Up  =>
            case Part_2 is
               when Speeding_Up  =>
                  Lemma_Within_Accel (P, Stage_1, DT_1, Stage_2, DT_2);

               when Coasting     =>
                  Lemma_Accel_To_Coast (P, Stage_1, DT_1, Stage_2, DT_2);

               when Slowing_Down =>
                  Lemma_Accel_To_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
            end case;

         when Coasting     =>
            if Part_2 = Coasting then
               Lemma_Within_Coast (P, Stage_1, DT_1, Stage_2, DT_2);
            else
               Lemma_Coast_To_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
            end if;

         when Slowing_Down =>
            Lemma_Within_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
      end case;
   end Lemma_Ordered;

   procedure Lemma_Lipschitz
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   is
      T_1 : constant Real := Time_Of (P, Part_1, Stage_1, DT_1);
      T_2 : constant Real := Time_Of (P, Part_2, Stage_2, DT_2);
   begin
      if Part_1 <= Part_2 then
         Lemma_Ordered (P, Part_1, Stage_1, DT_1, Part_2, Stage_2, DT_2);
      else
         Lemma_Ordered
           (P       => P,
            Part_1  => Part_2,
            Stage_1 => Stage_2,
            DT_1    => DT_2,
            Part_2  => Part_1,
            Stage_2 => Stage_1,
            DT_2    => DT_1);
         pragma Assert (abs (T_2 - T_1) = abs (T_1 - T_2));
      end if;
   end Lemma_Lipschitz;

   ------------------------------------------------------------------------------------------------------------------
   --  The distance between two instants of a profile
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Scaled_Change (V, K, D1, D2 : Real)
   with Pre => abs V <= K and then D1 <= D2, Post => abs (V * D2 - V * D1) <= K * (D2 - D1)
   is
   begin
      pragma Assert (V * D2 - V * D1 = V * (D2 - D1));
      pragma Assert (abs (V * (D2 - D1)) = abs V * (D2 - D1));
      Lemma_Product_Order (abs V, K, D2 - D1);
   end Lemma_Scaled_Change;
   --  Travel at a speed of at most K, from the time D1 to the time D2.

   procedure Lemma_Powers (D, W : Real)
   with
     Pre  => D >= 0.0 and then D <= W,
     Post => D * D <= W * W and then D * D * D <= W * W * W and then D * D * D * D <= W * W * W * W
   is
   begin
      Lemma_Product_Order (D, W, D);
      Lemma_Product_Order (D, W, W);
      pragma Assert (D * D <= W * W);
      Lemma_Product_Order (D * D, W * W, D);
      Lemma_Product_Order (D, W, W * W);
      pragma Assert (D * D * D <= W * W * D);
      pragma Assert (W * W * D <= W * W * W);
      Lemma_Product_Order (D * D * D, W * W * W, D);
      Lemma_Product_Order (D, W, W * W * W);
      pragma Assert (D * D * D * D <= W * W * W * D);
      pragma Assert (W * W * W * D <= W * W * W * W);
   end Lemma_Powers;

   procedure Lemma_Speeds (P : Complete_Profile)
   with
     Pre  => Is_Profile (P),
     Post =>
       Distance_Rate (P) >= 0.0
       and then Continuity.Speed_Bound (P.Accel) <= Distance_Rate (P)
       and then Continuity.Speed_Bound (P.Decel) <= Distance_Rate (P)
       and then abs P.Decel.Vs <= Distance_Rate (P)
   is
      C  : constant Real := abs P.Accel.C;
      W  : constant Real := Whole_Time (P);
      Da : constant Real := Total_Time (P.Accel);
      Dd : constant Real := Total_Time (P.Decel);
      W4 : constant Real := W * W * W * W;
   begin
      Lemma_Whole_Time (P);
      Continuity.Lemma_Peaks (P.Accel);
      Continuity.Lemma_Peaks (P.Decel);
      Lemma_Powers (Da, W);
      Lemma_Powers (Dd, W);
      Lemma_Product_Order (Da * Da * Da * Da, W4, C);
      Lemma_Product_Order (Dd * Dd * Dd * Dd, W4, C);
      pragma Assert (C * (Da * Da * Da * Da) <= C * W4);
      pragma Assert (C * (Dd * Dd * Dd * Dd) <= C * W4);
      pragma Assert (abs Velocity_Gain (P.Accel) <= C * W4);
      pragma Assert (abs P.Decel.C = C);
      pragma Assert (abs Velocity_Gain (P.Decel) <= C * W4);
      pragma Assert (abs P.Decel.Vs <= abs P.Accel.Vs + C * W4);
      Lemma_Product_Sign (W * W, W * W);
      Lemma_Product_Sign (C, W4);
   end Lemma_Speeds;
   --  The speeds of the two ramps and of the coast are within the rate of the distance.

   procedure Lemma_End_Distance (R : Ramp)
   with
     Pre  => Is_Ramp (R),
     Post =>
       In_Stage (R, 15, R.T1)
       and then Continuity.Time_Of (R, 15, R.T1) = Total_Time (R)
       and then State_In (R, 15, R.T1).Dist = Travel (R)
   is
   begin
      Motion.Lemma_End (R);
      pragma Assert (Stage_Time (R, 15) = R.T1);
      pragma Assert (Start_State (R, 16) = Advance (Start_State (R, 15), Stage_Crackle (R, 15), Stage_Time (R, 15)));
      pragma Assert (State_In (R, 15, R.T1) = Start_State (R, 16));
   end Lemma_End_Distance;

   procedure Lemma_Start_Distance (R : Ramp)
   with
     Pre  => Is_Ramp (R),
     Post =>
       In_Stage (R, 1, 0.0) and then Continuity.Time_Of (R, 1, 0.0) = 0.0 and then State_In (R, 1, 0.0).Dist = 0.0
   is
   begin
      null;
   end Lemma_Start_Distance;

   function Distance_Holds
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real) return Boolean
   is (abs (Distance_In (P, Part_2, Stage_2, DT_2) - Distance_In (P, Part_1, Stage_1, DT_1))
       <= Distance_Rate (P) * abs (Time_Of (P, Part_2, Stage_2, DT_2) - Time_Of (P, Part_1, Stage_1, DT_1)));
   --  What Lemma_Distance_Lipschitz concludes.

   procedure Lemma_Distance_Within
     (R : Ramp; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real; K : Real)
   with
     Pre  =>
       Is_Ramp (R)
       and then In_Stage (R, Stage_1, DT_1)
       and then In_Stage (R, Stage_2, DT_2)
       and then Continuity.Speed_Bound (R) <= K,
     Post =>
       abs (State_In (R, Stage_2, DT_2).Dist - State_In (R, Stage_1, DT_1).Dist)
       <= K * abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1))
   is
   begin
      Continuity.Lemma_Lipschitz (R, Stage_1, DT_1, Stage_2, DT_2);
      Lemma_Product_Order
        (Continuity.Speed_Bound (R),
         K,
         abs (Continuity.Time_Of (R, Stage_2, DT_2) - Continuity.Time_Of (R, Stage_1, DT_1)));
   end Lemma_Distance_Within;
   --  Within one ramp, with a speed K which is at least its highest.

   procedure Lemma_Distance_Accel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then In_Stage (P.Accel, Stage_2, DT_2),
     Post => Distance_Holds (P, Speeding_Up, Stage_1, DT_1, Speeding_Up, Stage_2, DT_2)
   is
   begin
      Lemma_Speeds (P);
      Lemma_Distance_Within (P.Accel, Stage_1, DT_1, Stage_2, DT_2, Distance_Rate (P));
   end Lemma_Distance_Accel;

   procedure Lemma_Distance_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Decel, Stage_1, DT_1) and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Distance_Holds (P, Slowing_Down, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
   begin
      Lemma_Speeds (P);
      Lemma_Distance_Within (P.Decel, Stage_1, DT_1, Stage_2, DT_2, Distance_Rate (P));
      pragma
        Assert
          (Distance_In (P, Slowing_Down, Stage_2, DT_2) - Distance_In (P, Slowing_Down, Stage_1, DT_1)
           = State_In (P.Decel, Stage_2, DT_2).Dist - State_In (P.Decel, Stage_1, DT_1).Dist);
      pragma
        Assert
          (Time_Of (P, Slowing_Down, Stage_2, DT_2) - Time_Of (P, Slowing_Down, Stage_1, DT_1)
           = Continuity.Time_Of (P.Decel, Stage_2, DT_2) - Continuity.Time_Of (P.Decel, Stage_1, DT_1));
   end Lemma_Distance_Decel;

   procedure Lemma_Distance_Coast
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then DT_1 >= 0.0 and then DT_2 >= 0.0,
     Post => Distance_Holds (P, Coasting, Stage_1, DT_1, Coasting, Stage_2, DT_2)
   is
      K    : constant Real := Distance_Rate (P);
      Peak : constant Real := P.Decel.Vs;
   begin
      Lemma_Speeds (P);
      if DT_1 <= DT_2 then
         Lemma_Scaled_Change (Peak, K, DT_1, DT_2);
         pragma Assert (abs (Peak * DT_2 - Peak * DT_1) <= K * (DT_2 - DT_1));
         pragma
           Assert (abs (Time_Of (P, Coasting, Stage_2, DT_2) - Time_Of (P, Coasting, Stage_1, DT_1)) = DT_2 - DT_1);
      else
         Lemma_Scaled_Change (Peak, K, DT_2, DT_1);
         pragma Assert (abs (Peak * DT_2 - Peak * DT_1) = abs (Peak * DT_1 - Peak * DT_2));
         pragma Assert (abs (Peak * DT_2 - Peak * DT_1) <= K * (DT_1 - DT_2));
         pragma
           Assert (abs (Time_Of (P, Coasting, Stage_2, DT_2) - Time_Of (P, Coasting, Stage_1, DT_1)) = DT_1 - DT_2);
      end if;
      pragma
        Assert
          (Distance_In (P, Coasting, Stage_2, DT_2) - Distance_In (P, Coasting, Stage_1, DT_1)
           = Peak * DT_2 - Peak * DT_1);
   end Lemma_Distance_Coast;

   procedure Lemma_Distance_Accel_To_Coast
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then DT_2 >= 0.0 and then DT_2 <= P.Coast,
     Post => Distance_Holds (P, Speeding_Up, Stage_1, DT_1, Coasting, Stage_2, DT_2)
   is
      A      : constant Ramp := P.Accel;
      K      : constant Real := Distance_Rate (P);
      Peak   : constant Real := P.Decel.Vs;
      T      : constant Real := Continuity.Time_Of (A, Stage_1, DT_1);
      Before : constant Real := Total_Time (A) - T;
      X      : constant Real := Travel (A) - State_In (A, Stage_1, DT_1).Dist;
   begin
      Lemma_Speeds (P);
      Lemma_End_Distance (A);
      Continuity.Lemma_Time_In_Ramp (A, Stage_1, DT_1);
      Lemma_Distance_Within (A, Stage_1, DT_1, 15, A.T1, K);
      pragma Assert (abs (Continuity.Time_Of (A, 15, A.T1) - T) = Before);
      pragma Assert (abs X <= K * Before);
      Lemma_Scaled_Change (Peak, K, 0.0, DT_2);
      pragma Assert (abs (Peak * DT_2) <= K * DT_2);
      Lemma_Chain (X, Peak * DT_2, K, Before, DT_2);
      pragma
        Assert
          (Distance_In (P, Coasting, Stage_2, DT_2) - Distance_In (P, Speeding_Up, Stage_1, DT_1) = X + Peak * DT_2);
      pragma
        Assert (abs (Time_Of (P, Coasting, Stage_2, DT_2) - Time_Of (P, Speeding_Up, Stage_1, DT_1)) = Before + DT_2);
   end Lemma_Distance_Accel_To_Coast;

   procedure Lemma_Distance_Coast_To_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then DT_1 >= 0.0 and then DT_1 <= P.Coast and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Distance_Holds (P, Coasting, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
      D     : constant Ramp := P.Decel;
      K     : constant Real := Distance_Rate (P);
      Peak  : constant Real := D.Vs;
      After : constant Real := Continuity.Time_Of (D, Stage_2, DT_2);
      Y     : constant Real := State_In (D, Stage_2, DT_2).Dist;
   begin
      Lemma_Speeds (P);
      Lemma_Start_Distance (D);
      Continuity.Lemma_Time_In_Ramp (D, Stage_2, DT_2);
      Lemma_Distance_Within (D, 1, 0.0, Stage_2, DT_2, K);
      pragma Assert (abs (After - Continuity.Time_Of (D, 1, 0.0)) = After);
      pragma Assert (abs Y <= K * After);
      Lemma_Scaled_Change (Peak, K, DT_1, P.Coast);
      Lemma_Chain (Peak * P.Coast - Peak * DT_1, Y, K, P.Coast - DT_1, After);
      pragma
        Assert
          (Distance_In (P, Slowing_Down, Stage_2, DT_2) - Distance_In (P, Coasting, Stage_1, DT_1)
           = Peak * P.Coast - Peak * DT_1 + Y);
      pragma
        Assert
          (abs (Time_Of (P, Slowing_Down, Stage_2, DT_2) - Time_Of (P, Coasting, Stage_1, DT_1))
           = P.Coast - DT_1 + After);
   end Lemma_Distance_Coast_To_Decel;

   procedure Lemma_Distance_Accel_To_Decel
     (P : Complete_Profile; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real)
   with
     Pre  => Is_Profile (P) and then In_Stage (P.Accel, Stage_1, DT_1) and then In_Stage (P.Decel, Stage_2, DT_2),
     Post => Distance_Holds (P, Speeding_Up, Stage_1, DT_1, Slowing_Down, Stage_2, DT_2)
   is
      A      : constant Ramp := P.Accel;
      D      : constant Ramp := P.Decel;
      K      : constant Real := Distance_Rate (P);
      Peak   : constant Real := D.Vs;
      T      : constant Real := Continuity.Time_Of (A, Stage_1, DT_1);
      Before : constant Real := Total_Time (A) - T;
      X      : constant Real := Travel (A) - State_In (A, Stage_1, DT_1).Dist;
      After  : constant Real := Continuity.Time_Of (D, Stage_2, DT_2);
      Y      : constant Real := State_In (D, Stage_2, DT_2).Dist;
   begin
      Lemma_Whole_Time (P);
      Lemma_Speeds (P);
      Lemma_End_Distance (A);
      Lemma_Start_Distance (D);
      Continuity.Lemma_Time_In_Ramp (A, Stage_1, DT_1);
      Continuity.Lemma_Time_In_Ramp (D, Stage_2, DT_2);
      Lemma_Distance_Within (A, Stage_1, DT_1, 15, A.T1, K);
      Lemma_Distance_Within (D, 1, 0.0, Stage_2, DT_2, K);
      pragma Assert (abs (Continuity.Time_Of (A, 15, A.T1) - T) = Before);
      pragma Assert (abs (After - Continuity.Time_Of (D, 1, 0.0)) = After);
      pragma Assert (abs X <= K * Before);
      pragma Assert (abs Y <= K * After);
      Lemma_Scaled_Change (Peak, K, 0.0, P.Coast);
      pragma Assert (abs (Peak * P.Coast) <= K * P.Coast);
      Lemma_Chain (X, Peak * P.Coast, K, Before, P.Coast);
      Lemma_Chain (X + Peak * P.Coast, Y, K, Before + P.Coast, After);
      pragma
        Assert
          (Distance_In (P, Slowing_Down, Stage_2, DT_2) - Distance_In (P, Speeding_Up, Stage_1, DT_1)
           = X + Peak * P.Coast + Y);
      pragma
        Assert
          (abs (Time_Of (P, Slowing_Down, Stage_2, DT_2) - Time_Of (P, Speeding_Up, Stage_1, DT_1))
           = Before + P.Coast + After);
   end Lemma_Distance_Accel_To_Decel;

   procedure Lemma_Distance_Ordered
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   with
     Pre  =>
       Is_Profile (P)
       and then In_Part (P, Part_1, Stage_1, DT_1)
       and then In_Part (P, Part_2, Stage_2, DT_2)
       and then Part_1 <= Part_2,
     Post => Distance_Holds (P, Part_1, Stage_1, DT_1, Part_2, Stage_2, DT_2)
   is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distance_Holds);
      --  Each case below concludes it for its two parts: nothing here needs what it says.
   begin
      case Part_1 is
         when Speeding_Up  =>
            case Part_2 is
               when Speeding_Up  =>
                  Lemma_Distance_Accel (P, Stage_1, DT_1, Stage_2, DT_2);

               when Coasting     =>
                  Lemma_Distance_Accel_To_Coast (P, Stage_1, DT_1, Stage_2, DT_2);

               when Slowing_Down =>
                  Lemma_Distance_Accel_To_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
            end case;

         when Coasting     =>
            if Part_2 = Coasting then
               Lemma_Distance_Coast (P, Stage_1, DT_1, Stage_2, DT_2);
            else
               Lemma_Distance_Coast_To_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
            end if;

         when Slowing_Down =>
            Lemma_Distance_Decel (P, Stage_1, DT_1, Stage_2, DT_2);
      end case;
   end Lemma_Distance_Ordered;

   procedure Lemma_Distance_Lipschitz
     (P       : Complete_Profile;
      Part_1  : Profile_Part;
      Stage_1 : Stage_Index;
      DT_1    : Real;
      Part_2  : Profile_Part;
      Stage_2 : Stage_Index;
      DT_2    : Real)
   is
      T_1 : constant Real := Time_Of (P, Part_1, Stage_1, DT_1);
      T_2 : constant Real := Time_Of (P, Part_2, Stage_2, DT_2);
   begin
      Lemma_Speeds (P);
      if Part_1 <= Part_2 then
         Lemma_Distance_Ordered (P, Part_1, Stage_1, DT_1, Part_2, Stage_2, DT_2);
      else
         Lemma_Distance_Ordered
           (P       => P,
            Part_1  => Part_2,
            Stage_1 => Stage_2,
            DT_1    => DT_2,
            Part_2  => Part_1,
            Stage_2 => Stage_1,
            DT_2    => DT_1);
         pragma Assert (abs (T_2 - T_1) = abs (T_1 - T_2));
      end if;
   end Lemma_Distance_Lipschitz;

   ------------------------------------------------------------------------------------------------------------------
   --  Ramps which differ in their starting speed alone
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Same_Stages (R1, R2 : Ramp; Stage : Stage_Index; DT : Real) is
   begin
      null;
   end Lemma_Same_Stages;

   procedure Lemma_Same_Instant (R1, R2 : Ramp; T : Real) is
   begin
      null;
   end Lemma_Same_Instant;

   procedure Lemma_Advance_Offset (S1, S2 : State; C, DT : Real)
   with
     Pre  => S1.Snap = S2.Snap and then S1.Jerk = S2.Jerk and then S1.Accel = S2.Accel,
     Post =>
       Advance (S1, C, DT).Snap = Advance (S2, C, DT).Snap
       and then Advance (S1, C, DT).Jerk = Advance (S2, C, DT).Jerk
       and then Advance (S1, C, DT).Accel = Advance (S2, C, DT).Accel
       and then Advance (S1, C, DT).Vel - Advance (S2, C, DT).Vel = S1.Vel - S2.Vel
   is
   begin
      null;
   end Lemma_Advance_Offset;
   --  A time of constant crackle adds the same to the velocity of two states which differ in velocity alone.

   procedure Lemma_Start_Speed (R1, R2 : Ramp; Boundary : Boundary_Index)
   with
     Subprogram_Variant => (Decreases => Boundary),
     Pre                => Same_But_Speed (R1, R2),
     Post               =>
       Start_State (R1, Boundary).Snap = Start_State (R2, Boundary).Snap
       and then Start_State (R1, Boundary).Jerk = Start_State (R2, Boundary).Jerk
       and then Start_State (R1, Boundary).Accel = Start_State (R2, Boundary).Accel
       and then Start_State (R1, Boundary).Vel - Start_State (R2, Boundary).Vel = R1.Vs - R2.Vs
   is
   begin
      if Boundary > 1 then
         Lemma_Start_Speed (R1, R2, Boundary - 1);
         pragma Assert (Stage_Crackle (R1, Boundary - 1) = Stage_Crackle (R2, Boundary - 1));
         pragma Assert (Stage_Time (R1, Boundary - 1) = Stage_Time (R2, Boundary - 1));
         Lemma_Advance_Offset
           (Start_State (R1, Boundary - 1),
            Start_State (R2, Boundary - 1),
            Stage_Crackle (R1, Boundary - 1),
            Stage_Time (R1, Boundary - 1));
      end if;
   end Lemma_Start_Speed;
   --  The state at the start of each stage: every stage adds the same to the velocity of either ramp.

   procedure Lemma_Speed_Offset (R1, R2 : Ramp; Stage : Stage_Index; DT : Real) is
   begin
      Lemma_Start_Speed (R1, R2, Stage);
      pragma Assert (Stage_Crackle (R1, Stage) = Stage_Crackle (R2, Stage));
      Lemma_Advance_Offset (Start_State (R1, Stage), Start_State (R2, Stage), Stage_Crackle (R1, Stage), DT);
   end Lemma_Speed_Offset;

   procedure Lemma_Advance_Distance (S1, S2 : State; C, DT : Real)
   with
     Pre  => S1.Snap = S2.Snap and then S1.Jerk = S2.Jerk and then S1.Accel = S2.Accel,
     Post => Advance (S1, C, DT).Dist - Advance (S2, C, DT).Dist = S1.Dist - S2.Dist + (S1.Vel - S2.Vel) * DT
   is
   begin
      pragma Assert ((S1.Vel - S2.Vel) * DT = S1.Vel * DT - S2.Vel * DT);
   end Lemma_Advance_Distance;
   --  A time of constant crackle adds to the distance between two states which differ in velocity and distance
   --  alone the difference of their velocities times it.

   procedure Lemma_Start_Offset (R1, R2 : Ramp; Boundary : Boundary_Index)
   with
     Subprogram_Variant => (Decreases => Boundary),
     Pre                => Same_But_Speed (R1, R2),
     Post               =>
       Start_State (R1, Boundary).Dist - Start_State (R2, Boundary).Dist
       = (R1.Vs - R2.Vs) * Boundary_Time (R1, Boundary)
   is
      V : constant Real := R1.Vs - R2.Vs;
   begin
      if Boundary > 1 then
         Lemma_Start_Offset (R1, R2, Boundary - 1);
         Lemma_Start_Speed (R1, R2, Boundary - 1);
         Continuity.Lemma_Next_Boundary (R1, Boundary - 1);
         pragma Assert (Stage_Crackle (R1, Boundary - 1) = Stage_Crackle (R2, Boundary - 1));
         pragma Assert (Stage_Time (R1, Boundary - 1) = Stage_Time (R2, Boundary - 1));
         Lemma_Advance_Distance
           (Start_State (R1, Boundary - 1),
            Start_State (R2, Boundary - 1),
            Stage_Crackle (R1, Boundary - 1),
            Stage_Time (R1, Boundary - 1));
         pragma
           Assert
             (V * Boundary_Time (R1, Boundary)
              = V * Boundary_Time (R1, Boundary - 1) + V * Stage_Time (R1, Boundary - 1));
      else
         pragma Assert (Boundary_Time (R1, 1) = 0.0);
      end if;
   end Lemma_Start_Offset;

   procedure Lemma_Distance_Offset (R1, R2 : Ramp; Stage : Stage_Index; DT : Real) is
      V : constant Real := R1.Vs - R2.Vs;
   begin
      Lemma_Start_Offset (R1, R2, Stage);
      Lemma_Start_Speed (R1, R2, Stage);
      pragma Assert (Stage_Crackle (R1, Stage) = Stage_Crackle (R2, Stage));
      Lemma_Advance_Distance (Start_State (R1, Stage), Start_State (R2, Stage), Stage_Crackle (R1, Stage), DT);
      pragma Assert (V * Continuity.Time_Of (R1, Stage, DT) = V * Boundary_Time (R1, Stage) + V * DT);
   end Lemma_Distance_Offset;

end Prunt.Motion_Planner.Trajectory.Profile_Model.Complete_Profiles;
