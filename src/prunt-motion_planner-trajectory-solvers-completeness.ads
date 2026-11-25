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

--  Why the profile which Try_Optimal_Full_Profile generates for a regular request is one which Profile_Is_Valid
--  accepts.
--
--  Certificates.Validity says what a profile which Profile_Is_Valid accepts is in exact arithmetic. This package
--  goes the other way round, for the profiles which Try_Optimal_Full_Profile forms: two ramps which the
--  speed-change solver returned for the changes of speed from the starting speed to a peak and from the peak to the
--  end speed, and a coast which makes up what the ramps leave of the distance. The ramps gain the speed asked for
--  to one part in 2**32, so the profile ends at the end speed and covers the distance to less than the one part in
--  10**9 which Profile_Is_Valid allows.
--
--  The lemmas are called from Solvers beside the statements whose values they describe, each with a Boolean
--  which says whether the request is regular: only then do they ask or say anything.

with Prunt.Motion_Planner.Trajectory.Searches;
with Prunt.Motion_Planner.Trajectory.Solvers.Accuracy;

package Prunt.Motion_Planner.Trajectory.Solvers.Completeness
  with SPARK_Mode => On, Ghost, Always_Terminates
is
   use Prunt.Motion_Planner.Reals;

   subtype Real is Prunt.Motion_Planner.Reals.Real;

   ------------------------------------------------------------------------------------------------------------------
   --  The snap peak of a prepared solver
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Snap_Is_Reached (Solver : Delta_V_Solver; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle)
   with Pre => Accuracy.Prepared_Fact (Solver, Am, Jm, Sm, Cm), Post => Snap_Is_Reached (Solver, Sm);
   --  The first phase time of the regions which reach the snap limit is the quotient of the snap and crackle
   --  limits.

   procedure Lemma_Snap_Reached_Set (Before, After : Delta_V_Solver; Sm : Snap)
   with
     Pre  => Snap_Is_Reached (Before, Sm) and then Accuracy.Same_But_Threshold (Before, After),
     Post => Snap_Is_Reached (After, Sm);
   --  Setting the speed above which snap is reached does not change the snap peak.

   ------------------------------------------------------------------------------------------------------------------
   --  A ramp which is solved for a regular request
   --
   --  The change of speed of a ramp is the crackle times its four spans, which are in order: each is at least the
   --  one before it. So it is at least eight times the crackle times the fourth power of the first phase time. A
   --  ramp with a second phase reaches the snap limit, and then gains at least twice that limit times the cube of
   --  its second span; one with a third reaches the jerk limit, and gains at least that limit times the square of
   --  its third span; and one with a fourth reaches the acceleration limit, and gains that limit times its last
   --  span. A speed which each limit alone reaches within 2**16 s therefore bounds every phase time by little more
   --  than that, far below the 24 hours at which the bisection of a second phase time gives up: so the ramp gains
   --  no less than was asked for.
   ------------------------------------------------------------------------------------------------------------------

   function Gain_Is_Exact (Cm : Crackle; Times : Feedrate_Profile_Times; Speed_Change : Velocity) return Boolean
   is (Gain_Is_At_Most (Cm, Times (1), Times (2), Times (3), Times (4), Speed_Change)
       and then Gain_Is_At_Least (Cm, Times (1), Times (2), Times (3), Times (4), Speed_Change));
   --  The exact ramp of Times changes speed by Speed_Change, to Solved_Tolerance either way.

   procedure Lemma_Solved_Ramp
     (Solver            : Delta_V_Solver;
      Times             : Feedrate_Profile_Times;
      From, To, Max_Vel : Velocity;
      Am                : Acceleration;
      Jm                : Jerk;
      Sm                : Snap;
      Cm                : Crackle;
      Regular           : Boolean)
   with
     Pre  =>
       (if Regular
        then
          Solver_In_Domain (Solver)
          and then Times_In_Range (Times)
          and then Limits_In_Domain (Am, Jm, Sm, Cm)
          and then From >= No_Speed
          and then From <= To
          and then To <= Max_Vel
          and then Max_Vel <= Speed_Max
          and then Solve_Is_Sound (Solver, abs (From - To), Times (1), Times (2), Times (3), Times (4))
          and then Solve_Is_Structured (Solver, Times (1), Times (2), Times (3), Times (4))
          and then Accuracy.Holds_Limits (Solver, Am, Jm, Cm)
          and then Solver_Is_Consistent (Solver)
          and then Snap_Is_Reached (Solver, Sm)
          and then Speed_Is_Regular (Max_Vel, Am, Jm, Sm, Cm)),
     Post => (if Regular then Ramp_Is_Short (Times) and then Gain_Is_Exact (Cm, Times, abs (From - To)));
   --  The ramp which a prepared solver returns for the change of speed between From and To, neither above a
   --  highest speed which is regular for the limits, is short, and changes speed by what was asked.

   ------------------------------------------------------------------------------------------------------------------
   --  The two ramps of a profile
   ------------------------------------------------------------------------------------------------------------------

   Peak_Min : constant Velocity := Velocity (2#1.0#E-200);
   --  The smallest peak for which a profile is shown to be valid. The peak of a profile for a regular request is
   --  far above it.

   function Speeds_Are_Ordered (Start_Vel, Peak, End_Vel : Velocity; Cm : Crackle) return Boolean
   is (Start_Vel >= No_Speed
       and then Start_Vel <= Peak
       and then End_Vel >= No_Speed
       and then End_Vel <= Peak
       and then Peak <= Speed_Max
       and then Cm >= Crackle_Limit_Min
       and then Cm <= Crackle_Limit_Max);
   --  A profile from Start_Vel to End_Vel may peak at Peak.

   function Ramps_Are_Sound
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Cm                             : Crackle) return Boolean
   is (Ramp_Is_Short (Accel)
       and then Ramp_Is_Short (Decel)
       and then Gain_Is_Exact (Cm, Accel, abs (Start_Vel - Peak))
       and then Gain_Is_Exact (Cm, Decel, abs (End_Vel - Peak))
       and then Accel_Distance = Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel)
       and then Decel_Distance = Fast_Distance_At_Max_Time (Decel, -Cm, Peak))
   with
     Pre =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then Speeds_Are_Ordered (Start_Vel, Peak, End_Vel, Cm);
   --  Accel and Decel are short ramps which change speed from Start_Vel to Peak and from Peak to End_Vel, and the
   --  two distances are theirs as Try_Optimal_Full_Profile computes them.

   procedure Lemma_Ramps_Are_Sound
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Cm                             : Crackle;
      Regular                        : Boolean)
   with
     Pre  =>
       (if Regular
        then
          Times_In_Range (Accel)
          and then Times_In_Range (Decel)
          and then Speeds_Are_Ordered (Start_Vel, Peak, End_Vel, Cm)
          and then Accel_Distance = Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel)
          and then Decel_Distance = Fast_Distance_At_Max_Time (Decel, -Cm, Peak)
          and then Ramp_Is_Short (Accel)
          and then Gain_Is_Exact (Cm, Accel, abs (Start_Vel - Peak))
          and then
            (if Start_Vel = End_Vel
             then Decel = Accel
             else Ramp_Is_Short (Decel) and then Gain_Is_Exact (Cm, Decel, abs (End_Vel - Peak)))),
     Post =>
       (if Regular then Ramps_Are_Sound (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Cm));
   --  The ramps as Try_Optimal_Full_Profile forms them: between equal speeds the deceleration ramp is the
   --  acceleration ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  The coast
   ------------------------------------------------------------------------------------------------------------------

   Fit_Slack   : constant := 2.0**(-50);
   Fit_Residue : constant := 2.0**(-590);
   --  How far, as a fraction of the distance and in millimetres, the two ramps as they are computed can be above
   --  the distance when their rounded sum is not.

   Coast_Slack   : constant := 2.0**(-49);
   Coast_Residue : constant := 2.0**(-589);
   --  How far the coast as it is computed, at the peak, can be from what the two ramps leave of the distance.

   function Ramps_Fit
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle) return Boolean
   is (Speeds_Are_Ordered (Start_Vel, Peak, End_Vel, Cm)
       and then Peak >= Peak_Min
       and then Distance >= Distance_Min
       and then Distance <= Distance_Max
       and then R (Distance) <= R (Peak) * Regular_Coast_Time
       and then Ramps_Are_Sound (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Cm)
       and then Accel_Distance + Decel_Distance <= Distance)
   with
     Pre =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max;
   --  The two ramps to and from Peak are sound, and together they are no longer than Distance, which is not too
   --  long to be coasted at Peak.

   function Coast_Is_Sound
     (Coast : Time; Distance, Accel_Distance, Decel_Distance : Length; Peak : Velocity) return Boolean
   is (Coast >= No_Time
       and then Coast <= Regular_Coast_Time_Max
       and then
         abs (R (Peak) * R (Coast) - (R (Distance) - R (Accel_Distance) - R (Decel_Distance)))
         <= Coast_Slack * R (Distance) + Coast_Residue);
   --  Coasting at Peak for Coast makes up what the two ramps leave of Distance.

   procedure Lemma_Remainder_Is_Bounded
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then abs Distance <= Distance_Max
       and then
         (if Regular
          then Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm)),
     Post =>
       (if Regular
        then
          Distance - Accel_Distance - Decel_Distance <= Checked.Quotient_Distance_Max
          and then Peak >= Checked.Quotient_Speed_Min);
   --  What the ramps leave of the distance, which Try_Optimal_Full_Profile divides by the peak, is within the
   --  bounds for which Checked.Divide does not raise, if it is not negative. Where the rounded sum of the ramps is
   --  the distance, what is left can be below zero by a rounding, and is then taken as zero.

   procedure Lemma_Coast_Divided
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Remainder                      : Length;
      Coast                          : Time;
      Regular                        : Boolean)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then abs Distance <= Distance_Max
       and then
         (if Regular
          then
            Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm)
            and then
              (if Distance - Accel_Distance - Decel_Distance >= 0.0 * mm
               then Remainder = Distance - Accel_Distance - Decel_Distance
               else Remainder = 0.0 * mm)
            and then Checked.Quotient_Is_Bounded (Remainder, Peak)
            and then Coast = Checked.Bounded_Quotient (Remainder, Peak)),
     Post => (if Regular then Coast_Is_Sound (Coast, Distance, Accel_Distance, Decel_Distance, Peak));
   --  The coast as Try_Optimal_Full_Profile computes it: Remainder is what the ramps leave of the distance, or
   --  zero where that is below zero.

   procedure Lemma_Coast_None
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Coast                          : Time;
      Regular                        : Boolean)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then abs Distance <= Distance_Max
       and then
         (if Regular
          then
            Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm)
            and then not (Accel_Distance + Decel_Distance < Distance)
            and then Coast = No_Time),
     Post => (if Regular then Coast_Is_Sound (Coast, Distance, Accel_Distance, Decel_Distance, Peak));
   --  No coast, where the rounded sum of the two ramps is the distance.

   ------------------------------------------------------------------------------------------------------------------
   --  The profile is valid
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Profile_Is_Valid
     (Profile                        : Feedrate_Profile;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean)
   with
     Pre  =>
       Times_In_Range (Profile.Accel)
       and then Times_In_Range (Profile.Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then Validity_Inputs_Are_Bounded (Distance, Start_Vel, End_Vel, Cm)
       and then
         (if Regular
          then
            Ramps_Fit
              (Profile.Accel, Profile.Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm)
            and then Coast_Is_Sound (Profile.Coast, Distance, Accel_Distance, Decel_Distance, Peak)),
     Post =>
       (if Regular
        then Profile_Is_Valid (Profile, Distance, Start_Vel, End_Vel, Cm) and then Profile_Is_Short (Profile));
   --  A profile of two sound ramps to and from a peak, which fit in the distance, and of a coast which makes up
   --  what they leave of it, is one which Profile_Is_Valid accepts.

   ------------------------------------------------------------------------------------------------------------------
   --  The peak which the search finds
   --
   --  Where the ramps to and from the highest speed do not fit in the distance, Try_Optimal_Full_Profile searches
   --  for the highest peak whose ramps do. The certificate of the search names a peak above the one found, within
   --  one part in 2**40 of it or the next machine number, whose ramps do not fit. The ramps of a peak travel no
   --  further than at the peak for as long as they last, so the distance is at most that peak times the longest
   --  that two ramps for a regular request can last: the peak found is not tiny, and coasting at it for what its
   --  ramps leave of the distance takes no longer than that.
   ------------------------------------------------------------------------------------------------------------------

   Reach_Time : constant := 2.0**23;
   --  Two ramps for a regular request, and the rounding of their distances, last no longer, in seconds.

   function Reaches (Distance : Length; Peak : Dimensioned_Float) return Boolean
   is (R (Distance) <= Reach_Time * R (Peak));
   --  Travel at Peak for Reach_Time covers Distance.

   procedure Lemma_Ramps_Reach
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then abs Distance <= Distance_Max
       and then
         (if Regular
          then
            Speeds_Are_Ordered (Start_Vel, Peak, End_Vel, Cm)
            and then Distance >= Distance_Min
            and then Ramps_Are_Sound (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Cm)),
     Post => (if Regular and then Accel_Distance + Decel_Distance > Distance then Reaches (Distance, Peak));
   --  Sound ramps which are longer than the distance.

   Close_Slack   : constant := 2.0**(-39);
   Close_Residue : constant := 2.0**(-1000);

   function Close_Above (High, Low : Dimensionless) return Boolean
   with
     Pre  => Low >= 0.0 and then Low <= High and then High <= 2#1.0#E80,
     Post =>
       Close_Above'Result = Searches.Is_Close (High, Low, 2.0**(-40))
       and then (if Close_Above'Result then R (High) <= R (Low) + Close_Slack * R (Low) + Close_Residue);
   --  Searches.Is_Close for the tolerance of the search for the peak, with what it says of the reals which the
   --  two values denote. This is a function, so that what it says is known of a value which a quantifier ranges
   --  over.

   Found_Reach_Time : constant := 2.0**24;

   procedure Lemma_Peak_Is_Reached (Low : Dimensionless; Distance : Length)
   with
     Pre  =>
       Low >= 0.0
       and then Low <= 2#1.0#E80
       and then To_Bits (Low) < Last_Pattern
       and then Distance >= Distance_Min
       and then Distance <= Distance_Max
       and then
         (for some Pattern in Bits range To_Bits (Low) + 1 .. Last_Pattern =>
            To_Real (Pattern) > Low
            and then To_Real (Pattern) <= 2#1.0#E80
            and then Reaches (Distance, To_Real (Pattern))
            and then (Pattern = To_Bits (Low) + 1 or else Close_Above (To_Real (Pattern), Low))),
     Post => Low >= 2#1.0#E-200 and then R (Distance) <= Found_Reach_Time * R (Low);
   --  A peak just below one which reaches the distance nearly reaches it, and is not tiny.

   procedure Lemma_Found_Peak
     (Found : Dimensionless; Peak, Max_Vel : Velocity; Distance : Length; Searched : Boolean; Regular : Boolean)
   with
     Pre  =>
       (if Regular
        then
          Found >= 0.0
          and then Found <= 2#1.0#E80
          and then Accuracy.Same (Peak, Found)
          and then Max_Vel >= Speed_Min
          and then Max_Vel <= Speed_Max
          and then Distance >= Distance_Min
          and then Distance <= Distance_Max
          and then R (Distance) <= R (Max_Vel) * Regular_Coast_Time
          and then
            (if Searched
             then
               To_Bits (Found) < Last_Pattern
               and then
                 (for some Pattern in Bits range To_Bits (Found) + 1 .. Last_Pattern =>
                    To_Real (Pattern) > Found
                    and then To_Real (Pattern) <= 2#1.0#E80
                    and then Reaches (Distance, To_Real (Pattern))
                    and then (Pattern = To_Bits (Found) + 1 or else Close_Above (To_Real (Pattern), Found)))
             else Accuracy.Same (Found, Max_Vel))),
     Post => (if Regular then Peak >= Peak_Min and then R (Distance) <= R (Peak) * Regular_Coast_Time);
   --  The peak which the search found, as a number of mm/s and as the speed Peak, is one at which what is left
   --  of the distance can be coasted: either the search had a bracket to look in, and its certificate names a
   --  peak just above the one found which reaches the distance, or the peak is the highest speed itself.

   procedure Lemma_Left_Over (D, A, B : Dimensioned_Float)
   with
     Pre  => abs D <= 2#1.0#E80 and then abs A <= 2#1.0#E970 and then abs B <= 2#1.0#E970 and then A + B < D,
     Post => D - A - B >= 0.0;
   --  Two distances whose rounded sum is less than a third leave something of it, as differences are rounded:
   --  rounding keeps the order of what it rounds, and leaves a machine number as it is.

   procedure Lemma_Same_Real (X, Y : Dimensioned_Float)
   with Pre => X = Y, Post => R (X) = R (Y);
   --  Equal floating-point values, such as a speed and the number of mm/s in it, denote the same real.

end Prunt.Motion_Planner.Trajectory.Solvers.Completeness;
