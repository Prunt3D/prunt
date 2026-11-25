# The SPARK feedrate profile generator

`Prunt.Motion_Planner.Trajectory` is Prunt's feedrate profile (trajectory) generator, written in SPARK: the 15-phase
bounded-crackle ramp, the solvers for the fastest ramp and the fastest complete profile under acceleration, jerk,
snap and crackle limits, and the evaluation of a profile at a time. The planner uses `Trajectory.Profiles` and
`Trajectory.Solvers` directly. The workspace bounds and the mixed-derivative limit solver of `Prunt.Motion_Planner`,
and the rest of `Prunt.Motion_Planner.Planner`, are not in SPARK.

`./prove.sh` proves every check of these units at level 2, with no `pragma Assume` and no justified check.

## What is proved

### The exact ramp (`Profile_Model` and its children; ghost code over exact reals)

`Profile_Model` defines a ramp the way the comment on `Feedrate_Profile_Times` describes it: fifteen stages of
constant crackle, each quantity the exact integral of the one before. For every ramp with nonnegative phase times,
every stage and every time within the stage:

1. **Limits** (`Derivatives.Lemma_Limits`). Snap never exceeds `C * T1` in magnitude, jerk never
   `C * T1 * (T1 + T2)` and acceleration never `C * T1 * (T1 + T2) * (2 * T1 + T2 + T3)`, and acceleration never
   opposes the crackle of the first stage. These are the three "maximum" formulas of the comment, proved for every
   instant rather than observed.
2. **Rest at the end** (`Derivatives.Lemma_Ends_At_Rest`). Snap, jerk and acceleration are zero at the end of a
   ramp, so ramps and coasting join without a discontinuity.
3. **End formulas** (`Motion.Lemma_End`). The velocity changes by
   `C * T1 * (T1 + T2) * (2 * T1 + T2 + T3) * (4 * T1 + 2 * T2 + T3 + T4)` and the distance is the duration times the
   mean of the starting and final velocities: what `Fast_Velocity_At_Max_Time` and `Fast_Distance_At_Max_Time`
   compute.
4. **Monotone motion** (`Motion.Lemma_Velocity_Range`, `Lemma_Distance_Range`). The velocity is between its starting
   and final values at every instant, and between two nonnegative speeds the distance is between zero and the travel:
   a ramp never overshoots and never moves backwards.
5. **The formulas of the code** (`Formulas`, `Motion.Lemma_Checkpoint_4/8/12`). Each of the 60 stage polynomials of
   `Snap_At_Time`, `Jerk_At_Time`, `Acceleration_At_Time` and `Velocity_At_Time`, written in the spec with the
   grouping and coefficients of the code, is exactly the integral of the stage, and the three closed-form states
   from which `Distance_At_Time` starts are exactly the state of the ramp there.
6. **No turning within a stage** (`Derivatives.Lemma_Stage_Signs`, `Lemma_Stage_Monotone`, `Lemma_Stage_Range`).
   Snap and jerk keep one sign through each stage, and snap, jerk and acceleration each move one way within a
   stage, so each lies between its values at the two ends of the stage.
7. **The fastest ramp of the family** (`Optimality`). With the spans `a = T1`, `b = T1 + T2`,
   `c = 2 T1 + T2 + T3`, `d = 4 T1 + 2 T2 + T3 + T4`, a ramp has the peaks `C a`, `C a b`, `C a b c`, the change
   of speed `C a b c d` and the duration `a + b + c + d`, and its phase times are nonnegative exactly when
   `b >= a`, `c >= a + b` and `d >= a + b + c`. A ramp is *saturating* when each span is as long as its limit or
   the ordering allows, which is how the solvers build one. No ramp of the family within the same limits reaches
   the same change of speed in less time (`Lemma_Saturating_Is_Fastest`), or covers the same distance from the
   same starting speed in less time (`Lemma_Saturating_Is_Fastest_Over_Distance`); two saturating ramps for the
   same change of speed have the same phase times; and the thirteen cases of the speed-change solver and the
   candidates of the distance solver are saturating (`Lemma_Delta_V_Case_Is_Fastest`,
   `Lemma_Distance_Case_Is_Fastest`, `Lemma_Region_1_Is_Saturating` to `Lemma_Region_5_Is_Saturating`). This is
   about the fifteen-stage family and exact phase times: it does not say that no other motion with bounded
   crackle is faster. A ramp of four accelerating arcs, which the family does not contain, can be faster.
   [The optimality proof](spark_trajectory_optimality.md) gives the argument on paper.

These are theorems of exact arithmetic. They say what the phase times mean, not how the floating-point evaluation
rounds.

### The executable code

Each subprogram has a precondition describing a *proved domain* of magnitudes, far beyond any that a machine can
have: phase and coast times up to 2**165 s, crackle up to 2**100 mm/s^5 and a starting speed up to 2**100 mm/s for
the evaluation functions, and derivative limits, speeds and distances which are zero or within 2**-80 to 2**80 of
their units for the solvers (the constants are in the specs). For arguments within it GNATprove proves:

- **No run-time errors.** No overflow, division by zero or range violation in the evaluation functions, the ramp end
  formulas, the solvers and the search; every `raise` in a function is unreachable; every loop and recursion
  terminates. `Try_Optimal_Full_Profile` raises nothing but `Constraint_Error`, and nothing at all for a regular
  request (below).
- **Bounds of the whole-profile evaluators** (postconditions of the `Feedrate_Profile` overloads of the
  `*_At_Time` functions). As for a single ramp: the crackle is within `abs Max_Crackle`; snap, jerk and
  acceleration are within `Evaluated_Snap_Max`, `Evaluated_Jerk_Max` and `Evaluated_Acceleration_Max`; the
  velocity is within `Evaluated_Profile_Gain_Max` of the starting speed; and the distance is within
  `Evaluated_Profile_Travel_Max` of the travel at the starting speed for `Profile_Time_Max`. These bound
  magnitudes over the proved domain, not errors.
- **The search certificate** (`Searches.Largest_Nonpositive`). The result is the lower end of the bracket or a point
  at which the residual was found nonpositive, and with a zero tolerance the next machine number above it is the
  upper end or a point at which the residual was found positive. For any tolerance there is a machine number above
  the result which is the upper end or a point at which the residual was found positive, and which is the next
  machine number or no further from the result than the tolerance, as a fraction of it.
- **The two bisections of a phase time** (`Distance_Is_Bisected`, `Gain_Is_Bisected`). The distance solver and the
  snap-limited case of the speed-change solver return a phase time for which the ramp, as the end formula computes
  it, does not exceed what was asked, while with the next machine number in its place it does, unless that number
  is the cap of 24 hours. The end formulas are functions of the four phase times for this
  (`Profiles.Distance_Formula`, `Velocity_Formula`).
- **Solver results.** Every phase time returned by a ramp solver is nonnegative and bounded, a prepared solver holds
  no recorded failure, and a complete profile which `Try_Optimal_Full_Profile` returns as reachable has passed
  `Profile_Is_Valid`. When it reports that the end speed cannot be reached, the limits are positive and the
  distance is less than the direct ramp from the start speed to the end speed covers (`Direct_Ramp_Distance`).
- **The speed-change solver respects the limits and gains the speed asked for** (postconditions of
  `Prepare_Delta_V` and of every `Optimal_Profile_For_Delta_V`, with `Solvers.Accuracy` and `Rounding.Relative`).
  For positive limits anywhere in the proved domain and a change of speed up to 2**80: at every instant of the
  exact ramp of the phase times returned, crackle is within its limit and snap, jerk and acceleration are within
  theirs to one part in 2**29 (`Ramp_Is_Within_Limits`); and the exact ramp changes speed by what was asked, to
  one part in 2**32 and 2**-700 mm/s (`Gain_Is_At_Most`, `Gain_Is_Reached`). It never gains more. It gains less
  only where its second phase time is the machine number below 24 hours, which is where the bisection of the
  snap-limited case stops when 24 hours are not enough. The proof is a rounding analysis of each of the five
  regions and thirteen cases: the saturated ramp which `Prepare_Delta_V` forms has its peaks within the limits
  (`Solver_Is_Consistent`, `Snap_Is_Within`), and a solve returns a ramp whose spans are within those of the
  saturated ramp (`Solve_Is_Sound`).
- **The distance solver respects the limits and covers the distance** (postcondition of
  `Optimal_Profile_For_Distance`, with `Accuracy.Lemma_Distance_Solve` and `Lemma_Distance_Covered`). For
  positive limits anywhere in the proved domain, the same statement about the limits as for the speed-change
  solver. The solver bisects one phase time of the longest of its candidates which is too short; the candidate
  after it was not too short, so the bisected ramp travels no further, and its spans are within the saturated
  ones. The first two phase times of a saturated ramp are at most 2**100 s whatever the limits, which the bound
  of the rounding of a ramp's travel needs; the third can be far longer, and then the phase time bisected below
  the cap of 24 hours cannot pass it. The exact ramp of the result also covers the distance asked for, to one
  part in 2**43 and 2**-598 mm (`Travel_Is_At_Most`, `Travel_Is_At_Least`, `Distance_Is_Covered`): it never
  travels further, and falls short only where the bisected phase time is the machine number below 24 hours.
  For a ramp whose last phase is bisected after a long third one, the travel is bounded relatively through a
  bound of its gain instead of its times (`Profiles.Lemma_Long_Travel_Is_Near`).
- **A complete profile respects the limits and the highest speed** (postcondition of
  `Try_Optimal_Full_Profile`, with `Certificates.Validity.Lemma_Limits_At_Every_Instant_Of_Profile` and
  `Lemma_Speed_At_Every_Instant`). For a reachable result with positive limits in the proved domain, both ramps of
  the exact profile are within the limits at every instant, to one part in 2**29. For any reachable result the
  exact profile never moves faster than it coasts, and it coasts at no more than `Max_Vel`, to one part in 2**31
  and 2**-699 mm/s: the acceleration ramp is solved for a speed change which is rounded once, and gains that to
  one part in 2**32.
- **A regular request is always answered** (exceptional case of `Try_Optimal_Full_Profile`:
  `Constraint_Error => not Request_Is_Regular (...)`, with `Solvers.Completeness`). A request is *regular* when
  its limits are positive and within the proved domain; the highest speed is at least 2**-80 mm/s and could be
  reached within 2**16 s under each limit alone (`Speed_Is_Regular`: `Max_Vel` at most 2**16 s times the
  acceleration limit, 2**32 s**2 times the jerk limit, 2**49 s**3 times the snap limit and 2**67 s**4 times the
  crackle limit); the starting and end speeds are between zero and the highest speed; the distance is within
  2**-80 to 2**80 mm; and the distance takes at most 2**96 s at the highest speed. For such a request the
  function returns a profile which `Profile_Is_Valid` accepts, or reports that the end speed cannot be reached:
  none of its `raise` statements is reached, the last one included, and neither coast division overflows.
  Larger limits and lower speeds keep a request regular, so a limit which is set so high that it never binds
  does not make a request irregular. The proof has four parts. No phase time of a ramp solved for a regular
  request is much longer than 2**16 s, because the change of speed bounds each span through the peak which that
  span reaches (`Solve_Is_Structured`, `Snap_Is_Reached`); so no bisected phase time is near the cap of 24
  hours, and each ramp gains the speed asked for to one part in 2**32 both ways (`Lemma_Solved_Ramp`).
  `Profile_Is_Valid` accepts a profile which meets its comparisons (`Meets_Validity_Checks`, the converse of
  what it was proved to establish). The rounding of the coast and of the two end formulas, with the accuracy
  of the two ramps, leaves the travel and the final speed within the 1.0E-9 which those comparisons allow
  (`Completeness.Lemma_Profile_Is_Valid`). And where the peak is searched for, the certificate of the search
  bounds the peak found from below, at 2**-200 mm/s, and the coast which it leaves from above
  (`Lemma_Found_Peak`).
- **From the request to the exact profile** (`Certificates.Validity.Lemma_Regular_Request_Is_Met`). A reachable
  result of a regular request has phase times of at most 2**17 s and a coast of at most 2**97 s
  (`Profile_Is_Short`, in the postcondition of `Try_Optimal_Full_Profile`), which is within what the validity
  theorem below needs. So from the request being regular and the result being reachable alone: the exact
  profile covers the distance asked for and ends at the end speed asked for, each to within 1.01 parts in
  10**9; it never moves faster than `Max_Vel`, to one part in 2**31; and at every instant of either ramp the
  crackle is within its limit and snap, jerk and acceleration are within theirs to one part in 2**29.
- **The end formulas against the exact ramp** (postconditions of `Fast_Velocity_At_Max_Time` and
  `Fast_Distance_At_Max_Time`, with `Rounding`). For phase times up to 2**100 s, crackle up to 2**80 and a starting
  speed up to 2**500, the floating-point end speed and end distance of a ramp are within 2**-44 of the size of
  their terms from those of the exact ramp, plus 2**-700 mm/s and 2**-600 mm where a product underflows.
- **The prepared distance is the distance** (`Lemma_Prepared_Distance`). `Distance_At_Time (Prepare (Profile,
  Max_Crackle, Start_Vel), T)` equals `Distance_At_Time (Profile, T, Max_Crackle, Start_Vel)` for every ramp of
  the proved domain and every time within it. Inside the package this is the refined postcondition of the
  unprepared function. `Prepare` returns a table for which the prepared function is free of run-time errors
  (`Is_Prepared`).
- **The table of a prepared ramp is in order** (`Lemma_Prepared_Is_Ordered`, sections 3.1 to 3.4 of
  [the monotonicity proof](spark_trajectory_monotonicity.md)). As rounded: no stage ends before an earlier one does,
  the stage which `Stage_At` selects starts at or before the time and is not an earlier stage for a later time, the
  closed form at the start of stage 4 is not negative and that at the start of stage 8 is not below it, the two
  limits which the gain of a stage is kept between are in order, and the upper limit of a stage is at most the
  lower limit of the next.
- **The distance does not decrease if the stage polynomial does not** (`Lemma_Distance_Is_Monotone`, sections
  3.5 and 3.6). For a prepared ramp which speeds up from a speed which is not negative or slows down to one, whose
  table is in order, and two times of it in order: if both are evaluated in the same stage and the compensated
  polynomial of that stage is no smaller for the later of the two times into the stage, the distance at the
  later time is no smaller. That condition (`Stages_Are_Monotone`) is a hypothesis which nothing proves or
  assumes. It is stated for the two times, not for the whole stage, because a quantified expression cannot range
  over floating-point numbers.
- **Snap, jerk, acceleration and velocity of a ramp against the exact ramp** (`Profiles.Evaluation_Bounds`:
  `Lemma_Snap_Error`, `Lemma_Jerk_Error`, `Lemma_Acceleration_Error`, `Lemma_Velocity_Error`, with
  `Stage_Rounding` and `Profile_Model.Continuity`). For phase times up to 2**100 s, crackle up to 2**80 and a
  starting speed up to 2**500 (`Rounding_Is_Bounded`), a time T of the ramp, and any instant of the exact ramp
  which is at the time that T denotes, or at the end of the exact ramp if T is past it (`Is_Instant`; there is
  always one, `Lemma_Instant`): with C the crackle and D the exact duration of the ramp, `Snap_At_Time` is
  within 2**-40 * |C| * D of the exact snap, `Jerk_At_Time` within 2**-39 * |C| * D**2 of the exact jerk,
  `Acceleration_At_Time` within 2**-38 * |C| * D**3 of the exact acceleration, and `Velocity_At_Time` within
  2**-36 * (|Vs| + |C| * D**4) of the exact velocity, each plus a residue of at most 2**-630 where a product
  underflows. The scale is the crackle times a power of the duration of the whole ramp, not the peak of the
  quantity: the functions compare the time with rounded sums of the phase times and subtract one of them, so
  they evaluate at a time which is off by a few units in the last place of the duration, and for a ramp whose
  first phase is far shorter than the whole a bound relative to the peak would be false. The proof has three
  parts. Each rounded stage boundary is close to the exact boundary (`Boundary_Tracked`), so the stage selected
  and the time into it are the exact ones to within 2**-44 of the duration (`Selected`). Each of the
  sixty stage formulas, as rounded, is within its bound of the exact formula at that time into the stage
  (`Snap_Tracked` and its like, stage by stage as the functions recurse). And the exact ramp moves by no more
  than its steepest rate times a difference of times, also across stages and a little outside a stage
  (`Continuity.Lemma_Lipschitz`, `Lemma_Extension`). The postconditions of the four functions carry the
  certificates (`Snap_Certified` and its like) which the lemmas unfold.
- **`Distance_At_Time` against the stage which it evaluates** (`Lemma_Distance_Is_Local`, with `Evaluation` and
  its children). For phase times up to 2**80 s, crackle up to 2**80 and a starting speed up to 2**400
  (`Evaluation_Is_Bounded`), the distance of a ramp at a time, and so that of a prepared ramp, is within one part
  in 2**40 of the magnitude of its terms, and 2**-149 mm, of the sum which it is meant to form
  (`Distance_Is_Local`). For a ramp which is evaluated forwards that sum is the travel at the starting speed
  plus the exact distance of the ramp from rest at the time into the stage which the evaluation selected
  (`Evaluated_Stage`, `Evaluated_Offset`), and that time is within the stage. For a ramp which slows down, and
  is evaluated backwards, it is the exact travel of the whole ramp from the speed it ends at less the same sum
  for the time which is left, and not below zero. Two statements carry it. Every stage of the table which
  `Prepare` builds holds the state of the exact ramp from rest at the start of the stage, and the limits which
  the gain of the stage is kept between are on the sound side of the exact ends of the stage
  (`Lemma_Table_Is_Exact`). And the compensated polynomial of a stage is within one part in 2**44 of the
  magnitude of its terms (`Local_Is_Accurate`). That is the bound of the standard model of rounding, in which
  each operation is relatively within 2**-53: it shows that the compensated value is no worse than the plain
  Horner scheme's, not that the compensation gains accuracy, which rests on the exactness of the error terms.
  The statement is about what the evaluation selected. The next one says how that stands to the exact ramp at
  the exact time.
- **`Distance_At_Time` of a ramp against the exact ramp** (`Profiles.Distance_Bounds.Lemma_Distance_Error`, with
  `Lemma_Distance_Selection`, `Profile_Model.Reflection` and `Evaluation.Scale`). For the same ramps
  (`Evaluation_Is_Bounded`), a time T of the ramp, and any instant of the exact ramp at the time which T denotes,
  or at its end if T is past it: with C the crackle, Vs the starting speed and D the exact duration of the ramp,
  the distance at T, and so that of a prepared ramp, is within 2**-37 * (|Vs| + |C| * D**4) * D, and
  2**-148 mm, of the distance of the exact ramp there. The statement has the form of those of the other four
  functions, and holds for every ramp: one which speeds up, one which slows down and is evaluated backwards from
  its final speed, and one which slows down to below zero and is evaluated forwards. As for the other functions
  the scale is that of the terms, the travel at the starting speed and the crackle times the fifth power of the
  duration, not the distance itself. The proof has four parts. The sums of phase times which `Ramp_Bounds`
  compares the time with are the boundaries which `Stage_Rounding` tracks (`Bounds_Tracked`), so the stage
  selected and the time into it, which is the smaller of a rounded difference and the length of the stage, stand
  for the exact time to within 2**-44 of the duration (`Selection_Is_Close`, `Lemma_Selected_Capped`); for a ramp
  evaluated backwards that time is the rounded duration less the time, and the speed it is evaluated from is the
  final speed as rounded (`Shape_Is_Known`). The exact ramp from a starting speed is the ramp from rest, or its
  opposite, with travel at the starting speed added, and a ramp is the same backwards: the mirrored instant has
  the same snap and acceleration, the opposite jerk, and velocities which add up to the sum of the starting and
  final speeds (`Reflection.Lemma_From_Rest`, `Lemma_Reflected`). The magnitude of the terms of a stage, which
  the stage-local bound is relative to, is at most three times the crackle times the fifth power of the duration
  (`Scale.Lemma_Stage_Magnitude`). And between two instants the exact ramp moves by no more than its highest
  speed times the time between them (`Continuity`). A ramp which slows down to a final speed below zero by no
  more than `Rest_Tolerance` of its starting speed is evaluated as ending at rest. The exact ramp of the
  statement is the ramp as it is, so the bound has room for that: 2**-39 of the travel at the starting speed.
- **Snap, jerk, acceleration and velocity of a complete profile against the exact profile**
  (`Profiles.Profile_Bounds`: `Lemma_Snap_Error`, `Lemma_Jerk_Error`, `Lemma_Acceleration_Error`,
  `Lemma_Velocity_Error`, with `Profile_Model.Complete_Profiles`). The exact profile is the exact acceleration
  ramp, a coast at the speed which that ramp ends at, and the exact deceleration ramp from there, as in
  `Certificates.Validity`. For both ramps within `Rounding_Is_Bounded`, a coast of at most 2**100 s and a
  starting speed of at most 2**100 (`Is_Bounded`), a time T of the profile, and any instant of the exact profile
  (a part, and in a ramp a stage and a time into it) at the time which T denotes, or at the end of the exact
  profile if T is past it (`Is_Instant`; there is always one, `Lemma_Instant`): with C the crackle and W the
  exact duration of the whole profile, the coast included, the `Feedrate_Profile` overload of `Snap_At_Time` is
  within 2**-39 * |C| * W of the exact snap, that of `Jerk_At_Time` within 2**-38 * |C| * W**2, that of
  `Acceleration_At_Time` within 2**-37 * |C| * W**3, and that of `Velocity_At_Time` within
  2**-34 * (|Vs| + |C| * W**4), each plus a residue of at most 2**-628. The scale is the duration of the whole
  profile and not that of a ramp: the time into the deceleration ramp is a rounded difference of the time and a
  rounded sum, so it is off by a few units in the last place of the time of the whole profile, and for a profile
  which coasts for far longer than it ramps a bound relative to a ramp would be false. Snap, jerk and
  acceleration have twice the slack of a ramp. The velocity has four times, because the speed of the coast is
  itself an evaluated value and the deceleration ramp is evaluated from it. The proof adds to the bounds of a
  ramp the rounding of the three comparisons and of the time into the deceleration ramp, and the continuity of
  the exact profile where its parts meet (`Complete_Profiles.Lemma_Lipschitz`). The postconditions of the
  overloads say which function of a ramp each evaluates (`Snap_Is_Selected` and its like). `Crackle_At_Time` has
  no such bound and cannot have one: crackle is constant within a stage and steps between stages, so at a time
  within rounding of a boundary the function can return the value of the other side.
- **`Distance_At_Time` of a complete profile against the exact profile**
  (`Profiles.Profile_Bounds.Distance.Lemma_Distance_Is_Near`). For phase times up to 2**70 s, a coast up to
  2**100 s, crackle up to 2**80 and a starting speed up to 2**100 (`Can_Evaluate_Distance`), and any instant of
  the exact profile at the time which T denotes: the `Feedrate_Profile` overload of `Distance_At_Time` is within
  11 * 2**-37 * (|Vs| + |C| * W**4) * W, and less than 2**-146 mm, of the distance of the exact profile there, W
  being the exact duration of the whole profile. It follows from two statements. `Lemma_Distance_Error` of
  `Profile_Bounds` bounds the distance of a profile given a bound of the evaluations of a ramp which the
  function makes (`Ramp_Distances_Are_Near`): the result is within three times that bound and 2**-34 of the
  size of the terms. And `Lemma_Distance_Error` of `Distance_Bounds` is such a bound. The phase times are
  limited to 2**70 s because the deceleration ramp is evaluated from the speed of the coast as
  `Velocity_At_Time` returns it, and the bound of a ramp takes a starting speed of at most 2**400. A profile
  of a regular request is far within that: its phase times are at most 2**17 s.
- **What a valid profile is** (`Certificates.Validity.Lemma_Valid_Profile_Is_Exact`). For a profile which
  `Profile_Is_Valid` accepts, with times up to 2**100 s and crackle, speeds and distance up to 2**80: the exact
  profile which its phase times denote (the acceleration ramp, a coast at the speed that ramp ends at, and the
  deceleration ramp from there) covers the distance asked for to within 1.01 parts in 10**9, and ends at the end
  speed asked for to within 1.01 parts in 10**9 of its highest speed, each plus 2**-500 where a product
  underflows; and it speeds up to its coasting speed and slows down from it. Since every reachable profile which
  `Try_Optimal_Full_Profile` returns has passed `Profile_Is_Valid`, this holds for all of them in that domain.
- **Limits of any ramp** (`Certificates.Ramp_Respects_Limits`, `Lemma_Limits_At_Every_Instant`). A proved
  floating-point check which, when it accepts phase times, guarantees that the exact ramp they denote stays within
  the given acceleration, jerk, snap and crackle limits at every instant, to one part in 2**29. Nothing in Prunt
  calls it. With the solvers proved to respect the limits it is a second, independent statement of the same
  property.

The preconditions are not checked when the program runs. Outside them nothing is proved, and an operation which
overflows raises `Constraint_Error`.

## What is trusted

The proofs rest on SPARKlib's rounding lemmas and on these statements, which GNATprove cannot check and the unit
tests of `Prunt.Motion_Planner.Trajectory.Test` check by running:

- **Bit patterns** (`Machine_Numbers`). Five facts about how IEEE 754 binary64 lays out nonnegative finite
  numbers: their patterns are ordered as they are, and converting to a pattern and back is the identity. GNATprove
  has no model of the bit pattern of a floating-point value.
- **Square root** (`Elementary.Lemma_Square_Root_Is_Faithful`). The library's square root is one of the two machine
  numbers around the exact root. IEEE 754 requires the nearer of the two.
- **Cube root** (`Elementary.Lemma_Cube_Root_Is_Close`). `X**(1/3)` is within one part in 2**40 of the exact cube
  root.
- **Logarithm, exponential, fifth power and fifth root** (`Elementary.Lemma_Log_Is_Bounded`, `Bounded_Exp`,
  `Fifth_Power`, `Fifth_Root`). The logarithm of a positive machine number is at most 746 in magnitude, the
  exponential of a number up to 80 is at most 2**116, the fifth power of a number up to 2**100 is at most 2**501,
  and a fifth root, like the cube root, is a machine number which is not negative. Only the estimates which steer
  the searches (`Searches.Model`, `Solvers.Estimates`) use these, to be proved free of run-time errors. Nothing
  that is proved depends on the value of an estimate.
- **Operations meant to overflow** (`Checked`). Where raising `Constraint_Error` on overflow is the intended
  outcome, the operation is a one-line procedure specified to raise, whose body GNATprove does not see: the two
  coast-time divisions of `Try_Optimal_Full_Profile`, and the total time and the travel in `Profile_Is_Valid`,
  which a coast time of any size can overflow. Each states that it does not raise for arguments within stated
  bounds, where the same expression is proved not to overflow (for the division: a distance of at most 2**81 mm
  and a speed of at least 2**-260 mm/s, `Quotient_Is_Bounded`). An overflow in one of them is reported at a
  line of `prunt-motion_planner-trajectory-checked.adb`.
- **The floating-point semantics** which GNATprove assumes: IEEE 754 binary64 operations each rounded on its own,
  to nearest, without flushing denormal numbers to zero, and elementary functions which give equal results for
  equal arguments. The logarithm, the exponential and the powers are called through `Elementary.Opaque_Math` for
  the last of these. [Floating-point semantics](floating_point.md) says how each is kept and checked.

## Not proved

- **Requests which are not regular.** `Try_Optimal_Full_Profile` is proved to answer a regular request, and
  the end-to-end theorem is for one. A request within the proved domain which is not regular can still reach the
  last `raise`, for a generated profile which `Profile_Is_Valid` rejects: where a bisected phase time stops at
  the cap of 24 hours, or where the distance or a speed is so small that the residues of the bounds matter.
  For the ramp solvers alone, the cap is still a condition on the result (`Is_Capped`, `Any_Is_Capped`), not on
  the request.
- **That the planner only makes regular requests.** The settings are checked so that it does (see "Regular
  requests and the settings"), but the planner is not in SPARK, and one of its paths scales the limits by a
  factor which no setting bounds.
- **Global optimality.** The fastest ramp of the family is proved for exact phase times; that the floating-point
  phase times are near the saturating ones is proved as bounds of spans and gain, not as a bound of the duration.
- **That the compensated polynomial of a stage does not decrease** (section 4 of
  [the monotonicity proof](spark_trajectory_monotonicity.md)), which is the hypothesis of
  `Lemma_Distance_Is_Monotone`: it rests on the exactness of the error terms of the compensated Horner scheme, which
  is a statement about the bits of a product, and on analysis over the reals. Nothing is proved either about the
  composition of two ramps and a coast into a complete profile, which the document argues in 3.6.
- **Error bounds relative to the quantity itself.** Every bound of an evaluation function is relative to the
  size of its terms: the crackle times a power of the duration, and for velocity and distance the starting
  speed. A bound relative to the value returned would be false, since the time is known only to the rounding of
  the sums of phase times. Nor is the compensated polynomial of `Distance_At_Time` shown to be more accurate
  than the plain Horner scheme (see the stage-local statement above).
- **An error bound of `Crackle_At_Time`.** There is none: see the statement for a complete profile above.

## Known limits

- `Largest_Nonpositive` guards two sums with `X <= Dimensionless'Last - Target`. The guard does not prevent the
  overflow it is there for: with `Target` = 4.4e306 and `X` = `Last - Target`, `X + Target` rounds to infinity.
  Residuals of that size are not physical, and the proved domain is limited to residuals below 2**1000.
- Both bisections of a phase time search from zero to 24 hours. Within the proved domain the phase time wanted
  can be longer: with a snap limit of 1 mm/s^4, jerk and crackle limits of 1e6 and an acceleration limit of 2e12,
  a change of speed of 1e18 mm/s needs a second phase of about 7.9e5 s. The solve then returns the ramp of 24
  hours, which gains less than was asked, and says nothing. A complete profile built from it is rejected by
  `Profile_Is_Valid`, so `Try_Optimal_Full_Profile` raises. No machine has such limits, and no regular request
  does: its bisected phase times are little more than 2**16 s.
- A speed change below 2**-870 mm/s makes the quotient under the fourth root of the crackle-limited case a
  subnormal number, and the phase time is then not relatively accurate. The bound of the gain carries an absolute
  term of 2**-700 mm/s for this.

## Notes on the code

The proofs need some of the code in a particular form:

- `Prepare` is an expression function in which the loop over the stages is written out: one constant for the
  state at the start of each stage and one for each stage. The definition of an expression function is known to
  the proofs about what it returns, which the result of a function with a body is not.
- `Rising_Stage` keeps the closed-form distance of stage 12 in `Lo` and passes that to `Checkpoint_12` and to the
  maximum, and `Distance_At_Time` of a ramp names the stage which `Rising_Stage` returns in a constant before it
  evaluates it.
- `Largest_Nonpositive` has a second generic formal, `Evaluable`, with a default, used only in its precondition.
  It must be instantiated where every assertion policy is `Ignore`, since its postcondition and loop invariants
  speak of ghost functions which are never compiled, and its precondition bounds residuals more tightly than the
  planner's are. `Prunt.Motion_Planner.Largest_Nonpositive` is a generic without a contract whose body
  instantiates it so; the planner instantiates that one. A generic instance takes its check suppression from the
  unit which instantiates it, so the model which steers the search does not depend on a run-time check.
- The units are children of `Prunt.Motion_Planner`, so its declarations are directly visible in them and hide any
  of the same name which a use clause would make visible. `Prunt.Motion_Planner` therefore declares no elementary
  functions in its specification: the instance it uses is in its body, and every unit here calls the one of
  `Elementary`, about which the trusted lemmas speak.
- The model's estimate in `Largest_Nonpositive`, the Newton estimate in the snap-limited solve and
  `Delta_V_Over_Distance` are in their own units, `Searches.Model` and `Solvers.Estimates`. Each first decides
  that its arguments are within magnitudes for which nothing overflows, and offers no estimate otherwise, so that
  it is proved to raise nothing and has no handler. The magnitudes are far beyond any machine: residuals, offsets
  and targets of the model within 2**-500 .. 2**500; for the snap-limited estimate a speed up to 2**100 mm/s, a
  crackle limit within 2**-300 .. 2**300 mm/s**5 and a phase time within 2**-150 .. 2**150 s; for
  `Delta_V_Over_Distance` a speed, a distance and a crackle limit up to 2**200 in mm and s, phase times up to
  2**100 s, and divisors of at least 2**-300. `X**5`, `X ** 0.2`, the cube root and `Exp` are calls of
  `Elementary.Fifth_Power`, `Fifth_Root`, `Cube_Root` and `Bounded_Exp`, whose bodies are those expressions.
- `Try_Optimal_Full_Profile` and `Optimal_Full_Profile` are functions with `Side_Effects`, since they raise
  `Constraint_Error` by design: SPARK code calls them in an assignment statement.
- The cube root `X ** (1.0 / 3.0)` is a call of `Elementary.Cube_Root`, whose body is that expression, on the
  quotient divided by `s**3`, multiplied by `s` again: both exact. GNATprove knows nothing of the accuracy of
  `"**"`, so the root is taken on trust through that function (see "What is trusted").
- Two fourth powers, `Sm**4` and `DT**4`, are written `(Sm**2)**2` and `(DT**2)**2`, which GNATprove models as two
  multiplications. GNAT computes both forms with the same two multiplications.
- The conversions between numbers and bit patterns come from `Machine_Numbers`, since GNATprove rejects an unchecked
  conversion to a floating-point type.
- The solvers contain ghost code: calls of lemmas after the statements whose values they describe, ghost
  variables and constants, and `Assert_And_Cut` pragmas. None of it is compiled. The distance solver keeps, in a
  ghost variable, the saturated ramp as `Prepare_Delta_V` would return it for the same limits, and its loop over
  the candidates has a loop invariant.
- Where the two ramps to `Max_Vel` fit, `Try_Optimal_Full_Profile` coasts over
  `Length'Max (Distance - Accel_Distance - Decel_Distance, 0.0 * mm)`. The ramps fit when their rounded sum is
  at most `Distance`, and when that sum is `Distance` itself while the exact sum is above it, the difference is a
  few units in the last place below zero. Without the maximum the coast was then negative, `Profile_Is_Valid`
  rejected the profile, and the function raised for a distance which the two ramps fill exactly: about one
  request in four of those whose distance is the rounded sum of the two ramp distances. Where the peak is
  searched for, the test is strict and the difference is proved not to be negative
  (`Completeness.Lemma_Left_Over`).
- The direct ramp between the starting and end speeds is solved for
  `(if Start_Vel < End_Vel then Start_Vel - End_Vel else End_Vel - Start_Vel)`, in the function and in
  `Direct_Ramp_Distance`. The solver takes the magnitude, so either difference gives the same ramp; written
  this way it is, as written, the call which `Ramps_To` makes for the higher of the two speeds, which is the
  lower end of the search for the peak. The proof that the ramps fit there uses that.
- `Total_Time` of phase times states that it is positive unless every phase time is zero, which is how a
  profile that covers a distance is known to take time.
- The evaluation functions say in their postconditions what they computed, for the lemmas of the error bounds:
  the certificates of the four functions of a ramp (`Snap_Certified` and its like), which function of a ramp
  each function of a complete profile evaluated (`Snap_Is_Selected` and its like), and, for `Ramp_Bounds`, that
  its sums of phase times are the boundaries which `Stage_Rounding` tracks (`Bounds_Tracked`). The predicates of
  `Stage_Rounding` are completed in its body and `Bounds_Tracked` is hidden, so only the lemmas which unfold
  them see what they say, and the other proofs about those functions are not slowed. `Shape_Made`, which says
  how a ramp is prepared and is hidden likewise, records that the final speed of a ramp which is evaluated
  backwards is not below zero by more than the rest tolerance.

### Regular requests and the settings

`Prunt.Default_Modules.Kinematics` keeps the requests which the planner makes regular, as far as settings can:

- A limit is rejected when the top speed which it applies to could not be reached within `Reach_Time`, 30
  seconds, under that limit alone (`Find_Slow_Limits`): when that speed is more than 30 s times an acceleration
  limit, 30**2 s**2 times a jerk limit, 2 * 30**3 s**3 times a snap limit or 8 * 30**4 s**4 times a crackle
  limit. For the limit of an axis the speed is the lower of the axis's and the tangential velocity limit, and
  for a tangential limit the lower of the tangential velocity limit and the speed which the axial velocity
  limits allow along a diagonal. The rule is applied when the configuration is loaded or edited, and by M203,
  M204 and M205, which change nothing if the result would have a slow limit. These are the conditions of
  `Speed_Is_Regular` with 30 s in place of 2**16 s.
- No acceleration, jerk, snap or crackle limit above 1.0E24 is handed to the planner (`Bounded_Limits`): a
  setting above that, up to the 1.0E100 which the settings allow, behaves as 1.0E24, which is within the 2**80
  of the proved domain. The stored setting is left as it was typed.

What this does not give is a proof that every request is regular. The planner divides an axis's velocity limit
and its derivative limits by the same direction component, and scales the highest speed and all four limits of a
gentler candidate by the same factor, so the ratios which the rule bounds carry over to those requests. On the
conservative retry of a curved window it multiplies the four limits by a factor for the curvature, which no
setting bounds: such a request is regular only while that factor is at least about 4.6E-4. Some other paths
(the ceilings from motor speeds and extrusion junctions, time scaling, the planner's own calls of the
speed-change solver) were not traced. And a distance or a speed below 2**-80 can still come from degenerate
G-code. A request which is not regular is solved as before, and its outcome is not covered by the theorems.

### The monotone `Distance_At_Time`

The distance of a ramp whose speeds are not negative never decreases as the time increases, to the last bit. The
comment headed "Distance along a ramp" in `src/prunt-motion_planner-trajectory-profiles.adb` describes the evaluator:

- A ramp which slows down is evaluated backwards, as the distance of the whole ramp less the distance of the ramp
  which speeds up from its final speed, so nothing large is subtracted from `Start_Vel * T`.
- The gain over travel at the starting speed is kept between the gains at the two ends of its stage, and each
  group of stages between the closed forms from which stages 4, 8 and 12 start is kept between its own closed form
  and the next. A stage far shorter than the spacing of the times around it could otherwise put a closed form
  below the end of the stage before it.
- The polynomial of a stage is evaluated by a compensated Horner scheme: the result of twice the working precision,
  rounded once. The error of each product is taken from the halves of its factors, so no target needs a fused
  multiply-add. Every target computes the same value only if the compiler fuses nothing itself, so Prunt is
  compiled with `-ffp-contract=off`: with fused operations the error terms are wrong and the distance
  decreases between some adjacent times ([the monotonicity proof](spark_trajectory_monotonicity.md), section 0).
- `Prepare` computes all fifteen stages of a ramp once, and `Distance_At_Time` on the `Prepared_Ramp` gives the
  same value bit for bit. The planner prepares the two ramps of a run's central profile for its bisections, and
  execution uses the unprepared form.

[The monotonicity proof](spark_trajectory_monotonicity.md) proves on paper that the distance does not decrease,
from two published theorems on floating-point arithmetic and one hypothesis on the rounded state of a ramp which it
states but does not prove.

## Layout

| Unit | Status | Contents |
|---|---|---|
| `Prunt.Motion_Planner.Trajectory` | proved | The one numeric subtype the units add to Prunt's, `Time_Squared` |
| `.Profiles` | proved | Phase times, ramp end formulas, evaluation at a time |
| `.Searches`, `.Searches.Witness` | proved | `Largest_Nonpositive`, and an instance of it through which GNATprove analyses the generic |
| `.Searches.Model`, `.Solvers.Estimates` | proved | Estimates which steer the searches |
| `.Solvers` | proved | Ramp solvers, `Profile_Is_Valid`, `Try_Optimal_Full_Profile` |
| `.Solvers.Accuracy` | proved (ghost) | What each value which the solvers compute means in exact arithmetic: the rounding analysis of the regions and cases |
| `.Solvers.Completeness` | proved (ghost) | Why `Try_Optimal_Full_Profile` answers a regular request: short ramps, the coast, the converse rounding analysis of `Profile_Is_Valid`, the peak which the search finds |
| `.Profile_Model.Continuity` | proved (ghost) | How far the exact ramp moves over a difference of times, across stages and outside a stage; the peaks against crackle and duration |
| `.Profile_Model.Reflection` | proved (ghost) | A ramp as the ramp from rest with travel at its starting speed, and a ramp backwards |
| `.Profile_Model.Complete_Profiles` | proved (ghost) | The exact complete profile: two ramps and a coast, its instants, and how far it moves between two of them |
| `.Stage_Rounding` and its children `.Selection`, `.Snap_Stages`, `.Jerk_Stages`, `.Acceleration_Stages`, `.Velocity_Stages` | proved (ghost) | The rounding of the stage boundaries and of the sixty stage formulas of the snap, jerk, acceleration and velocity functions |
| `.Profiles.Evaluation_Bounds` | proved (ghost) | The error bounds of those four functions against the exact ramp |
| `.Evaluation`, `.Evaluation.Checkpoints`, `.Evaluation.Compensated`, `.Evaluation.Stages`, `.Evaluation.Scale` | proved (ghost) | The rounding analysis of `Distance_At_Time`: the state at the start of each stage, the compensated polynomial, the gain of a stage and the distance of a ramp; the magnitude of the terms of a stage against crackle and duration |
| `.Profiles.Distance_Bounds` | proved (ghost) | The error bound of `Distance_At_Time` of a ramp against the exact ramp |
| `.Profiles.Profile_Bounds`, `.Profiles.Profile_Bounds.Distance` | proved (ghost) | The error bounds of the functions of a complete profile against the exact profile |
| `.Certificates` | proved | The limit check and its theorem |
| `.Certificates.Validity` | proved (ghost) | What `Profile_Is_Valid` establishes in exact arithmetic |
| `.Profile_Model`, `.Derivatives`, `.Motion`, `.Formulas`, `.Optimality` | proved (ghost) | The exact ramp and its theorems |
| `Prunt.Motion_Planner.Reals` | proved (ghost) | Real-number view of the floats and rounding lemmas restated from SPARKlib, shared with `Stereographic_Kernel` |
| `.Rounding` | proved (ghost) | Error tracking through sums and products |
| `.Rounding.Relative` | proved (ghost) | Relative error bounds through products, quotients, sums and roots, without absolute terms; density of machine numbers |
| `.Machine_Numbers`, `.Elementary`, `.Checked` | trusted | Bit patterns, roots, logarithm and exponential, operations meant to overflow |

Every unit of `Prunt.Motion_Planner.Trajectory` except `Checked` and `Elementary` starts with `pragma Assertion_Policy
(Ignore)`: its contracts are proved, and the ghost code among them computes with exact rationals, which is far too
slow to run. The bodies with lemmas declared only by their bodies turn off the style check for separate declarations
(`pragma Style_Checks ("-s")`), and those whose lemmas take parameters only for their contracts turn off the warning
about unreferenced formals (`pragma Warnings ("F")`).

## Reproducing

```sh
./prove.sh                # flow analysis and proof of the SPARK units; add -f for a run which reuses nothing
PRUNT_SKIP_VALIDATION=true PRUNT_XCOV_DUMP=false PRUNT_SKIP_INTEGRATION=true ./run_tests.sh trajectory
```

`prove.sh` proves the blender's and the eigenvalue solver's units too (see [spark_blender.md](spark_blender.md) and
[spark_lapack.md](spark_lapack.md)). It runs `alr build` first, which configures Prunt without its test mocks, and
then every step through `./gnatprove.sh`, which takes the arguments of GNATprove except `-P` and `-j`.
`gnatprove -jN` runs up to N gnatwhy3 processes (each reads an entity's Why3 input, splits and transforms its
goals) and N provers, and the two limits want different values: provers must leave headroom for their wall-clock
timeouts, gnatwhy3 processes cost memory (more than a gigabyte each for the largest units). The script starts the
prover server itself and sets them separately (`PROVE_LANES` gnatwhy3 processes, `PROVE_PROVERS` provers, both
three quarters of the processors by default). Use it for single units too:

```sh
./gnatprove.sh --output=oneline prunt-motion_planner-trajectory-solvers.adb
```

GNATprove learns the layout of types by compiling with `-gnatR`. `gnatprove.sh` sets `GNSA_ROOT` so that it does
this with Prunt's own compiler rather than the one it comes with: gnatprove 16.2.1001 comes with the compiler of
gnat_native 16.2.1008, whose `-gnatR` fails an assertion on two ghost types of
`Prunt.Motion_Planner.Stereographic_Kernel`, and 16.2.1009 fixed that.

GNATprove has to be given the files of the units to analyse: most of Prunt is not in SPARK. `gnatprove.sh` passes
`--no-subprojects`, which keeps it out of the dependencies, some of which it cannot analyse (gnat2why crashes on the
XML units of `vss_extra`). That holds only without `-u`: with `-u`, GNATprove's generation of Global contracts
compiles every unit of the dependencies too. The GNATprove of Prunt's Alire index (`gnatprove` 16.2.1001) is
needed: its front end is that of Prunt's compiler, and AdaCore's 16.1 rejects Prunt's sources.

A run which reuses nothing takes up to about an hour for these units on a 16-processor machine. Level 2 gives each
prover a few seconds of wall-clock time, and a starved prover times out on a proof it would find, so on a busy machine
lower `PROVE_PROVERS` rather than accept the timeouts.

Without `-f` a run is incremental, and usually much faster: unchanged units are skipped, and in a changed unit
every goal an earlier run settled is taken from its session in `obj/development/gnatprove`, also after an edit
which only moves code to other lines. Only new or changed goals go to the provers. A goal which failed is retried
only with more provers or a longer timeout than before (`--level`, `--timeout`). After a spurious timeout on a
loaded machine, retry just that check with a longer timeout, as in `--timeout=30 --limit-line=FILE:LINE`, and
without `-f`: `-f` starts the entity from an empty session, which then holds only the proofs of that line, and the
next run proves the rest of the entity again.

Proofs are shared between checkouts (worktrees) in `~/.cache/prunt/gnatprove` (`PROVE_CACHE` overrides the
directory, or shares nothing when set to "off"), so a new worktree does not prove again what another has proved. It
holds GNATprove's file cache (`--memcached-server=file:DIR`), which keeps the output of each gnatwhy3 run and each
prover call under a hash of its exact input, and the latest session of each entity (subprogram or package). An entity
whose Why3 input is unchanged is taken from the cache without running gnatwhy3. An edit which moves code to other
lines changes the input of every entity after it, and then gnatwhy3 takes the proved goals from the shared session,
which `gnatprove.sh` gives to every entity that has none in the checkout. Outputs which leave a check unproved are not
kept, so a failure is retried as above. `gnatprove.sh` describes the details; `-f` neither uses nor fills either
store.

The unit tests of `Prunt.Motion_Planner.Trajectory.Test` check the trusted statements by running them: the bit-pattern
facts on random and extreme patterns, the bounds of the logarithm, the exponential, the fifth power and the fifth
root, and the square and cube root statements in exact rational arithmetic. The tests of `Prunt.Motion_Planner`
exercise the solvers and evaluators.
