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
--  Lemmas which only this body uses are declared by their bodies.
pragma Warnings ("F");
--  A lemma can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

package body Prunt.Motion_Planner.Trajectory.Evaluation.Compensated
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Product_Monotone (A, B, C, D : Real)
   with Pre => A >= 0.0 and then A <= B and then C >= 0.0 and then C <= D, Post => A * C <= B * D
   is
   begin
      pragma Assert (A * C <= B * C);
      pragma Assert (B * C <= B * D);
   end Lemma_Product_Monotone;

   procedure Lemma_Abs_Product (A, B : Real) with Post => abs (A * B) = abs A * abs B is
   begin
      null;
   end Lemma_Abs_Product;

   procedure Lemma_Rounds_Sum (F1, F2 : Dimensioned_Float) is
   begin
      Float_Lemmas.Lemma_Rounding_Error_Add (F1, F2);
   end Lemma_Rounds_Sum;

   procedure Lemma_Rounds_Difference (F1, F2 : Dimensioned_Float) is
   begin
      Float_Lemmas.Lemma_Rounding_Error_Sub (F1, F2);
   end Lemma_Rounds_Difference;

   procedure Lemma_Rounds_Product (F1, F2 : Dimensioned_Float) is
   begin
      Float_Lemmas.Lemma_Rounding_Error_Mul (F1, F2);
   end Lemma_Rounds_Product;

   ------------------------------------------------------------------------------------------------------------------
   --  The upper half of a number
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_High_Half (A, W, D, H : Real) is
      E2 : constant Real := D - (W - A);
      E3 : constant Real := H - (W - D);
   begin
      pragma Assert (abs W <= (Splitter + 1.0) * abs A + Eta);
      pragma Assert (abs (W - A) <= (Splitter + 2.0) * abs A + Eta);
      pragma Assert (abs E2 <= Epsilon * ((Splitter + 2.0) * abs A + Eta) + Eta);
      pragma Assert (abs E2 <= abs A + 2.0 * Eta);
      pragma Assert (W - D = A - E2);
      pragma Assert (abs (W - D) <= 2.0 * abs A + 2.0 * Eta);
      pragma Assert (abs E3 <= Epsilon * (2.0 * abs A + 2.0 * Eta) + Eta);
      pragma Assert (H - A = E3 - E2);
      pragma Assert (abs (H - A) <= Epsilon * (Splitter + 4.0) * abs A + 5.0 * Eta);
   end Lemma_High_Half;

   ------------------------------------------------------------------------------------------------------------------
   --  What a sum lost
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Sum_Lost (A, B, S, O, T, U1, U2, L : Real) is
      Q  : constant Real := abs A + abs B + abs S;
      E1 : constant Real := O - (S - A);
      E2 : constant Real := T - (S - O);
      E3 : constant Real := U1 - (A - T);
      E4 : constant Real := U2 - (B - O);
      E5 : constant Real := L - (U1 + U2);
   begin
      pragma Assert (abs E1 <= Epsilon * Q + Eta);
      pragma Assert (S - O = A - E1);
      pragma Assert (abs E2 <= Epsilon * (abs A + abs E1) + Eta);
      pragma Assert (abs E2 <= 1.25 * Epsilon * Q + 2.0 * Eta);
      pragma Assert (A - T = E1 - E2);
      pragma Assert (abs E3 <= Epsilon * (abs E1 + abs E2) + Eta);
      pragma Assert (abs E3 <= 0.25 * Epsilon * Q + 2.0 * Eta);
      pragma Assert (B - O = B - S + A - E1);
      pragma Assert (abs E4 <= Epsilon * (Q + abs E1) + Eta);
      pragma Assert (abs E4 <= 1.25 * Epsilon * Q + 2.0 * Eta);
      pragma Assert (U1 + U2 = (A + B - S) - E2 + E3 + E4);
      pragma Assert (abs (U1 + U2) <= Q + abs E2 + abs E3 + abs E4);
      pragma Assert (abs E5 <= Epsilon * (Q + abs E2 + abs E3 + abs E4) + Eta);
      pragma Assert (abs E5 <= 1.25 * Epsilon * Q + 2.0 * Eta);
      pragma Assert (L - (A + B - S) = E5 - E2 + E3 + E4);
      pragma Assert (abs (L - (A + B - S)) <= 4.0 * Epsilon * Q + 8.0 * Eta);
   end Lemma_Sum_Lost;

   ------------------------------------------------------------------------------------------------------------------
   --  What a product lost
   ------------------------------------------------------------------------------------------------------------------

   Half_Residue : constant := 2.0**(-1070);
   --  The absolute part of the bound of a lower half.

   Cross_Residue : constant := 2.0**(-566);
   --  What the absolute parts of two halves add to the bound of their product.

   procedure Lemma_Bounded_Product (P, Q, KP, KQ, Alpha, Xi : Real)
   with
     Pre  =>
       Alpha >= 0.0
       and then Alpha <= Factor_Max
       and then Xi >= 0.0
       and then Xi <= Factor_Max
       and then KP >= 0.0
       and then KP <= 2.0
       and then KQ >= 0.0
       and then KQ <= 2.0
       and then abs P <= KP * Alpha + Half_Residue
       and then abs Q <= KQ * Xi + Half_Residue,
     Post => abs (P * Q) <= KP * KQ * (Alpha * Xi) + Cross_Residue
   is
      BP : constant Real := KP * Alpha + Half_Residue;
      BQ : constant Real := KQ * Xi + Half_Residue;
   begin
      Lemma_Abs_Product (P, Q);
      Lemma_Product_Monotone (abs P, BP, abs Q, BQ);
      pragma
        Assert
          (BP * BQ
           = KP * KQ * (Alpha * Xi) + KP * Alpha * Half_Residue + KQ * Xi * Half_Residue
             + Half_Residue * Half_Residue);
      Lemma_Product_Monotone (KP, 2.0, Alpha, Factor_Max);
      Lemma_Product_Monotone (KQ, 2.0, Xi, Factor_Max);
      pragma Assert (KP * Alpha * Half_Residue <= 2.0 * Factor_Max * Half_Residue);
      pragma Assert (KQ * Xi * Half_Residue <= 2.0 * Factor_Max * Half_Residue);
   end Lemma_Bounded_Product;
   --  The product of two values, each within a multiple of a magnitude and a residue.

   procedure Lemma_Halves (A, AH, AL : Real)
   with
     Pre  => abs A <= Factor_Max and then High_Is_Near (AH, A) and then Rounds (AL, A - AH),
     Post =>
       abs AH <= (1.0 + High_Slack) * abs A + Half_Residue
       and then abs AL <= 2.0 * High_Slack * abs A + Half_Residue
       and then abs (AH + AL - A) <= Epsilon * High_Slack * abs A + 2.0 * Eta
   is
   begin
      pragma Assert (abs (A - AH) <= High_Slack * abs A + High_Residue);
      pragma Assert (abs (AL - (A - AH)) <= Epsilon * (High_Slack * abs A + High_Residue) + Eta);
   end Lemma_Halves;
   --  The two halves of a number, and how far their sum is from it.

   procedure Lemma_Product_Identity (A, AH, AL, X, XH, XL, EA, EX : Real)
   with
     Pre  => EA = AH + AL - A and then EX = XH + XL - X,
     Post => AL * XL + AH * XL + AL * XH + AH * XH = A * X + A * EX + X * EA + EA * EX
   is
   begin
      null;
   end Lemma_Product_Identity;

   procedure Lemma_Product_Lost (A, AH, X, XH, P, AL, XL, HH, LH, HL, LL, D1, D2, D3, L : Real) is
      Alpha : constant Real := abs A;
      Xi    : constant Real := abs X;
      Z     : constant Real := Alpha * Xi;
      EA    : constant Real := AH + AL - A;
      EX    : constant Real := XH + XL - X;
      E_HH  : constant Real := HH - AH * XH;
      E_LH  : constant Real := LH - AL * XH;
      E_HL  : constant Real := HL - AH * XL;
      E_LL  : constant Real := LL - AL * XL;
      E1    : constant Real := D1 - (P - HH);
      E2    : constant Real := D2 - (D1 - LH);
      E3    : constant Real := D3 - (D2 - HL);
      E4    : constant Real := L - (LL - D3);
      Top   : constant := 1.0 + High_Slack;
      Low   : constant := 2.0 * High_Slack;
      Tiny  : constant := Epsilon * High_Slack;
   begin
      Lemma_Halves (A, AH, AL);
      Lemma_Halves (X, XH, XL);
      pragma Assert (Z >= 0.0);

      --  The four products of the halves.
      Lemma_Bounded_Product (AH, XH, Top, Top, Alpha, Xi);
      Lemma_Bounded_Product (AL, XH, Low, Top, Alpha, Xi);
      Lemma_Bounded_Product (AH, XL, Top, Low, Alpha, Xi);
      Lemma_Bounded_Product (AL, XL, Low, Low, Alpha, Xi);
      pragma Assert (abs (AH * XH) <= 1.001 * Z + Cross_Residue);
      pragma Assert (abs (AL * XH) <= 0.001 * Z + Cross_Residue);
      pragma Assert (abs (AH * XL) <= 0.001 * Z + Cross_Residue);
      pragma Assert (abs (AL * XL) <= 0.001 * Z + Cross_Residue);
      pragma Assert (abs E_HH <= Epsilon * (1.001 * Z + Cross_Residue) + Eta);
      pragma Assert (abs E_LH <= Epsilon * (0.001 * Z + Cross_Residue) + Eta);
      pragma Assert (abs E_HL <= Epsilon * (0.001 * Z + Cross_Residue) + Eta);
      pragma Assert (abs E_LL <= Epsilon * (0.001 * Z + Cross_Residue) + Eta);
      pragma Assert (abs HH <= 1.002 * Z + 2.0 * Cross_Residue);
      pragma Assert (abs LH <= 0.002 * Z + 2.0 * Cross_Residue);
      pragma Assert (abs HL <= 0.002 * Z + 2.0 * Cross_Residue);
      pragma Assert (abs LL <= 0.002 * Z + 2.0 * Cross_Residue);

      --  The four differences.
      pragma Assert (abs (P - HH) <= abs P + 1.002 * Z + 2.0 * Cross_Residue);
      pragma Assert (abs E1 <= Epsilon * (abs P + 1.002 * Z + 2.0 * Cross_Residue) + Eta);
      pragma Assert (abs D1 <= 1.001 * abs P + 1.004 * Z + 3.0 * Cross_Residue);
      pragma Assert (abs (D1 - LH) <= 1.001 * abs P + 1.006 * Z + 5.0 * Cross_Residue);
      pragma Assert (abs E2 <= Epsilon * (1.001 * abs P + 1.006 * Z + 5.0 * Cross_Residue) + Eta);
      pragma Assert (abs D2 <= 1.002 * abs P + 1.008 * Z + 6.0 * Cross_Residue);
      pragma Assert (abs (D2 - HL) <= 1.002 * abs P + 1.010 * Z + 8.0 * Cross_Residue);
      pragma Assert (abs E3 <= Epsilon * (1.002 * abs P + 1.010 * Z + 8.0 * Cross_Residue) + Eta);
      pragma Assert (abs D3 <= 1.003 * abs P + 1.012 * Z + 9.0 * Cross_Residue);
      pragma Assert (abs (LL - D3) <= 1.003 * abs P + 1.014 * Z + 11.0 * Cross_Residue);
      pragma Assert (abs E4 <= Epsilon * (1.003 * abs P + 1.014 * Z + 11.0 * Cross_Residue) + Eta);

      --  What the sum of the halves of each factor is off by.
      pragma Assert (abs EA <= Tiny * Alpha + 2.0 * Eta);
      pragma Assert (abs EX <= Tiny * Xi + 2.0 * Eta);
      Lemma_Abs_Product (A, EX);
      Lemma_Product_Monotone (abs EX, Tiny * Xi + 2.0 * Eta, Alpha, Alpha);
      pragma Assert (abs (A * EX) <= Tiny * Z + 2.0 * Eta * Factor_Max);
      Lemma_Abs_Product (X, EA);
      Lemma_Product_Monotone (abs EA, Tiny * Alpha + 2.0 * Eta, Xi, Xi);
      pragma Assert (abs (X * EA) <= Tiny * Z + 2.0 * Eta * Factor_Max);
      Lemma_Bounded_Product (EA, EX, Tiny, Tiny, Alpha, Xi);
      pragma Assert (abs (EA * EX) <= Tiny * Z + Cross_Residue);

      Lemma_Product_Identity (A, AH, AL, X, XH, XL, EA, EX);
      declare
         Halves : constant Real := AL * XL + AH * XL + AL * XH + AH * XH;
         Cross  : constant Real := A * EX + X * EA + EA * EX;
         Lost   : constant Real := E_LL + E_HL + E_LH + E_HH - E1 - E2 - E3 + E4;
      begin
         pragma Assert (Halves = A * X + Cross);
         pragma Assert (L = LL + HL + LH + HH - P - E1 - E2 - E3 + E4);
         pragma Assert (LL + HL + LH + HH = Halves + E_LL + E_HL + E_LH + E_HH);
         pragma Assert (L = Halves - P + Lost);
         pragma Assert (L - (A * X - P) = Cross + Lost);
         pragma Assert (abs Cross <= 3.0 * Tiny * Z + 4.0 * Eta * Factor_Max + Cross_Residue);
         pragma Assert (abs Lost <= Epsilon * (4.006 * abs P + 5.039 * Z + 30.0 * Cross_Residue) + 8.0 * Eta);
         pragma Assert (abs (L - (A * X - P)) <= 8.0 * Epsilon * (Z + abs P) + Product_Lost_Residue);
      end;
   end Lemma_Product_Lost;

   ------------------------------------------------------------------------------------------------------------------
   --  The three building blocks as Profiles computes them
   ------------------------------------------------------------------------------------------------------------------

   Root_Limit : constant := 2.0**511;
   --  Rounding.Root, as a real.

   Factor_Limit : constant := 2.0**450;
   Half_Limit   : constant := 2.0**451;
   --  Factor_Bound and Half_Bound, as reals.

   procedure Lemma_Root_In_Range (F : Dimensioned_Float) with Pre => abs R (F) <= Root_Limit, Post => In_Range (F) is
   begin
      pragma Assert (R (Root) = Root_Limit);
      Lemma_Magnitude (F);
      Lemma_Order (abs F, Root);
   end Lemma_Root_In_Range;

   procedure Lemma_Float_Bound (F, Bound : Dimensioned_Float)
   with Pre => Bound >= 0.0 and then abs R (F) <= R (Bound), Post => abs F <= Bound
   is
   begin
      Lemma_Magnitude (F);
      Lemma_Order (abs F, Bound);
   end Lemma_Float_Bound;
   --  A bound of the real which a floating-point value denotes is a bound of the value.

   procedure Lemma_Real_Bound (F, Bound : Dimensioned_Float) with Pre => abs F <= Bound, Post => abs R (F) <= R (Bound)
   is
   begin
      Lemma_Bounded (F, Bound);
   end Lemma_Real_Bound;

   procedure Lemma_High_Half_Value (A : Dimensioned_Float) is
   begin
      if abs A <= Factor_Bound then
         declare
            Wide_Limit : constant Dimensioned_Float := 2#1.0#E479;
            Rest_Limit : constant Dimensioned_Float := 2#1.0#E480;
            W          : constant Dimensioned_Float := Splitter_Value * A;
         begin
            pragma Assert (abs W <= Wide_Limit);
            declare
               D : constant Dimensioned_Float := W - A;
            begin
               pragma Assert (abs D <= Rest_Limit);
               declare
                  H : constant Dimensioned_Float := W - D;
               begin
                  pragma Assert (R (Splitter_Value) = Splitter);
                  Lemma_Rounds_Product (Splitter_Value, A);
                  Lemma_Rounds_Difference (W, A);
                  Lemma_Rounds_Difference (W, D);
                  Lemma_High_Half (R (A), R (W), R (D), R (H));
                  Lemma_Real_Bound (A, Factor_Bound);
                  pragma Assert (R (Factor_Bound) = Factor_Limit);
                  pragma Assert (R (Half_Bound) = Half_Limit);
                  pragma Assert (abs R (H) <= R (Half_Bound));
                  Lemma_Float_Bound (H, Half_Bound);
               end;
            end;
         end;
      end if;
   end Lemma_High_Half_Value;

   procedure Lemma_Sum_Error_Value (A, B, S : Dimensioned_Float) is
   begin
      if abs A <= Term_Bound and then abs B <= Term_Bound and then abs S <= Term_Bound then
         declare
            Limit_1 : constant Dimensioned_Float := 2#1.0#E510;
            Limit_2 : constant Dimensioned_Float := 2#1.0#E511;
            Limit_3 : constant Dimensioned_Float := 2#1.0#E512;
            O       : constant Dimensioned_Float := S - A;
         begin
            pragma Assert (abs O <= Limit_1);
            declare
               T : constant Dimensioned_Float := S - O;
            begin
               pragma Assert (abs T <= Limit_2);
               declare
                  U1 : constant Dimensioned_Float := A - T;
                  U2 : constant Dimensioned_Float := B - O;
               begin
                  pragma Assert (abs U1 <= Limit_3);
                  pragma Assert (abs U2 <= Limit_2);
                  declare
                     L : constant Dimensioned_Float := U1 + U2;
                  begin
                     Lemma_Rounds_Difference (S, A);
                     Lemma_Rounds_Difference (S, O);
                     Lemma_Rounds_Difference (A, T);
                     Lemma_Rounds_Difference (B, O);
                     Lemma_Rounds_Sum (U1, U2);
                     Lemma_Sum_Lost (R (A), R (B), R (S), R (O), R (T), R (U1), R (U2), R (L));
                     Lemma_Real_Bound (A, Term_Bound);
                     Lemma_Real_Bound (B, Term_Bound);
                     Lemma_Real_Bound (S, Term_Bound);
                     pragma Assert (R (Term_Bound) = Product_Limit);
                     pragma Assert (abs R (L) <= Root_Limit);
                     Lemma_Root_In_Range (L);
                  end;
               end;
            end;
         end;
      end if;
   end Lemma_Sum_Error_Value;

   procedure Lemma_Small_Half (A, AH : Dimensioned_Float)
   with
     Pre  => abs A <= Factor_Bound and then Is_High (AH, A),
     Post =>
       abs (A - AH) <= Half_Bound
       and then In_Range (A - AH)
       and then In_Range (AH)
       and then Rounds (R (A - AH), R (A) - R (AH))
       and then abs R (A) <= Factor_Max
   is
      Limit : constant Dimensioned_Float := 2#1.0#E452;
   begin
      pragma Assert (abs (A - AH) <= Limit);
      Lemma_Rounds_Difference (A, AH);
      Lemma_Real_Bound (A, Factor_Bound);
      pragma Assert (R (Factor_Bound) = Factor_Limit);
      pragma Assert (R (Half_Bound) = Half_Limit);
      pragma Assert (abs (R (A) - R (AH)) <= High_Slack * abs R (A) + High_Residue);
      pragma Assert (abs R (A - AH) <= R (Half_Bound));
      Lemma_Float_Bound (A - AH, Half_Bound);
   end Lemma_Small_Half;
   --  The lower half of a factor, as Product_Error forms it.

   Halves_Limit : constant := 2.0**903;

   procedure Lemma_Halves_Product (A, B : Dimensioned_Float)
   with
     Pre  => abs A <= Half_Bound and then abs B <= Half_Bound and then In_Range (A) and then In_Range (B),
     Post => abs (A * B) <= Dimensioned_Float'(2#1.0#E903)
   is
      Limit : constant Dimensioned_Float := 2#1.0#E903;
   begin
      Lemma_Rounds_Product (A, B);
      Lemma_Real_Bound (A, Half_Bound);
      Lemma_Real_Bound (B, Half_Bound);
      pragma Assert (R (Half_Bound) = Half_Limit);
      Lemma_Abs_Product (R (A), R (B));
      Lemma_Product_Monotone (abs R (A), Half_Limit, abs R (B), Half_Limit);
      pragma Assert (abs (R (A) * R (B)) <= Half_Limit * Half_Limit);
      pragma Assert (R (Limit) = Halves_Limit);
      pragma Assert (abs R (A * B) <= R (Limit));
      Lemma_Float_Bound (A * B, Limit);
   end Lemma_Halves_Product;
   --  The product of two halves, bounded through the reals which they denote.

   procedure Lemma_Product_Error_Value (A, AH, X, XH, P : Dimensioned_Float) is
   begin
      if Product_Is_Followed (A, AH, X, XH, P) then
         Lemma_Small_Half (A, AH);
         Lemma_Small_Half (X, XH);
         declare
            Limit_1 : constant Dimensioned_Float := 2#1.0#E903;
            Limit_2 : constant Dimensioned_Float := 2#1.0#E904;
            Limit_3 : constant Dimensioned_Float := 2#1.0#E905;
            Limit_4 : constant Dimensioned_Float := 2#1.0#E906;
            Limit_5 : constant Dimensioned_Float := 2#1.0#E907;
            AL      : constant Dimensioned_Float := A - AH;
            XL      : constant Dimensioned_Float := X - XH;
            HH      : constant Dimensioned_Float := AH * XH;
            LH      : constant Dimensioned_Float := AL * XH;
            HL      : constant Dimensioned_Float := AH * XL;
            LL      : constant Dimensioned_Float := AL * XL;
         begin
            Lemma_Halves_Product (AH, XH);
            Lemma_Halves_Product (AL, XH);
            Lemma_Halves_Product (AH, XL);
            Lemma_Halves_Product (AL, XL);
            pragma Assert (abs HH <= Limit_1);
            pragma Assert (abs LH <= Limit_1);
            pragma Assert (abs HL <= Limit_1);
            pragma Assert (abs LL <= Limit_1);
            declare
               D1 : constant Dimensioned_Float := P - HH;
            begin
               pragma Assert (abs D1 <= Limit_2);
               declare
                  D2 : constant Dimensioned_Float := D1 - LH;
               begin
                  pragma Assert (abs D2 <= Limit_3);
                  declare
                     D3 : constant Dimensioned_Float := D2 - HL;
                  begin
                     pragma Assert (abs D3 <= Limit_4);
                     declare
                        L : constant Dimensioned_Float := LL - D3;
                     begin
                        pragma Assert (abs L <= Limit_5);
                        Lemma_Rounds_Product (AH, XH);
                        Lemma_Rounds_Product (AL, XH);
                        Lemma_Rounds_Product (AH, XL);
                        Lemma_Rounds_Product (AL, XL);
                        Lemma_Rounds_Difference (P, HH);
                        Lemma_Rounds_Difference (D1, LH);
                        Lemma_Rounds_Difference (D2, HL);
                        Lemma_Rounds_Difference (LL, D3);
                        Lemma_Real_Bound (X, Factor_Bound);
                        pragma Assert (R (Factor_Bound) = Factor_Limit);
                        Lemma_Product_Lost
                          (R (A),
                           R (AH),
                           R (X),
                           R (XH),
                           R (P),
                           R (AL),
                           R (XL),
                           R (HH),
                           R (LH),
                           R (HL),
                           R (LL),
                           R (D1),
                           R (D2),
                           R (D3),
                           R (L));
                        Lemma_Real_Bound (P, Term_Bound);
                        pragma Assert (R (Term_Bound) = Product_Limit);
                        Lemma_Abs_Product (R (A), R (X));
                        pragma Assert (abs (R (A) * R (X) - R (P)) <= 2.0 * Product_Limit);
                        pragma Assert (abs R (L) <= Root_Limit);
                        Lemma_Root_In_Range (L);
                     end;
                  end;
               end;
            end;
         end;
      end if;
   end Lemma_Product_Error_Value;

   ------------------------------------------------------------------------------------------------------------------
   --  The scheme
   ------------------------------------------------------------------------------------------------------------------

   Near_One : constant := 1.001;
   --  A sum of the scheme is within this factor of the magnitude of its terms.

   Shift : constant := 2.0**(-515);
   --  And this much more: the largest absolute part of its bound, and what it comes to when multiplied by a time.

   Range_Bound : constant := Root_Limit;
   --  A value within this is within Rounding.Root.

   Scale_Max : constant := Level_Max * Offset_Limit;
   --  The largest magnitude of the terms of a product of the scheme.

   procedure Lemma_Bound_In_Range (F : Dimensioned_Float) with Pre => abs R (F) <= Range_Bound, Post => In_Range (F) is
   begin
      Lemma_Root_In_Range (F);
   end Lemma_Bound_In_Range;

   procedure Lemma_Tracked_Size (S : Dimensioned_Float; V, M, B, U, A : Real)
   with
     Pre  => Tracks (V, S, M, B, U, A),
     Post => abs R (S) <= Near_One * M + Level_Residue_Max and then M >= 0.0 and then M <= Level_Max
   is
   begin
      Lemma_Product_Monotone (U, Level_Slack_Max, M, M);
      pragma Assert (abs R (S) <= abs V + U * M + A);
   end Lemma_Tracked_Size;

   procedure Lemma_Scaled_Size (S, X, M, Z : Real)
   with
     Pre  =>
       X >= 0.0
       and then X <= Offset_Limit
       and then M >= 0.0
       and then M <= Level_Max
       and then abs S <= Near_One * M + Level_Residue_Max
       and then Z = M * X,
     Post =>
       abs (S * X) <= Near_One * Z + Shift
       and then abs (S * X) = abs S * abs X
       and then Z >= 0.0
       and then Z <= Scale_Max
   is
   begin
      Lemma_Abs_Product (S, X);
      Lemma_Product_Monotone (abs S, Near_One * M + Level_Residue_Max, X, X);
      pragma Assert ((Near_One * M + Level_Residue_Max) * X = Near_One * Z + Level_Residue_Max * X);
      pragma Assert (Level_Residue_Max * X <= Level_Residue_Max * Offset_Limit);
      Lemma_Product_Monotone (M, Level_Max, X, Offset_Limit);
   end Lemma_Scaled_Size;
   --  The product of a sum of the scheme and the time.

   procedure Lemma_Level_Product (S_Up, X : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up : Real)
   with
     Pre  =>
       X >= 0.0
       and then R (X) <= Offset_Limit
       and then Tracks (V_Up, S_Up, M_Up, B_Up, U_Up, A_Up)
       and then In_Range (S_Up)
       and then In_Range (X),
     Post =>
       Close (V_Up * R (X), S_Up * X, M_Up * R (X), U_Up + Step, 2.0 * Offset_Limit * A_Up + Eta)
       and then M_Up * R (X) <= B_Up * Offset_Limit
       and then B_Up * Offset_Limit <= Scale_Max
       and then In_Range (S_Up * X)
   is
   begin
      Lemma_Nonnegative (X);
      Lemma_Exact (X, R (X));
      Lemma_Product
        (X1 => V_Up,
         X2 => R (X),
         F1 => S_Up,
         F2 => X,
         M1 => M_Up,
         M2 => R (X),
         B1 => B_Up,
         B2 => Offset_Limit,
         U1 => U_Up,
         U2 => 0.0,
         A1 => A_Up,
         A2 => 0.0,
         U  => U_Up + Step,
         A  => 2.0 * Offset_Limit * A_Up + Eta);
   end Lemma_Level_Product;
   --  The product of a level of the plain scheme.

   procedure Lemma_Product_Inputs (S_Up, X : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up : Real) is
      Limit : constant Dimensioned_Float := 2#1.0#E84;
   begin
      Lemma_In_Range (V_Up, S_Up, M_Up, B_Up, U_Up, A_Up);
      pragma Assert (R (Limit) = Offset_Limit);
      Lemma_Order (X, Limit);
      Lemma_Level_Product (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up);
   end Lemma_Product_Inputs;

   procedure Lemma_Level_Inputs (S_Up, X, C : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC : Real) is
      Bound : constant Dimensioned_Float := 2#1.0#E424;
   begin
      pragma Assert (R (Bound) = Level_Max);
      pragma Assert (abs R (C) <= R (Bound));
      Lemma_Magnitude (C);
      Lemma_Order (abs C, Bound);
   end Lemma_Level_Inputs;

   procedure Lemma_Plain_Level (S_Up, X, C : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, U, A : Real) is
   begin
      Lemma_Level_Product (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up);
      Lemma_Exact (C, abs R (C));
      Lemma_Sum
        (X1 => V_Up * R (X),
         X2 => R (C),
         F1 => S_Up * X,
         F2 => C,
         M1 => M_Up * R (X),
         M2 => abs R (C),
         B1 => B_Up * Offset_Limit,
         B2 => BC,
         U1 => U_Up + Step,
         U2 => 0.0,
         A1 => 2.0 * Offset_Limit * A_Up + Eta,
         A2 => 0.0,
         U  => U,
         A  => A);
   end Lemma_Plain_Level;

   procedure Lemma_Level_Lost (SX, C, P, S, LP, LS, L, Z : Real)
   with
     Pre  =>
       Z >= 0.0
       and then Z <= Scale_Max
       and then abs C <= Level_Max
       and then abs SX <= Near_One * Z + Shift
       and then Rounds (P, SX)
       and then Rounds (S, P + C)
       and then abs (LP - (SX - P)) <= Product_Lost_Slack * (abs SX + abs P) + Product_Lost_Residue
       and then Sum_Lost_Is_Near (LS, P, C, S)
       and then Rounds (L, LP + LS),
     Post =>
       abs L <= 27.0 * Epsilon * (Z + abs C) + 4.0 * Product_Lost_Residue
       and then abs L <= Range_Bound
       and then abs (LP + LS) <= Range_Bound
   is
      M : constant Real := Z + abs C;
   begin
      pragma Assert (abs (P - SX) <= Epsilon * (Near_One * Z + Shift) + Eta);
      pragma Assert (abs P <= 1.002 * Z + 2.0 * Shift);
      pragma Assert (abs LP <= 17.1 * Epsilon * Z + 2.0 * Product_Lost_Residue);
      pragma Assert (abs (P + C) <= 1.002 * M + 2.0 * Shift);
      pragma Assert (abs S <= 1.003 * M + 3.0 * Shift);
      pragma Assert (abs (LS - (P + C - S)) <= Sum_Lost_Slack * (2.005 * M + 5.0 * Shift) + Sum_Lost_Residue);
      pragma Assert (abs (P + C - S) <= Epsilon * (1.002 * M + 2.0 * Shift) + Eta);
      pragma Assert (abs LS <= 9.1 * Epsilon * M + Product_Lost_Residue);
      pragma Assert (abs (LP + LS) <= 26.2 * Epsilon * M + 3.0 * Product_Lost_Residue);
   end Lemma_Level_Lost;
   --  What the product and the sum of a level lost, together.

   procedure Lemma_Level_Facts (S_Up, X, C, LP, LS : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, Z : Real)
   with
     Pre  =>
       Level_Inputs (S_Up, X, C, V_Up, M_Up, B_Up, U_Up, A_Up, BC)
       and then Lost_By_Product (LP, S_Up, X)
       and then Lost_By_Sum (LS, S_Up * X, C)
       and then Z = M_Up * R (X),
     Post =>
       Z >= 0.0
       and then Z <= Scale_Max
       and then abs R (LP + LS) <= 27.0 * Epsilon * (Z + abs R (C)) + 4.0 * Product_Lost_Residue
       and then In_Range (LP + LS)
   is
   begin
      Lemma_Nonnegative (X);
      Lemma_Tracked_Size (S_Up, V_Up, M_Up, B_Up, U_Up, A_Up);
      Lemma_Scaled_Size (R (S_Up), R (X), M_Up, Z);
      Lemma_Rounds_Product (S_Up, X);
      Lemma_Rounds_Sum (S_Up * X, C);
      Lemma_Rounds_Sum (LP, LS);
      Lemma_Level_Lost (R (S_Up) * R (X), R (C), R (S_Up * X), R (S_Up * X + C), R (LP), R (LS), R (LP + LS), Z);
      Lemma_Bound_In_Range (LP + LS);
   end Lemma_Level_Facts;

   procedure Lemma_First_Lost (S_Up, X, C, LP, LS : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, B : Real) is
   begin
      Lemma_Level_Facts (S_Up, X, C, LP, LS, V_Up, M_Up, B_Up, U_Up, A_Up, BC, M_Up * R (X));
   end Lemma_First_Lost;

   procedure Lemma_Carried (R_Up, X : Dimensioned_Float; M_Up, Q_Up, BR_Up, Z : Real)
   with
     Pre  =>
       X >= 0.0
       and then R (X) <= Offset_Limit
       and then In_Range (X)
       and then In_Range (R_Up)
       and then Is_Lost (R_Up, M_Up, Q_Up, BR_Up)
       and then M_Up >= 0.0
       and then Z = M_Up * R (X)
       and then Z <= Scale_Max,
     Post =>
       abs R (R_Up * X) <= Q_Up * Z + 3.0 * Epsilon * Z + 1.25 * Offset_Limit * BR_Up + 2.0 * Eta
       and then Q_Up * Z >= 0.0
       and then In_Range (R_Up * X)
   is
      RX : constant Real := R (R_Up) * R (X);
   begin
      Lemma_Nonnegative (X);
      Lemma_Abs_Product (R (R_Up), R (X));
      Lemma_Product_Monotone (abs R (R_Up), Q_Up * M_Up + BR_Up, R (X), R (X));
      pragma Assert ((Q_Up * M_Up + BR_Up) * R (X) = Q_Up * Z + BR_Up * R (X));
      pragma Assert (BR_Up * R (X) <= BR_Up * Offset_Limit);
      pragma Assert (abs RX <= Q_Up * Z + BR_Up * Offset_Limit);
      Lemma_Product_Monotone (Q_Up, 1.0, Z, Z);
      Lemma_Product_Monotone (0.0, Q_Up, 0.0, Z);
      Lemma_Rounds_Product (R_Up, X);
      pragma Assert (abs R (R_Up * X) <= (1.0 + Epsilon) * (Q_Up * Z + BR_Up * Offset_Limit) + Eta);
      Lemma_Bound_In_Range (R_Up * X);
   end Lemma_Carried;
   --  What the level above had lost, times the time.

   procedure Lemma_Next_Lost
     (S_Up, X, C, LP, LS, R_Up : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, Q_Up, BR_Up, Q, B : Real)
   is
      Z : constant Real := M_Up * R (X);
      M : constant Real := Z + abs R (C);
   begin
      Lemma_Level_Facts (S_Up, X, C, LP, LS, V_Up, M_Up, B_Up, U_Up, A_Up, BC, Z);
      Lemma_Tracked_Size (S_Up, V_Up, M_Up, B_Up, U_Up, A_Up);
      Lemma_Carried (R_Up, X, M_Up, Q_Up, BR_Up, Z);
      Lemma_Rounds_Sum (R_Up * X, LP + LS);
      pragma Assert (abs R (R_Up * X + (LP + LS)) <= (1.0 + Epsilon) * (abs R (R_Up * X) + abs R (LP + LS)) + Eta);
      pragma
        Assert
          (abs R (R_Up * X + (LP + LS))
           <= Q_Up * Z + 31.0 * Epsilon * M + 1.5 * Offset_Limit * BR_Up + 5.0 * Product_Lost_Residue);
      Lemma_Product_Monotone (Q_Up + Lost_Step, Q, M, M);
      Lemma_Product_Monotone (0.0, Q_Up, 0.0, abs R (C));
      pragma Assert ((Q_Up + Lost_Step) * M = Q_Up * Z + Q_Up * abs R (C) + Lost_Step * M);
      pragma Assert (abs R (R_Up * X + (LP + LS)) <= Q * M + B);
      Lemma_Product_Monotone (Q, Lost_Slack_Max, M, Scale_Max + Level_Max);
      Lemma_Bound_In_Range (R_Up * X + (LP + LS));
   end Lemma_Next_Lost;

   procedure Lemma_Result (S_Up, X, LP, R_Up : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, Q_Up, BR_Up, A : Real)
   is
      Z : constant Real := M_Up * R (X);
      V : constant Real := V_Up * R (X);
      P : constant Real := R (S_Up * X);
   begin
      Lemma_Nonnegative (X);
      Lemma_Tracked_Size (S_Up, V_Up, M_Up, B_Up, U_Up, A_Up);
      Lemma_Scaled_Size (R (S_Up), R (X), M_Up, Z);
      Lemma_Rounds_Product (S_Up, X);

      --  The last product of the plain scheme.
      Lemma_Level_Product (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up);
      Lemma_Product_Monotone (U_Up + Step, 9.0 * Step, Z, Z);
      pragma Assert (abs (P - V) <= (U_Up + Step) * Z + 2.0 * Offset_Limit * A_Up + Eta);
      pragma Assert (abs (P - V) <= 9.0 * Step * Z + 2.0 * Shift);
      pragma Assert (abs V <= Z);
      pragma Assert (abs P <= 1.002 * Z + 2.0 * Shift);

      --  What that product lost.
      pragma Assert (abs (P - R (S_Up) * R (X)) <= Epsilon * (Near_One * Z + Shift) + Eta);
      pragma Assert (abs R (LP) <= 17.1 * Epsilon * Z + 2.0 * Product_Lost_Residue);

      --  What the scheme had lost, times the time.
      Lemma_Carried (R_Up, X, M_Up, Q_Up, BR_Up, Z);
      Lemma_Product_Monotone (Q_Up, Lost_Slack_Max, Z, Z);
      Lemma_Rounds_Sum (R_Up * X, LP);
      declare
         Corr : constant Real := R (R_Up * X + LP);
         Sum  : constant Real := R (R_Up * X) + R (LP);
      begin
         pragma Assert (abs (Corr - Sum) <= Epsilon * abs Sum + Eta);
         pragma Assert (abs Sum <= abs R (R_Up * X) + abs R (LP));
         pragma Assert (abs Corr <= (1.0 + Epsilon) * (abs R (R_Up * X) + abs R (LP)) + Eta);
         pragma Assert (abs R (R_Up * X) <= 131.0 * Epsilon * Z + 1.25 * Offset_Limit * BR_Up + 2.0 * Eta);
         pragma
           Assert
             (abs R (R_Up * X) + abs R (LP)
              <= 148.1 * Epsilon * Z + 1.25 * Offset_Limit * BR_Up + 2.0 * Eta + 2.0 * Product_Lost_Residue);
         pragma Assert (abs Corr <= 149.0 * Epsilon * Z + 1.5 * Offset_Limit * BR_Up + 3.0 * Product_Lost_Residue);
         pragma Assert (abs Corr <= Range_Bound);
         Lemma_Bound_In_Range (R_Up * X + LP);
         Lemma_Rounds_Sum (S_Up * X, R_Up * X + LP);
         pragma Assert (abs (R (S_Up * X + (R_Up * X + LP)) - (P + Corr)) <= Epsilon * abs (P + Corr) + Eta);
         pragma Assert (abs (R (S_Up * X + (R_Up * X + LP)) - (P + Corr)) <= Epsilon * (abs P + abs Corr) + Eta);
         pragma
           Assert
             (abs (R (S_Up * X + (R_Up * X + LP)) - V)
              <= (9.0 * Step + 151.0 * Epsilon) * Z + 2.0 * Offset_Limit * BR_Up + Lost_Residue_Step);
      end;
   end Lemma_Result;

   ------------------------------------------------------------------------------------------------------------------
   --  The scheme as Profiles computes it
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Coefficient_Bound (C : Dimensioned_Float; Limit : Real)
   with Pre => abs R (C) <= Limit and then Limit <= Level_Max, Post => abs C <= Coefficient_Bound
   is
   begin
      pragma Assert (R (Coefficient_Bound) = Level_Max);
      Lemma_Float_Bound (C, Coefficient_Bound);
   end Lemma_Coefficient_Bound;

   procedure Lemma_Scheme_Start (C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) is
   begin
      if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X) then
         Lemma_Exact (C_5, abs R (C_5));
         Lemma_Coefficient_Bound (C_1, K_1);
         Lemma_Coefficient_Bound (C_2, K_2);
         Lemma_Coefficient_Bound (C_3, K_3);
         Lemma_Coefficient_Bound (C_4, K_4);
         Lemma_Coefficient_Bound (C_5, K_5);
      end if;
   end Lemma_Scheme_Start;

   procedure Lemma_Scheme_Product (S : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) is
   begin
      if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X) and then Sum_Tracks (S, K, C_1, C_2, C_3, C_4, C_5, X) then
         declare
            V : constant Real := Partial (K, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X));
            M : constant Real := Partial (K, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X));
            Z : constant Real := M * R (X);
         begin
            Lemma_Nonnegative (X);
            Lemma_Product_Inputs (S, X, V, M, Level_Bound (K), Level_Slack (K), Level_Residue (K));
            Lemma_Tracked_Size (S, V, M, Level_Bound (K), Level_Slack (K), Level_Residue (K));
            Lemma_Scaled_Size (R (S), R (X), M, Z);
            Lemma_Rounds_Product (S, X);
            pragma Assert (R (Factor_Bound) = Factor_Limit);
            pragma Assert (R (Term_Bound) = Product_Limit);
            pragma Assert (abs R (S) <= R (Factor_Bound));
            Lemma_Float_Bound (S, Factor_Bound);
            pragma Assert (abs R (X) <= R (Factor_Bound));
            Lemma_Float_Bound (X, Factor_Bound);
            pragma Assert (abs R (S * X) <= R (Term_Bound));
            Lemma_Float_Bound (S * X, Term_Bound);
         end;
      end if;
   end Lemma_Scheme_Product;

   procedure Lemma_Partial_Step (K : Level; C_1, C_2, C_3, C_4, C_5, X, C : Real)
   with
     Pre  =>
       K <= 4
       and then
         C
         = (case K is
              when 4      => C_4,
              when 3      => C_3,
              when 2      => C_2,
              when others => C_1),
     Post => Partial (K + 1, C_1, C_2, C_3, C_4, C_5, X) * X + C = Partial (K, C_1, C_2, C_3, C_4, C_5, X)
   is
   begin
      case K is
         when 4      =>
            pragma Assert (Partial (5, C_1, C_2, C_3, C_4, C_5, X) * X + C = Partial (4, C_1, C_2, C_3, C_4, C_5, X));

         when 3      =>
            pragma Assert (Partial (4, C_1, C_2, C_3, C_4, C_5, X) * X + C = Partial (3, C_1, C_2, C_3, C_4, C_5, X));

         when 2      =>
            pragma Assert (Partial (3, C_1, C_2, C_3, C_4, C_5, X) * X + C = Partial (2, C_1, C_2, C_3, C_4, C_5, X));

         when others =>
            pragma Assert (Partial (2, C_1, C_2, C_3, C_4, C_5, X) * X + C = Partial (1, C_1, C_2, C_3, C_4, C_5, X));
      end case;
   end Lemma_Partial_Step;
   --  A level of the plain scheme is the level above it, times X, plus its coefficient.

   procedure Lemma_Level_Numbers (K : Level)
   with
     Pre  => K <= 4,
     Post =>
       Level_Bound (K + 1) * Offset_Limit + Level_Coefficient_Bound (K) = Level_Bound (K)
       and then Level_Bound (K) <= Level_Max
       and then Level_Slack (K) = Level_Slack (K + 1) + 2.0 * Step
       and then Level_Slack (K) <= Level_Slack_Max
       and then Level_Residue (K) >= 4.0 * Offset_Limit * Level_Residue (K + 1) + 3.0 * Eta
       and then Level_Residue (K) <= Level_Residue_Max
       and then Lost_Slack (K) = Lost_Slack (K + 1) + Lost_Step
       and then Lost_Slack (K) <= Lost_Slack_Max
       and then Lost_Residue (K) >= 2.0 * Offset_Limit * Lost_Residue (K + 1) + Lost_Residue_Step
       and then Lost_Residue (K) >= Lost_Residue_Step
       and then Lost_Residue (K) <= Lost_Residue_Max
   is
   begin
      case K is
         when 4      =>
            pragma Assert (Level_Bound (5) * Offset_Limit + Level_Coefficient_Bound (4) = Level_Bound (4));
            pragma Assert (Level_Residue (4) >= 4.0 * Offset_Limit * Level_Residue (5) + 3.0 * Eta);
            pragma Assert (Lost_Residue (4) >= 2.0 * Offset_Limit * Lost_Residue (5) + Lost_Residue_Step);

         when 3      =>
            pragma Assert (Level_Bound (4) * Offset_Limit + Level_Coefficient_Bound (3) = Level_Bound (3));
            pragma Assert (Level_Residue (3) >= 4.0 * Offset_Limit * Level_Residue (4) + 3.0 * Eta);
            pragma Assert (Lost_Residue (3) >= 2.0 * Offset_Limit * Lost_Residue (4) + Lost_Residue_Step);

         when 2      =>
            pragma Assert (Level_Bound (3) * Offset_Limit + Level_Coefficient_Bound (2) = Level_Bound (2));
            pragma Assert (Level_Residue (2) >= 4.0 * Offset_Limit * Level_Residue (3) + 3.0 * Eta);
            pragma Assert (Lost_Residue (2) >= 2.0 * Offset_Limit * Lost_Residue (3) + Lost_Residue_Step);

         when others =>
            pragma Assert (Level_Bound (2) * Offset_Limit + Level_Coefficient_Bound (1) = Level_Bound (1));
            pragma Assert (Level_Residue (1) >= 4.0 * Offset_Limit * Level_Residue (2) + 3.0 * Eta);
            pragma Assert (Lost_Residue (1) >= 2.0 * Offset_Limit * Lost_Residue (2) + Lost_Residue_Step);
      end case;
   end Lemma_Level_Numbers;
   --  The bounds of a level, against those of the level above it.

   procedure Lemma_Scheme_Sum (S_Up, C : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   is
      procedure Prove
      with
        Pre  =>
          K <= 4
          and then Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then abs C <= Coefficient_Bound
          and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5),
        Post =>
          In_Range (S_Up * X + C)
          and then abs (S_Up * X + C) <= Term_Bound
          and then Sum_Tracks (S_Up * X + C, K, C_1, C_2, C_3, C_4, C_5, X)
      is
      begin
         declare
            V : constant Real := Partial (K + 1, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X));
            M : constant Real :=
              Partial (K + 1, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X));
         begin
            Lemma_Same (C, Coefficient (K, C_1, C_2, C_3, C_4, C_5));
            Lemma_Level_Numbers (K);
            Lemma_Partial_Step (K, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X), R (C));
            Lemma_Partial_Step (K, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X), abs R (C));
            pragma Assert (abs R (C) <= Level_Coefficient_Bound (K));
            Lemma_Level_Inputs
              (S_Up,
               X,
               C,
               V,
               M,
               Level_Bound (K + 1),
               Level_Slack (K + 1),
               Level_Residue (K + 1),
               Level_Coefficient_Bound (K));
            Lemma_Plain_Level
              (S_Up,
               X,
               C,
               V,
               M,
               Level_Bound (K + 1),
               Level_Slack (K + 1),
               Level_Residue (K + 1),
               Level_Coefficient_Bound (K),
               Level_Slack (K),
               Level_Residue (K));
            pragma
              Assert
                (Tracks
                   (V * R (X) + R (C),
                    S_Up * X + C,
                    M * R (X) + abs R (C),
                    Level_Bound (K),
                    Level_Slack (K),
                    Level_Residue (K)));
            pragma Assert (Sum_Tracks (S_Up * X + C, K, C_1, C_2, C_3, C_4, C_5, X));
            Lemma_Tracked_Size
              (S_Up * X + C,
               V * R (X) + R (C),
               M * R (X) + abs R (C),
               Level_Bound (K),
               Level_Slack (K),
               Level_Residue (K));
            pragma Assert (R (Term_Bound) = Product_Limit);
            pragma Assert (abs R (S_Up * X + C) <= R (Term_Bound));
            Lemma_Float_Bound (S_Up * X + C, Term_Bound);
         end;
      end Prove;
   begin
      if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
        and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
        and then Product_Is_Small (S_Up, X)
        and then abs C <= Coefficient_Bound
        and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5)
      then
         Prove;
      end if;
   end Lemma_Scheme_Sum;

   procedure Lemma_Scheme_Lost
     (S_Up, C, LP, LS, R_Up : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   is
      procedure Prove
      with
        Pre  =>
          K <= 4
          and then Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then abs C <= Coefficient_Bound
          and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5)
          and then Lost_By_Product (LP, S_Up, X)
          and then Lost_By_Sum (LS, S_Up * X, C)
          and then In_Range (R_Up)
          and then (if K <= 3 then Is_Carried (R_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)),
        Post =>
          In_Range (LP + LS)
          and then
            (if K = 4
             then Is_Carried (LP + LS, K, C_1, C_2, C_3, C_4, C_5, X)
             else
               In_Range (R_Up * X)
               and then In_Range (R_Up * X + (LP + LS))
               and then Is_Carried (R_Up * X + (LP + LS), K, C_1, C_2, C_3, C_4, C_5, X))
      is
      begin
         declare
            V : constant Real := Partial (K + 1, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X));
            M : constant Real :=
              Partial (K + 1, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X));
         begin
            Lemma_Same (C, Coefficient (K, C_1, C_2, C_3, C_4, C_5));
            Lemma_Level_Numbers (K);
            Lemma_Partial_Step (K, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X), R (C));
            Lemma_Partial_Step (K, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X), abs R (C));
            pragma Assert (abs R (C) <= Level_Coefficient_Bound (K));
            Lemma_Level_Inputs
              (S_Up,
               X,
               C,
               V,
               M,
               Level_Bound (K + 1),
               Level_Slack (K + 1),
               Level_Residue (K + 1),
               Level_Coefficient_Bound (K));
            if K = 4 then
               Lemma_First_Lost
                 (S_Up,
                  X,
                  C,
                  LP,
                  LS,
                  V,
                  M,
                  Level_Bound (K + 1),
                  Level_Slack (K + 1),
                  Level_Residue (K + 1),
                  Level_Coefficient_Bound (K),
                  Lost_Residue (K));
               pragma Assert (In_Range (LP) and then In_Range (LS));
               pragma Assert (In_Range (LP + LS));
               pragma Assert (Lost_Slack (K) = Lost_Step);
               pragma Assert (Is_Carried (LP + LS, K, C_1, C_2, C_3, C_4, C_5, X));
            else
               Lemma_Next_Lost
                 (S_Up,
                  X,
                  C,
                  LP,
                  LS,
                  R_Up,
                  V,
                  M,
                  Level_Bound (K + 1),
                  Level_Slack (K + 1),
                  Level_Residue (K + 1),
                  Level_Coefficient_Bound (K),
                  Lost_Slack (K + 1),
                  Lost_Residue (K + 1),
                  Lost_Slack (K),
                  Lost_Residue (K));
               pragma Assert (In_Range (LP) and then In_Range (LS));
               pragma Assert (In_Range (LP + LS));
               pragma Assert (In_Range (R_Up * X));
               pragma Assert (In_Range (R_Up * X + (LP + LS)));
               pragma Assert (Is_Carried (R_Up * X + (LP + LS), K, C_1, C_2, C_3, C_4, C_5, X));
            end if;
         end;
      end Prove;
   begin
      if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
        and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
        and then Product_Is_Small (S_Up, X)
        and then abs C <= Coefficient_Bound
        and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5)
        and then Lost_By_Product (LP, S_Up, X)
        and then Lost_By_Sum (LS, S_Up * X, C)
        and then In_Range (R_Up)
        and then (if K <= 3 then Is_Carried (R_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X))
      then
         Prove;
      end if;
   end Lemma_Scheme_Lost;

   procedure Lemma_Scheme_Result (S_Up, LP, R_Up : Dimensioned_Float; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   is
      procedure Prove
      with
        Pre  =>
          Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then Lost_By_Product (LP, S_Up, X)
          and then In_Range (R_Up)
          and then Is_Carried (R_Up, 1, C_1, C_2, C_3, C_4, C_5, X),
        Post =>
          In_Range (R_Up * X)
          and then In_Range (R_Up * X + LP)
          and then Is_Accurate (S_Up * X + (R_Up * X + LP), C_1, C_2, C_3, C_4, C_5, X)
      is
      begin
         declare
            V : constant Real := Partial (1, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X));
            M : constant Real := Partial (1, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X));
         begin
            Lemma_Nonnegative (X);
            Lemma_Product_Inputs (S_Up, X, V, M, Level_Bound (1), Level_Slack (1), Level_Residue (1));
            pragma Assert (Is_Lost (R_Up, M, Lost_Slack (1), Lost_Residue (1)));
            pragma Assert (Compensated_Residue >= 2.0 * Offset_Limit * Lost_Residue (1) + Lost_Residue_Step);
            Lemma_Result
              (S_Up,
               X,
               LP,
               R_Up,
               V,
               M,
               Level_Bound (1),
               Level_Slack (1),
               Level_Residue (1),
               Lost_Slack (1),
               Lost_Residue (1),
               Compensated_Residue);
            pragma Assert (V * R (X) = Polynomial (R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X)));
            pragma
              Assert (M * R (X) = Polynomial (abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X)));
            pragma Assert (Is_Accurate (S_Up * X + (R_Up * X + LP), C_1, C_2, C_3, C_4, C_5, X));
         end;
      end Prove;
   begin
      if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
        and then Sum_Tracks (S_Up, 1, C_1, C_2, C_3, C_4, C_5, X)
        and then Product_Is_Small (S_Up, X)
        and then Lost_By_Product (LP, S_Up, X)
        and then In_Range (R_Up)
        and then Is_Carried (R_Up, 1, C_1, C_2, C_3, C_4, C_5, X)
      then
         Prove;
      end if;
   end Lemma_Scheme_Result;

end Prunt.Motion_Planner.Trajectory.Evaluation.Compensated;
