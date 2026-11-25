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

with Ada.Strings;
with Ada.Strings.Fixed;

package body Prunt.Wizards is

   use type JSON.JSON_Value_Type;

   function Number_Value (Answer : Wizard_Answer; ID : Virtual_String) return Long_Float is
   begin
      if not Answer.Numbers.Contains (ID) then
         raise Wizard_Answer_Error with "The answer has no number for " & Conversions.To_UTF_8_String (ID) & ".";
      end if;
      return Answer.Numbers (ID);
   end Number_Value;

   function Text_Value (Answer : Wizard_Answer; ID : Virtual_String) return Virtual_String is
   begin
      if not Answer.Texts.Contains (ID) then
         raise Wizard_Answer_Error with "The answer has no text for " & Conversions.To_UTF_8_String (ID) & ".";
      end if;
      return Answer.Texts (ID);
   end Text_Value;

   function Parse_Answer (Action : Virtual_String; Values : JSON.JSON_Value) return Wizard_Answer is
      Result : Wizard_Answer := (Action => Action, others => <>);

      procedure Add (Name : Virtual_String; Value : JSON.JSON_Value);

      procedure Add (Name : Virtual_String; Value : JSON.JSON_Value) is
      begin
         case JSON.Kind (Value) is
            when JSON.JSON_Int_Type     =>
               Result.Numbers.Include (Name, Long_Float (Long_Long_Integer'(JSON.Get (Value))));

            when JSON.JSON_Float_Type   =>
               Result.Numbers.Include (Name, JSON.Get (Value));

            when JSON.JSON_String_Type  =>
               Result.Texts.Include (Name, JSON.Get (Value));

            when JSON.JSON_Boolean_Type =>
               Result.Texts.Include (Name, Virtual_String'(if Boolean'(JSON.Get (Value)) then "true" else "false"));

            when JSON.JSON_Null_Type    =>
               --  An empty number input. The wizard sees no value, as if the input were missing.
               null;

            when others                 =>
               raise Wizard_Answer_Error
                 with "The answer for " & Conversions.To_UTF_8_String (Name) & " is not a number, string or boolean.";
         end case;
      end Add;
   begin
      if JSON.Kind (Values) = JSON.JSON_Null_Type then
         return Result;
      elsif JSON.Kind (Values) /= JSON.JSON_Object_Type then
         raise Wizard_Answer_Error with "The answer values are not a JSON object.";
      end if;

      JSON.Map_JSON_Object (Values, Add'Access);
      return Result;
   end Parse_Answer;

   function Number_JSON (Value : Long_Float) return JSON.JSON_Value
   is (if Value'Valid then JSON.Create (Value) else JSON.Create);
   --  Return Value, or null if it is not finite, which JSON cannot hold.

   function Strings_JSON (Strings : String_Vectors.Vector) return JSON.JSON_Array;
   function Widget_JSON (Widget : Wizard_Widget) return JSON.JSON_Value;
   function Step_JSON (Step : Wizard_Step) return JSON.JSON_Value;

   function Strings_JSON (Strings : String_Vectors.Vector) return JSON.JSON_Array is
   begin
      return Result : JSON.JSON_Array do
         for S of Strings loop
            JSON.Append (Result, JSON.Create (S));
         end loop;
      end return;
   end Strings_JSON;

   function Widget_JSON (Widget : Wizard_Widget) return JSON.JSON_Value is
      Kind_Name : constant Virtual_String :=
        (case Widget.Kind is
           when Text_Widget         => "Text",
           when Readout_Widget      => "Readout",
           when Number_Input_Widget => "Number_Input",
           when Choice_Widget       => "Choice",
           when Jog_Widget          => "Jog",
           when Plot_Widget         => "Plot",
           when Table_Widget        => "Table");
      Result    : constant JSON.JSON_Value := JSON.Create_Object;
   begin
      Result.Set_Field ("Kind", Kind_Name);
      Result.Set_Field ("ID", Widget.ID);
      Result.Set_Field ("Label", Widget.Label);

      case Widget.Kind is
         when Text_Widget         =>
            Result.Set_Field ("Markup", Widget.Markup);

         when Readout_Widget      =>
            Result.Set_Field ("Unit", Widget.Unit);
            Result.Set_Field ("Value", Widget.Value);

         when Number_Input_Widget =>
            Result.Set_Field ("Unit", Widget.Unit);
            Result.Set_Field ("Minimum", Number_JSON (Widget.Minimum));
            Result.Set_Field ("Maximum", Number_JSON (Widget.Maximum));
            Result.Set_Field ("Default", Number_JSON (Widget.Default));

         when Jog_Widget          =>
            declare
               Steps : JSON.JSON_Array;
            begin
               for Step of Widget.Steps loop
                  JSON.Append (Steps, Number_JSON (Step));
               end loop;
               Result.Set_Field ("Unit", Widget.Unit);
               Result.Set_Field ("Steps", Steps);
            end;

         when Choice_Widget       =>
            Result.Set_Field ("Options", Strings_JSON (Widget.Options));
            Result.Set_Field ("Default_Index", Widget.Default_Index);

         when Plot_Widget         =>
            declare
               Lines : JSON.JSON_Array;
            begin
               for Line of Widget.Lines loop
                  declare
                     Line_JSON : constant JSON.JSON_Value := JSON.Create_Object;
                  begin
                     Line_JSON.Set_Field ("Label", Line.Label);
                     Line_JSON.Set_Field ("Value", Number_JSON (Line.Value));
                     JSON.Append (Lines, Line_JSON);
                  end;
               end loop;
               Result.Set_Field ("X_Label", Widget.X_Label);
               Result.Set_Field ("X_Unit", Widget.X_Unit);
               Result.Set_Field ("Y_Label", Widget.Y_Label);
               Result.Set_Field ("Y_Unit", Widget.Y_Unit);
               Result.Set_Field ("Series", Strings_JSON (Widget.Series));
               Result.Set_Field ("Lines", Lines);
            end;

         when Table_Widget        =>
            declare
               Rows : JSON.JSON_Array;
            begin
               for Row of Widget.Rows loop
                  JSON.Append (Rows, JSON.Create (Strings_JSON (Row)));
               end loop;
               Result.Set_Field ("Columns", Strings_JSON (Widget.Columns));
               Result.Set_Field ("Rows", Rows);
            end;
      end case;

      return Result;
   end Widget_JSON;

   function Step_JSON (Step : Wizard_Step) return JSON.JSON_Value is
      Result  : constant JSON.JSON_Value := JSON.Create_Object;
      Widgets : JSON.JSON_Array;
      Actions : JSON.JSON_Array;
   begin
      for Widget of Step.Widgets loop
         JSON.Append (Widgets, Widget_JSON (Widget));
      end loop;

      for Action of Step.Actions loop
         declare
            Action_JSON : constant JSON.JSON_Value := JSON.Create_Object;
         begin
            Action_JSON.Set_Field ("ID", Action.ID);
            Action_JSON.Set_Field ("Label", Action.Label);
            Action_JSON.Set_Field
              ("Style",
               Virtual_String'
                 (case Action.Style is
                    when Primary_Action   => "Primary",
                    when Secondary_Action => "Secondary",
                    when Danger_Action    => "Danger"));
            JSON.Append (Actions, Action_JSON);
         end;
      end loop;

      Result.Set_Field ("ID", Step.ID);
      Result.Set_Field ("Title", Step.Title);
      Result.Set_Field ("Text", Step.Text);
      Result.Set_Field ("Widgets", Widgets);
      Result.Set_Field ("Actions", Actions);
      return Result;
   end Step_JSON;

   function Declaration_JSON
     (Declaration : Wizard_Declaration; Unavailable_Reason : Virtual_String) return JSON.JSON_Value
   is
      Result     : constant JSON.JSON_Value := JSON.Create_Object;
      Parameters : JSON.JSON_Array;
      Links      : JSON.JSON_Array;
   begin
      for Parameter of Declaration.Parameters loop
         declare
            Parameter_JSON : constant JSON.JSON_Value := JSON.Create_Object;
         begin
            Parameter_JSON.Set_Field ("Name", Parameter.Name);
            Parameter_JSON.Set_Field ("Label", Parameter.Label);
            Parameter_JSON.Set_Field ("Options", Strings_JSON (Parameter.Options));
            JSON.Append (Parameters, Parameter_JSON);
         end;
      end loop;

      for Link of Declaration.Config_Links loop
         JSON.Append (Links, JSON.Create (Strings_JSON (Link)));
      end loop;

      Result.Set_Field ("ID", Declaration.ID);
      Result.Set_Field ("Title", Declaration.Title);
      Result.Set_Field ("Description", Declaration.Description);
      Result.Set_Field ("Parameters", Parameters);
      Result.Set_Field ("Config_Links", Links);
      Result.Set_Field ("Available", Unavailable_Reason.Is_Empty);
      Result.Set_Field ("Unavailable_Reason", Unavailable_Reason);
      return Result;
   end Declaration_JSON;

   function Snapshot_JSON (Snapshot : Run_Snapshot) return Virtual_String is
      Result     : constant JSON.JSON_Value := JSON.Create_Object;
      Parameters : constant JSON.JSON_Value := JSON.Create_Object;
      Plots      : constant JSON.JSON_Value := JSON.Create_Object;

      function Image (N : Run_Number) return Virtual_String
      is (Conversions.To_Virtual_String (Ada.Strings.Fixed.Trim (N'Image, Ada.Strings.Both)));
      function Image (N : Step_Number) return Virtual_String
      is (Conversions.To_Virtual_String (Ada.Strings.Fixed.Trim (N'Image, Ada.Strings.Both)));
   begin
      for Parameter in Snapshot.Parameters.Iterate loop
         Parameters.Set_Field (String_Maps.Key (Parameter), String_Maps.Element (Parameter));
      end loop;

      for Plot in Snapshot.Plots.Iterate loop
         declare
            Series_JSON : JSON.JSON_Array;
         begin
            for Series of Plot_Data_Maps.Element (Plot) loop
               declare
                  Points : JSON.JSON_Array;
               begin
                  for Point of Series loop
                     JSON.Append (Points, JSON.Create (JSON."&" (Number_JSON (Point.X), Number_JSON (Point.Y))));
                  end loop;
                  JSON.Append (Series_JSON, JSON.Create (Points));
               end;
            end loop;
            Plots.Set_Field (Plot_Data_Maps.Key (Plot), Series_JSON);
         end;
      end loop;

      Result.Set_Field ("Run", Image (Snapshot.Run));
      Result.Set_Field ("Wizard", Snapshot.Wizard);
      Result.Set_Field ("Title", Snapshot.Title);
      Result.Set_Field ("Parameters", Parameters);
      Result.Set_Field ("Phase", Conversions.To_Virtual_String (Snapshot.Phase'Image));
      Result.Set_Field ("Sequence", Image (Snapshot.Sequence));
      Result.Set_Field ("Step", Step_JSON (Snapshot.Step));
      Result.Set_Field ("Plots", Plots);
      Result.Set_Field ("Message", Snapshot.Message);
      return JSON.Write (Result);
   end Snapshot_JSON;

   function Offers_Action (Step : Wizard_Step; Action : Virtual_String) return Boolean
   is ((for some A of Step.Actions => A.ID = Action)
       or else (for some W of Step.Widgets => W.Kind = Jog_Widget and then W.ID = Action));
   --  Return whether Step can be answered with Action: one of its buttons or one of its jog widgets.

   protected body Run_State is
      procedure Open is
      begin
         Session_Count := @ + 1;
         Session_Open := True;
      end Open;

      procedure Close (Message : Virtual_String; Ended_Run : out Boolean) is
      begin
         Session_Open := False;
         Ended_Run := Current.Phase in Active_Run_Phase;
         if Ended_Run then
            End_Run (Cancelled, Message);
         end if;
      end Close;

      function Current_Session return Runner_Session is
      begin
         return (if Session_Open then Session_Count else 0);
      end Current_Session;

      function Cancellation_Count return Cancellation_Number is
      begin
         return Cancel_Count;
      end Cancellation_Count;

      procedure Begin_Run
        (Session       : Runner_Session;
         Cancellations : Cancellation_Number;
         Wizard        : Virtual_String;
         Title         : Virtual_String;
         Parameters    : Wizard_Parameters;
         Run           : Wizard_Run'Class;
         Number        : out Run_Number;
         Accepted      : out Boolean) is
      begin
         Number := 0;
         Accepted :=
           Session_Open
           and then Session /= 0
           and then Session = Session_Count
           and then Cancellations = Cancel_Count
           and then Current.Phase not in Active_Run_Phase;
         if not Accepted then
            return;
         end if;

         Next_Number := @ + 1;
         Current :=
           (Run        => Next_Number,
            Wizard     => Wizard,
            Title      => Title,
            Parameters => Parameters,
            Phase      => Starting,
            others     => <>);
         Pending := Wizard_Run_Holders.To_Holder (Run);
         Answer_Ready := False;
         Cancel_Requested := False;
         Wanted_Motion := Finished_Motion;
         Number := Next_Number;
      end Begin_Run;

      entry Next_Run (Run : out Wizard_Run_Holders.Holder; Number : out Run_Number) when not Pending.Is_Empty is
      begin
         Run := Pending;
         Pending.Clear;
         Number := Current.Run;
      end Next_Run;

      procedure Show_Step (Step : Wizard_Step; Wanting_Answer : Boolean) is
      begin
         if Current.Phase not in Active_Run_Phase then
            return;
         end if;

         Current.Step := Step;
         Current.Sequence := @ + 1;
         Current.Phase := (if Wanting_Answer then Waiting_For_Answer else Working);
         Answer_Ready := False;
      end Show_Step;

      entry Wait_For_Answer (Answer : out Wizard_Answer; Was_Cancelled : out Boolean)
        when Answer_Ready or else Cancel_Requested
      is
      begin
         Was_Cancelled := Cancel_Requested;
         if Was_Cancelled then
            Answer := (others => <>);
         else
            Answer := Ready_Answer;
            Answer_Ready := False;
            Current.Phase := Working;
         end if;
      end Wait_For_Answer;

      procedure Submit_Answer
        (Run : Run_Number; Sequence : Step_Number; Answer : Wizard_Answer; Result : out Answer_Result) is
      begin
         if Run /= Current.Run or else Sequence /= Current.Sequence then
            Result := Answer_Stale;
         elsif Current.Phase /= Waiting_For_Answer or else Answer_Ready or else Cancel_Requested then
            Result := Answer_Not_Wanted;
         elsif not Offers_Action (Current.Step, Answer.Action) then
            Result := Answer_Unknown_Action;
         else
            Ready_Answer := Answer;
            Answer_Ready := True;
            Result := Answer_Accepted;
         end if;
      end Submit_Answer;

      procedure Begin_Motion (Number : out Motion_Number) is
      begin
         Motion_Count := @ + 1;
         Wanted_Motion := Motion_Count;
         Number := Motion_Count;
         if Current.Phase in Active_Run_Phase then
            Current.Phase := Working;
         end if;
      end Begin_Motion;

      procedure Motion_Done (Number : Motion_Number) is
      begin
         if Number = Wanted_Motion then
            Finished_Motion := Number;
         end if;
      end Motion_Done;

      entry Wait_For_Motion (Was_Cancelled : out Boolean) when Finished_Motion = Wanted_Motion or else Cancel_Requested
      is
      begin
         Was_Cancelled := Cancel_Requested;
      end Wait_For_Motion;

      procedure Set_Plot_Series (Plot : Virtual_String; Series : Positive; Points : Plot_Point_Vectors.Vector) is
         Data : Plot_Series_Vectors.Vector := (if Current.Plots.Contains (Plot) then Current.Plots (Plot) else []);
      begin
         while Natural (Data.Length) < Series loop
            Data.Append (Plot_Point_Vectors.Empty_Vector);
         end loop;
         Data (Series) := Points;
         Current.Plots.Include (Plot, Data);
      end Set_Plot_Series;

      procedure Request_Cancel (Run_Was_Active : out Boolean) is
      begin
         Cancel_Count := @ + 1;
         Run_Was_Active := Current.Phase in Active_Run_Phase;
         if Run_Was_Active then
            Cancel_Requested := True;
         end if;
      end Request_Cancel;

      function Is_Cancelled return Boolean is
      begin
         return Cancel_Requested;
      end Is_Cancelled;

      procedure End_Run (Phase : Run_Phase; Message : Virtual_String := "") is
      begin
         if Current.Phase not in Active_Run_Phase then
            return;
         end if;

         Current.Phase := Phase;
         Current.Message := Message;
         Current.Step.Actions.Clear;
         Current.Sequence := @ + 1;
         Pending.Clear;
         Answer_Ready := False;
         Cancel_Requested := False;
      end End_Run;

      procedure Dismiss (Run : Run_Number; Accepted : out Boolean) is
      begin
         Accepted := Run = Current.Run and then Current.Phase in Finished | Failed | Cancelled;
         if Accepted then
            Current := (others => <>);
         end if;
      end Dismiss;

      function Is_Active return Boolean is
      begin
         return Current.Phase in Active_Run_Phase;
      end Is_Active;

      function Snapshot return Run_Snapshot is
      begin
         return Current;
      end Snapshot;
   end Run_State;

end Prunt.Wizards;
