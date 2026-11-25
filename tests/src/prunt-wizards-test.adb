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

package body Prunt.Wizards.Test is


   type Test_Run is new Wizard_Run with null record;

   overriding
   procedure Run (This : in out Test_Run; Context : in out Wizard_Context'Class) is null;

   function Step_With_Actions return Wizard_Step;
   --  Return a step offering a "next" button and a "jog" jog widget.

   function Step_With_Actions return Wizard_Step is
   begin
      return Result : Wizard_Step := (ID => "position", Title => "Position", Text => "Move it.", others => <>) do
         Result.Widgets.Append
           (Wizard_Widget'(Kind => Jog_Widget, ID => "jog", Label => "Jog", Unit => "mm", Steps => [1.0]));
         Result.Actions.Append (Wizard_Action'(ID => "next", Label => "Next", Style => Primary_Action));
      end return;
   end Step_With_Actions;

   procedure Test_Run_Lifecycle (T : in out Trendy_Test.Operation'Class);
   procedure Test_Cancel (T : in out Trendy_Test.Operation'Class);
   procedure Test_Motion (T : in out Trendy_Test.Operation'Class);
   procedure Test_Answers (T : in out Trendy_Test.Operation'Class);
   procedure Test_Snapshot_JSON (T : in out Trendy_Test.Operation'Class);
   procedure Test_Widget_JSON (T : in out Trendy_Test.Operation'Class);
   procedure Test_Sessions (T : in out Trendy_Test.Operation'Class);

   procedure Test_Run_Lifecycle (T : in out Trendy_Test.Operation'Class) is
      State         : Run_State;
      Number        : Run_Number;
      Second        : Run_Number;
      Accepted      : Boolean;
      Taken         : Wizard_Run_Holders.Holder;
      Taken_Number  : Run_Number;
      Result        : Answer_Result;
      Answer        : Wizard_Answer;
      Was_Cancelled : Boolean;
   begin
      T.Register;
      State.Open;

      T.Assert (not State.Is_Active and then State.Snapshot.Phase = No_Run, "A new state has no run");

      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert (Accepted and then State.Is_Active, "A run starts when none is active");
      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "other",
         "Other",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Second,
         Accepted);
      T.Assert (not Accepted, "A second run is refused while one is active");

      State.Next_Run (Taken, Taken_Number);
      T.Assert (not Taken.Is_Empty and then Taken_Number = Number, "The wizard task is handed the run");

      State.Show_Step (Step_With_Actions, Wanting_Answer => True);
      T.Assert (State.Snapshot.Phase = Waiting_For_Answer, "A shown step waits for its answer");

      State.Submit_Answer (Number, State.Snapshot.Sequence + 1, (Action => "next", others => <>), Result);
      T.Assert (Result = Answer_Stale, "An answer to another step is stale");
      State.Submit_Answer (Number + 1, State.Snapshot.Sequence, (Action => "next", others => <>), Result);
      T.Assert (Result = Answer_Stale, "An answer to another run is stale");
      State.Submit_Answer (Number, State.Snapshot.Sequence, (Action => "skip", others => <>), Result);
      T.Assert (Result = Answer_Unknown_Action, "An action the step does not offer is refused");

      State.Submit_Answer (Number, State.Snapshot.Sequence, (Action => "jog", others => <>), Result);
      T.Assert (Result = Answer_Accepted, "A jog widget's ID answers the step");
      State.Submit_Answer (Number, State.Snapshot.Sequence, (Action => "next", others => <>), Result);
      T.Assert (Result = Answer_Not_Wanted, "Only the first answer is taken");

      State.Wait_For_Answer (Answer, Was_Cancelled);
      T.Assert (not Was_Cancelled and then Answer.Action = "jog", "The wizard gets the first answer");
      T.Assert (State.Snapshot.Phase = Working, "A run works on its answer");

      State.End_Run (Finished);
      T.Assert
        (not State.Is_Active
         and then State.Snapshot.Phase = Finished
         and then State.Snapshot.Step.Actions.Is_Empty,
         "An ended run keeps its last step without actions");

      State.Dismiss (Number + 1, Accepted);
      T.Assert (not Accepted, "Only the last run can be dismissed");
      State.Dismiss (Number, Accepted);
      T.Assert (Accepted and then State.Snapshot.Phase = No_Run, "A dismissed run is forgotten");

      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Second,
         Accepted);
      T.Assert (Accepted and then Second /= Number, "A later run gets a new number");
   end Test_Run_Lifecycle;

   procedure Test_Cancel (T : in out Trendy_Test.Operation'Class) is
      State          : Run_State;
      Number         : Run_Number;
      Accepted       : Boolean;
      Run_Was_Active : Boolean;
      Answer         : Wizard_Answer;
      Was_Cancelled  : Boolean;
      Result         : Answer_Result;
      Before         : Cancellation_Number;
   begin
      T.Register;
      State.Open;

      --  As a wizard start that read the count, and saw no cancellation in progress, before a cancellation began.
      Before := State.Cancellation_Count;
      State.Request_Cancel (Run_Was_Active);
      T.Assert (not Run_Was_Active and then not State.Is_Cancelled, "Cancelling without a run cancels no run");
      T.Assert (State.Cancellation_Count /= Before, "A cancellation without a run is still counted");

      State.Begin_Run
        (State.Current_Session,
         Before,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert
        (not Accepted and then not State.Is_Active, "A run made before a cancellation that found no run is refused");

      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      State.Show_Step (Step_With_Actions, Wanting_Answer => True);
      State.Request_Cancel (Run_Was_Active);
      T.Assert (Run_Was_Active and then State.Is_Cancelled, "An active run is cancelled");

      State.Submit_Answer (Number, State.Snapshot.Sequence, (Action => "next", others => <>), Result);
      T.Assert (Result = Answer_Not_Wanted, "A cancelled run takes no answer");

      State.Wait_For_Answer (Answer, Was_Cancelled);
      T.Assert (Was_Cancelled, "A wizard waiting for an answer learns of the cancellation");

      State.End_Run (Cancelled);
      T.Assert
        (State.Snapshot.Phase = Cancelled and then not State.Is_Cancelled, "Ending the run clears the cancellation");
   end Test_Cancel;

   procedure Test_Motion (T : in out Trendy_Test.Operation'Class) is
      State          : Run_State;
      Number         : Run_Number;
      Accepted       : Boolean;
      Motion         : Motion_Number;
      Was_Cancelled  : Boolean;
      Waited         : Boolean;
      Run_Was_Active : Boolean;
   begin
      T.Register;
      State.Open;

      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      State.Begin_Motion (Motion);
      T.Assert (State.Snapshot.Phase = Working, "A run is working during its motion");

      select
         State.Wait_For_Motion (Was_Cancelled);
         Waited := True;
      else
         Waited := False;
      end select;
      T.Assert (not Waited, "The wait lasts until the motion is done");

      State.Motion_Done (Motion + 1);
      select
         State.Wait_For_Motion (Was_Cancelled);
         Waited := True;
      else
         Waited := False;
      end select;
      T.Assert (not Waited, "Another motion's completion does not end the wait");

      State.Motion_Done (Motion);
      select
         State.Wait_For_Motion (Was_Cancelled);
         Waited := True;
      else
         Waited := False;
      end select;
      T.Assert (Waited and then not Was_Cancelled, "The motion's completion ends the wait");

      State.Begin_Motion (Motion);
      State.Request_Cancel (Run_Was_Active);
      select
         State.Wait_For_Motion (Was_Cancelled);
         Waited := True;
      else
         Waited := False;
      end select;
      T.Assert (Waited and then Was_Cancelled, "A cancellation ends the wait for discarded motion");
   end Test_Motion;

   procedure Test_Answers (T : in out Trendy_Test.Operation'Class) is
      Answer : constant Wizard_Answer :=
        Parse_Answer ("next", JSON.Read ("{""D"": -2, ""F"": 0.5, ""S"": ""X_AXIS"", ""B"": true}"));
      Raised : Boolean;
   begin
      T.Register;

      T.Assert (Answer.Action = "next", "The answer keeps its action");
      T.Assert (Number_Value (Answer, "D") = -2.0, "An integer answer is a number");
      T.Assert (Number_Value (Answer, "F") = 0.5, "A real answer is a number");
      T.Assert (Text_Value (Answer, "S") = "X_AXIS", "A string answer is a text");
      T.Assert (Text_Value (Answer, "B") = "true", "A boolean answer is the text true or false");

      Raised := False;
      declare
         Ignored : Long_Float;
      begin
         Ignored := Number_Value (Answer, "S");
      exception
         when Wizard_Answer_Error =>
            Raised := True;
      end;
      T.Assert (Raised, "A text is not a number");

      Raised := False;
      declare
         Ignored : Wizard_Answer;
      begin
         Ignored := Parse_Answer ("next", JSON.Read ("[1]"));
      exception
         when Wizard_Answer_Error =>
            Raised := True;
      end;
      T.Assert (Raised, "Values must be an object");

      T.Assert
        (Parse_Answer ("next", JSON.Create).Numbers.Is_Empty, "An answer without values is an answer to a button");
   end Test_Answers;

   procedure Test_Snapshot_JSON (T : in out Trendy_Test.Operation'Class) is
      State    : Run_State;
      Number   : Run_Number;
      Accepted : Boolean;
      Points   : Plot_Point_Vectors.Vector;
      Parsed   : JSON.JSON_Value;
      Params   : Wizard_Parameters;
   begin
      T.Register;
      State.Open;

      Params.Include ("Axis", "X_AXIS");
      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         Params,
         Test_Run'(null record),
         Number,
         Accepted);
      State.Show_Step (Step_With_Actions, Wanting_Answer => True);
      Points.Append (Plot_Point'(X => 1.0, Y => 2.0));
      Points.Append (Plot_Point'(X => 3.0, Y => 4.0));
      State.Set_Plot_Series ("readings", 2, Points);

      Parsed := JSON.Read (Snapshot_JSON (State.Snapshot));
      T.Assert (Virtual_String'(JSON.Get (Parsed, "Phase")) = "WAITING_FOR_ANSWER", "The phase is in the JSON");
      T.Assert (Virtual_String'(JSON.Get (Parsed, "Wizard")) = "test", "The wizard is in the JSON");
      T.Assert
        (Virtual_String'(JSON.Get (JSON.Get (Parsed, "Parameters"), "Axis")) = "X_AXIS",
         "The parameters are in the JSON");
      T.Assert
        (JSON.Length (JSON.Get_Array (JSON.Get (JSON.Get (Parsed, "Step"), "Widgets"))) = 1,
         "The step's widgets are in the JSON");

      declare
         Series : constant JSON.JSON_Array := JSON.Get_Array (JSON.Get (Parsed, "Plots"), "readings");
      begin
         T.Assert
           (JSON.Length (Series) = 2 and then JSON.Length (JSON.Get_Array (JSON.Get (Series, 1))) = 0,
            "Setting series 2 adds an empty series 1");
         T.Assert
           (Long_Float'(JSON.Get (JSON.Get (JSON.Get_Array (JSON.Get (JSON.Get_Array (JSON.Get (Series, 2)), 2)), 2)))
            = 4.0,
            "A series holds [X, Y] pairs");
      end;

      T.Assert
        (Boolean'(JSON.Get
                    (Declaration_JSON ((ID => "test", Title => "Test", others => <>), ""),
                     "Available")),
         "A wizard with no reason not to run is available");
   end Test_Snapshot_JSON;

   procedure Test_Widget_JSON (T : in out Trendy_Test.Operation'Class) is
      State    : Run_State;
      Number   : Run_Number;
      Accepted : Boolean;
      Params   : Wizard_Parameters;
      Step     : Wizard_Step := (ID => "widgets", Title => "Widgets", others => <>);
      Widgets  : JSON.JSON_Array;

      function Has_Exactly (Widget : JSON.JSON_Value; Fields : String_Vectors.Vector) return Boolean;
      --  Return whether Widget has the fields Kind, ID, Label and Fields, and no others.

      function Has_Exactly (Widget : JSON.JSON_Value; Fields : String_Vectors.Vector) return Boolean is
         Count : Natural := 0;

         procedure Count_Field (Name : Virtual_String; Value : JSON.JSON_Value);

         procedure Count_Field (Name : Virtual_String; Value : JSON.JSON_Value) is
            pragma Unreferenced (Name, Value);
         begin
            Count := Count + 1;
         end Count_Field;
      begin
         JSON.Map_JSON_Object (Widget, Count_Field'Access);
         return
           Count = 3 + Natural (Fields.Length)
           and then JSON.Has_Field (Widget, "Kind")
           and then JSON.Has_Field (Widget, "ID")
           and then JSON.Has_Field (Widget, "Label")
           and then (for all Field of Fields => JSON.Has_Field (Widget, Field));
      end Has_Exactly;

      function Widget (Index : Positive) return JSON.JSON_Value
      is (JSON.Get (Widgets, Index));
   begin
      T.Register;
      State.Open;

      Step.Widgets.Append (Wizard_Widget'(Kind => Text_Widget, Markup => "Some **markup**.", others => <>));
      Step.Widgets.Append
        (Wizard_Widget'(Kind => Readout_Widget, Label => "Speed", Unit => "mm/s", Value => "12", others => <>));
      Step.Widgets.Append
        (Wizard_Widget'
           (Kind    => Number_Input_Widget,
            ID      => "distance",
            Label   => "Distance",
            Unit    => "mm",
            Minimum => 1.0,
            Maximum => 100.0,
            Default => 50.0));
      Step.Widgets.Append
        (Wizard_Widget'
           (Kind => Choice_Widget, ID => "side", Label => "Side", Options => ["Left", "Right"], Default_Index => 2));
      Step.Widgets.Append
        (Wizard_Widget'(Kind => Jog_Widget, ID => "jog", Label => "Jog", Unit => "mm", Steps => [0.1, 1.0]));
      Step.Widgets.Append
        (Wizard_Widget'
           (Kind    => Plot_Widget,
            ID      => "readings",
            Label   => "Readings",
            X_Label => "Position",
            X_Unit  => "mm",
            Y_Label => "Load",
            Y_Unit  => "",
            Series  => ["Free"],
            Lines   => [(Label => "Threshold", Value => 7.0)]));
      Step.Widgets.Append
        (Wizard_Widget'
           (Kind => Table_Widget, ID => "checks", Label => "", Columns => ["A", "B"], Rows => [["1", "2"]]));

      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         Params,
         Test_Run'(null record),
         Number,
         Accepted);
      State.Show_Step (Step, Wanting_Answer => True);
      Widgets := JSON.Get_Array (JSON.Get (JSON.Read (Snapshot_JSON (State.Snapshot)), "Step"), "Widgets");

      T.Assert (JSON.Length (Widgets) = 7, "Every widget is in the JSON");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (1), "Kind")) = "Text"
         and then Virtual_String'(JSON.Get (Widget (1), "Markup")) = "Some **markup**."
         and then Has_Exactly (Widget (1), ["Markup"]),
         "A text widget has its markup");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (2), "Kind")) = "Readout"
         and then Virtual_String'(JSON.Get (Widget (2), "Value")) = "12"
         and then Virtual_String'(JSON.Get (Widget (2), "Unit")) = "mm/s"
         and then Has_Exactly (Widget (2), ["Unit", "Value"]),
         "A readout has its value and unit");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (3), "Kind")) = "Number_Input"
         and then Long_Float'(JSON.Get (Widget (3), "Minimum")) = 1.0
         and then Long_Float'(JSON.Get (Widget (3), "Maximum")) = 100.0
         and then Long_Float'(JSON.Get (Widget (3), "Default")) = 50.0
         and then Has_Exactly (Widget (3), ["Unit", "Minimum", "Maximum", "Default"]),
         "A number input has its bounds and default");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (4), "Kind")) = "Choice"
         and then JSON.Length (JSON.Get_Array (Widget (4), "Options")) = 2
         and then Integer'(JSON.Get (Widget (4), "Default_Index")) = 2
         and then Has_Exactly (Widget (4), ["Options", "Default_Index"]),
         "A choice has its options and default index");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (5), "Kind")) = "Jog"
         and then JSON.Length (JSON.Get_Array (Widget (5), "Steps")) = 2
         and then Has_Exactly (Widget (5), ["Unit", "Steps"]),
         "A jog has its unit and steps");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (6), "Kind")) = "Plot"
         and then Virtual_String'(JSON.Get (Widget (6), "Label")) = "Readings"
         and then Virtual_String'(JSON.Get (Widget (6), "Y_Label")) = "Load"
         and then JSON.Length (JSON.Get_Array (Widget (6), "Series")) = 1
         and then JSON.Length (JSON.Get_Array (Widget (6), "Lines")) = 1
         and then Has_Exactly (Widget (6), ["X_Label", "X_Unit", "Y_Label", "Y_Unit", "Series", "Lines"]),
         "A plot has its title, axes, series and lines");
      T.Assert
        (Virtual_String'(JSON.Get (Widget (7), "Kind")) = "Table"
         and then JSON.Length (JSON.Get_Array (Widget (7), "Columns")) = 2
         and then JSON.Length (JSON.Get_Array (Widget (7), "Rows")) = 1
         and then Has_Exactly (Widget (7), ["Columns", "Rows"]),
         "A table has its columns and rows");
   end Test_Widget_JSON;

   procedure Test_Sessions (T : in out Trendy_Test.Operation'Class) is
      State     : Run_State;
      Number    : Run_Number;
      Accepted  : Boolean;
      Ended_Run : Boolean;
      Earlier   : Runner_Session;
      Taken     : Wizard_Run_Holders.Holder;
      Taken_Run : Run_Number;
   begin
      T.Register;

      T.Assert (State.Current_Session = 0, "There is no session at first");
      State.Begin_Run
        (0, State.Cancellation_Count, "test", "Test", String_Maps.Empty_Map, Test_Run'(null record), Number, Accepted);
      T.Assert (not Accepted and then not State.Is_Active, "No run starts without a session");

      State.Open;
      Earlier := State.Current_Session;
      T.Assert (Earlier /= 0, "Open begins a session");
      State.Begin_Run
        (Earlier,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert (Accepted, "A run starts in the open session");

      State.Close ("Stopped.", Ended_Run);
      T.Assert
        (Ended_Run
         and then State.Snapshot.Phase = Cancelled
         and then State.Snapshot.Message = "Stopped."
         and then State.Current_Session = 0,
         "Closing the session ends its run as cancelled");
      select
         State.Next_Run (Taken, Taken_Run);
         T.Assert (False, "A run ended by closing its session is not handed to a later wizard task");
      else
         null;
      end select;
      State.Close ("Stopped.", Ended_Run);
      T.Assert (not Ended_Run, "Closing again ends no run");

      State.Begin_Run
        (Earlier,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert (not Accepted and then not State.Is_Active, "A run made in a closed session is refused");

      State.Open;
      T.Assert (State.Current_Session not in 0 | Earlier, "A later session differs from the earlier one");
      State.Begin_Run
        (Earlier,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert (not Accepted and then not State.Is_Active, "A later session refuses a run made in an earlier one");
      State.Begin_Run
        (State.Current_Session,
         State.Cancellation_Count,
         "test",
         "Test",
         String_Maps.Empty_Map,
         Test_Run'(null record),
         Number,
         Accepted);
      T.Assert (Accepted, "A run made in the later session starts");
   end Test_Sessions;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Run_Lifecycle'Unrestricted_Access,
          Test_Cancel'Unrestricted_Access,
          Test_Motion'Unrestricted_Access,
          Test_Answers'Unrestricted_Access,
          Test_Snapshot_JSON'Unrestricted_Access,
          Test_Widget_JSON'Unrestricted_Access,
          Test_Sessions'Unrestricted_Access]);

end Prunt.Wizards.Test;
