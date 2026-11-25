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

with Ada.Containers.Indefinite_Holders;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Prunt.JSON;
with Prunt.Module_Types;

package Prunt.Wizards is
   --  Setup wizards: guided procedures that a module declares and the server runs, one at a time, while every web UI
   --  tab shows the current step and may answer it. A wizard is written as straight-line code that asks for answers
   --  and runs motion through a Wizard_Context. The step vocabulary here is what the web UI knows how to draw.

   Wizard_Cancelled : exception;
   --  Raised by the waits of a Wizard_Context once the run has been cancelled. A wizard lets it propagate, after any
   --  cleanup that does not wait.

   Wizard_Answer_Error : exception;
   --  Raised when an answer has no value for an input or the value has the wrong kind.

   package String_Vectors is new Ada.Containers.Vectors (Positive, Virtual_String);
   package Number_Vectors is new Ada.Containers.Vectors (Positive, Long_Float);
   package String_Maps is new Ada.Containers.Ordered_Maps (Virtual_String, Virtual_String);

   subtype Wizard_Parameters is String_Maps.Map;
   --  Parameter values of a run by parameter name, such as "Axis" => "X_AXIS".

   type Wizard_Parameter is record
      Name    : Virtual_String;
      Label   : Virtual_String;
      Options : String_Vectors.Vector;
      --  The values the parameter may take.
   end record;

   package Wizard_Parameter_Vectors is new Ada.Containers.Vectors (Positive, Wizard_Parameter);

   package Path_Vectors is new Ada.Containers.Vectors (Positive, String_Vectors.Vector, String_Vectors."=");

   type Wizard_Declaration is record
      ID           : Virtual_String;
      --  A stable identifier, unique across all modules, such as "stallguard_calibration".
      Title        : Virtual_String;
      Description  : Virtual_String;
      Parameters   : Wizard_Parameter_Vectors.Vector;
      Config_Links : Path_Vectors.Vector;
      --  Configuration fields that the wizard sets. Each is a path as the configuration page names its fields,
      --  starting with the module name. A segment "{Name}" matches any segment and gives parameter Name its value, so
      --  the page can offer to run the wizard from that field.
   end record;

   package Wizard_Declaration_Vectors is new Ada.Containers.Vectors (Positive, Wizard_Declaration);

   type Widget_Kind is
     (Text_Widget, Readout_Widget, Number_Input_Widget, Choice_Widget, Jog_Widget, Plot_Widget, Table_Widget);

   type Plot_Line is record
      Label : Virtual_String;
      Value : Long_Float;
   end record;
   --  A horizontal marker line on a plot.

   package Plot_Line_Vectors is new Ada.Containers.Vectors (Positive, Plot_Line);

   type Wizard_Widget (Kind : Widget_Kind := Text_Widget) is record
      ID    : Virtual_String;
      --  Names the value of an input in an answer and the data of a plot. A widget that has neither may leave it
      --  empty.
      Label : Virtual_String;
      --  The caption shown with the widget: what a readout or input is, or the title of a plot or table. It may be
      --  empty.

      case Kind is
         when Text_Widget =>
            Markup : Virtual_String;
            --  A paragraph of description markup.

         when Readout_Widget | Number_Input_Widget | Jog_Widget =>
            Unit : Virtual_String;
            --  The unit of the value, the number or the jog steps.

            case Kind is
               when Readout_Widget =>
                  Value : Virtual_String;

               when Number_Input_Widget =>
                  Minimum : Long_Float := 0.0;
                  Maximum : Long_Float := 0.0;
                  Default : Long_Float := 0.0;
                  --  A number that the answer carries under ID.

               when Jog_Widget =>
                  Steps : Number_Vectors.Vector;
                  --  Buttons that answer with the action ID and a signed distance under "Distance", one of Steps in
                  --  either direction.

               when others =>
                  null;
            end case;

         when Choice_Widget =>
            Options       : String_Vectors.Vector;
            Default_Index : Positive := 1;
            --  One of Options, which the answer carries under ID. Options (Default_Index) is chosen at first.

         when Plot_Widget =>
            X_Label : Virtual_String;
            X_Unit  : Virtual_String;
            Y_Label : Virtual_String;
            Y_Unit  : Virtual_String;
            Series  : String_Vectors.Vector;
            --  The names of the series that Wizard_Context.Set_Plot_Series sets under ID. The data stays with the
            --  run, so a later step can show the same plot again.
            Lines   : Plot_Line_Vectors.Vector;
            --  Horizontal marker lines.

         when Table_Widget =>
            Columns : String_Vectors.Vector;
            Rows    : Path_Vectors.Vector;
            --  Rows of text, one per column.
      end case;
   end record;
   --  One element of a step.

   package Wizard_Widget_Vectors is new Ada.Containers.Vectors (Positive, Wizard_Widget);

   type Action_Style is (Primary_Action, Secondary_Action, Danger_Action);

   type Wizard_Action is record
      ID    : Virtual_String;
      Label : Virtual_String;
      Style : Action_Style := Secondary_Action;
   end record;
   --  A button that answers the step with its ID.

   package Wizard_Action_Vectors is new Ada.Containers.Vectors (Positive, Wizard_Action);

   type Wizard_Step is record
      ID      : Virtual_String;
      --  Stable within the wizard, for translations.
      Title   : Virtual_String;
      Text    : Virtual_String;
      --  Description markup shown above the widgets.
      Widgets : Wizard_Widget_Vectors.Vector;
      Actions : Wizard_Action_Vectors.Vector;
   end record;

   package Number_Maps is new Ada.Containers.Ordered_Maps (Virtual_String, Long_Float);

   type Wizard_Answer is record
      Action  : Virtual_String;
      Numbers : Number_Maps.Map;
      Texts   : String_Maps.Map;
      --  Input values by widget ID. Booleans are the texts "true" and "false".
   end record;

   function Number_Value (Answer : Wizard_Answer; ID : Virtual_String) return Long_Float;
   --  Return the number answered for ID. Raises Wizard_Answer_Error if there is none.

   function Text_Value (Answer : Wizard_Answer; ID : Virtual_String) return Virtual_String;
   --  Return the string answered for ID. Raises Wizard_Answer_Error if there is none.

   function Parse_Answer (Action : Virtual_String; Values : JSON.JSON_Value) return Wizard_Answer;
   --  Return the answer that a web UI sent. Values must be a JSON object of numbers, strings, booleans and nulls, such
   --  as an empty number input, which give no value. Raises Wizard_Answer_Error otherwise.

   type Plot_Point is record
      X : Long_Float;
      Y : Long_Float;
   end record;

   package Plot_Point_Vectors is new Ada.Containers.Vectors (Positive, Plot_Point);

   type Wizard_Motion is interface;
   --  Motion that a wizard queues on the primary planner.

   procedure Execute (This : Wizard_Motion; Planner : Module_Types.Planner_Interface'Class) is abstract;
   --  Queue the motion on Planner, as Gcode_Dispatch would. Planner also implements the loop-move planner interface
   --  of the controller's module package. The context flushes the block afterwards and waits for its motion and its
   --  block-end handlers to finish.

   type Wizard_Context is limited interface;
   --  What a running wizard uses to talk to the web UI and to move the machine.

   function Ask (This : in out Wizard_Context; Step : Wizard_Step) return Wizard_Answer is abstract;
   --  Show Step and wait until a web UI answers it with one of its actions. Raises Wizard_Cancelled.

   procedure Show_Progress (This : in out Wizard_Context; Step : Wizard_Step) is abstract;
   --  Show Step, whose actions are ignored, while the wizard works without waiting for an answer.

   procedure Set_Plot_Series
     (This : in out Wizard_Context; Plot : Virtual_String; Series : Positive; Points : Plot_Point_Vectors.Vector)
   is abstract;
   --  Replace the data of series Series of plot Plot.

   procedure Run_Motion (This : in out Wizard_Context; Motion : Wizard_Motion'Class) is abstract;
   --  Execute Motion on the primary planner and wait until it has stopped and its block-end handlers have run. Raises
   --  Wizard_Cancelled, and propagates any exception that Execute raises.

   procedure Log (This : in out Wizard_Context; Message : Virtual_String) is abstract;
   --  Add Message to the server log.

   type Wizard_Run is abstract tagged null record;
   --  A wizard about to run, made by its module for one set of parameters.

   procedure Run (This : in out Wizard_Run; Context : in out Wizard_Context'Class) is abstract;
   --  Carry out the wizard. It runs on the wizard task, outside any module's protected action, and the run ends when
   --  it returns or raises. Wizard_Cancelled ends it as cancelled and any other exception as failed.

   package Wizard_Run_Holders is new Ada.Containers.Indefinite_Holders (Wizard_Run'Class);

   type Run_Phase is (No_Run, Starting, Waiting_For_Answer, Working, Finished, Failed, Cancelled);
   subtype Active_Run_Phase is Run_Phase range Starting .. Working;

   type Run_Number is mod 2**64;
   type Step_Number is mod 2**64;
   type Motion_Number is mod 2**64;

   type Runner_Session is mod 2**64;
   --  A period in which a wizard task takes runs, from Run_State.Open to Run_State.Close. 0 means no session.

   type Cancellation_Number is mod 2**64;
   --  The number of cancellations that Run_State.Request_Cancel has been told of.

   package Plot_Series_Vectors is new
     Ada.Containers.Vectors (Positive, Plot_Point_Vectors.Vector, Plot_Point_Vectors."=");
   package Plot_Data_Maps is new
     Ada.Containers.Ordered_Maps (Virtual_String, Plot_Series_Vectors.Vector, "=" => Plot_Series_Vectors."=");

   type Run_Snapshot is record
      Run        : Run_Number := 0;
      Wizard     : Virtual_String;
      Title      : Virtual_String;
      Parameters : Wizard_Parameters;
      Phase      : Run_Phase := No_Run;
      Step       : Wizard_Step;
      Sequence   : Step_Number := 0;
      Plots      : Plot_Data_Maps.Map;
      Message    : Virtual_String;
      --  Why a run failed.
   end record;

   function Declaration_JSON
     (Declaration : Wizard_Declaration; Unavailable_Reason : Virtual_String) return JSON.JSON_Value;
   --  Return Declaration as the web UI lists it. Unavailable_Reason is empty when the wizard can run.

   function Snapshot_JSON (Snapshot : Run_Snapshot) return Virtual_String;
   --  Return Snapshot as the JSON that the web UI draws.

   type Answer_Result is (Answer_Accepted, Answer_Stale, Answer_Not_Wanted, Answer_Unknown_Action);
   --  Answer_Stale is for an answer to another run or an earlier step, Answer_Not_Wanted for a step that is not
   --  waiting or was answered already, and Answer_Unknown_Action for an action that the step does not offer.

   protected type Run_State is
      procedure Open;
      --  Begin a new session, as a wizard task does when it starts taking runs. There is no session at first.

      procedure Close (Message : Virtual_String; Ended_Run : out Boolean);
      --  End the session, as a wizard task does when it stops taking runs. The active run, if any, ends as cancelled
      --  with Message, and Ended_Run is then True. Begin_Run starts no run until the next Open.

      function Current_Session return Runner_Session;
      --  Return the open session, or 0 if there is none.

      function Cancellation_Count return Cancellation_Number;
      --  Return the number of cancellations that Request_Cancel has been told of.

      procedure Begin_Run
        (Session       : Runner_Session;
         Cancellations : Cancellation_Number;
         Wizard        : Virtual_String;
         Title         : Virtual_String;
         Parameters    : Wizard_Parameters;
         Run           : Wizard_Run'Class;
         Number        : out Run_Number;
         Accepted      : out Boolean);
      --  Start a run of Run unless one is active, session Session, which Current_Session returned before Run was
      --  made, has ended, or Request_Cancel has been called since Cancellation_Count returned Cancellations. A run is
      --  so only started while a wizard task will take it, and only when Run was made from modules of the controller
      --  run that this task serves. A caller that reads Cancellations before checking that no cancellation is in
      --  progress so never starts a run after an overlapping cancellation has found no run to cancel. The previous
      --  run's results are discarded.

      entry Next_Run (Run : out Wizard_Run_Holders.Holder; Number : out Run_Number);
      --  Wait for a run that Begin_Run started and hand it to the wizard task.

      procedure Show_Step (Step : Wizard_Step; Wanting_Answer : Boolean);
      --  Show Step, waiting for an answer when Wanting_Answer.

      entry Wait_For_Answer (Answer : out Wizard_Answer; Was_Cancelled : out Boolean);
      --  Wait for the answer to the step that Show_Step last showed, or for cancellation.

      procedure Submit_Answer
        (Run : Run_Number; Sequence : Step_Number; Answer : Wizard_Answer; Result : out Answer_Result);
      --  Answer step Sequence of run Run. Only the first answer to a waiting step is accepted.

      procedure Begin_Motion (Number : out Motion_Number);
      --  Mark the run as working on motion Number, which Motion_Done ends.

      procedure Motion_Done (Number : Motion_Number);
      --  Record that motion Number has finished. Called from block-end handlers, so it never waits.

      entry Wait_For_Motion (Was_Cancelled : out Boolean);
      --  Wait for the motion that Begin_Motion began to finish, or for cancellation.

      procedure Set_Plot_Series (Plot : Virtual_String; Series : Positive; Points : Plot_Point_Vectors.Vector);
      --  Replace the data of series Series of plot Plot.

      procedure Request_Cancel (Run_Was_Active : out Boolean);
      --  Cancel the active run, if any, and count the cancellation, so that Begin_Run refuses a run that it missed.

      function Is_Cancelled return Boolean;
      --  Return whether the active run has been cancelled.

      procedure End_Run (Phase : Run_Phase; Message : Virtual_String := "")
      with Pre => Phase in Finished | Failed | Cancelled;
      --  End the active run.

      procedure Dismiss (Run : Run_Number; Accepted : out Boolean);
      --  Forget a run that has ended.

      function Is_Active return Boolean;
      --  Return whether a run has started and not ended.

      function Snapshot return Run_Snapshot;
      --  Return the state of the active or last run.
   private
      Current          : Run_Snapshot;
      Pending          : Wizard_Run_Holders.Holder;
      Next_Number      : Run_Number := 0;
      Answer_Ready     : Boolean := False;
      Ready_Answer     : Wizard_Answer;
      Cancel_Requested : Boolean := False;
      Wanted_Motion    : Motion_Number := 0;
      Finished_Motion  : Motion_Number := 0;
      Motion_Count     : Motion_Number := 0;
      Session_Count    : Runner_Session := 0;
      Session_Open     : Boolean := False;
      --  The last session that Open began, and whether it is still open.
      Cancel_Count     : Cancellation_Number := 0;
   end Run_State;

end Prunt.Wizards;
