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

pragma Extensions_Allowed (On);

with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;
with Ada.Directories;
with Ada.Exceptions;                                    use Ada.Exceptions;
with Ada.Real_Time;
with Ada.Streams;                                       use Ada.Streams;
with Ada.Streams.Stream_IO;                             use Ada.Streams.Stream_IO;
with Ada.Strings.Bounded;
with Ada.Strings.Unbounded;
with Ada.Task_Termination;
with GNAT.OS_Lib;
with GNAT.Sockets;                                      use GNAT.Sockets;
with GNAT.Sockets.Connection_State_Machine.HTTP_Server; use GNAT.Sockets.Connection_State_Machine.HTTP_Server;
with GNAT.Sockets.Server;                               use GNAT.Sockets.Server;
with Prunt.Config;
with Prunt.Exception_Occurrence_Holders;
with Prunt.Gcode_Queues;
with Prunt.Logger;
with Prunt.Machine_Control;
with Prunt.Update_Checker;
with Prunt.WebSocket_Broadcasts;

generic
   with
     procedure Apply_Config_Patch
       (Value    : Virtual_String;
        Result   : out Virtual_String;
        Revision : out Virtual_String;
        Errors   : out Config.Config_Error_Vectors.Vector;
        Conflict : out Boolean);
   with package My_Logger is new Prunt.Logger (<>);
   with package My_Update_Checker is new Prunt.Update_Checker (<>);
   with
     procedure Submit_Gcode_Command
       (Command : Virtual_String; Succeeded : out Boolean; Command_ID : out Gcode_Command_ID);
   with procedure Submit_Gcode_File (Path : Virtual_String; Result : out Gcode_Queues.File_Submission_Result);
   with function Parse_Machine_Control (Action : String; Request_Body : String) return Machine_Control.Parse_Result;
   with
     procedure Submit_Machine_Control
       (Request    : Machine_Control.Request;
        Result     : out Machine_Control.Submission_Result;
        Command_ID : out Gcode_Command_ID;
        Message    : out Virtual_String);
   with procedure Submit_Print_Time_Estimate (Path : Virtual_String; Result : out Gcode_Queues.File_Submission_Result);
   with procedure Forget_Replaced_File (Path : Virtual_String);
   --  Called once an upload has been moved to Path, replacing any file there.
   with procedure Pause_Stepgen;
   with procedure Resume_Stepgen;
   with procedure Cancel_Gcode (Succeeded : out Boolean);
   with procedure Emergency_Stop (Accepted : out Boolean; Failure : out Virtual_String);
   --  Stop the machine at once, also during homing, and return without waiting for the run to end. Accepted is False
   --  only before the controller has started. Failure is empty when the hardware confirmed the stop, and otherwise
   --  tells the user what was done instead.
   with procedure Reload_Server;
   with
     function Get_Extra_HTTP_Content (Name : Virtual_String) return access constant Ada.Streams.Stream_Element_Array;
   with procedure Release_Extra_HTTP_Content (Content : not null access constant Ada.Streams.Stream_Element_Array);
   Exception_Occurrence_Holder : in out Exception_Occurrence_Holders.Exception_Occurrence_Holder_Type;
   with function Get_Config_Schema_String return Virtual_String;
   --  The configuration schema, which may change once, when the controller adds the board-specific documentation.
   Status_Schema_String : Virtual_String;
   Gcode_JSON_String : Virtual_String;
   with function Get_Status_Values_String return Virtual_String;
   with function Get_Config_Save_Count return Config.Save_Counter;
   with function Get_Smart_Plug return Virtual_String;
   with
     procedure Switch_Smart_Plug
       (Enabled : Boolean; Accepted : out Boolean; Request : out Natural; Held : out Boolean);
   --  Request is the number of the accepted request, which Accepted_Requests in the smart plug status counts up to.
   --  Held is True if the request only becomes one later, and Request is then the number that Served_Power_Offs
   --  counts up to instead.
   with function Get_Busy_Reason return Virtual_String;
   --  Return why G-code is refused for now, such as a running setup wizard, or an empty string.
   with function Get_Wizard_List return Virtual_String;
   with function Get_Wizard_List_Revision return Natural;
   --  A number that changes whenever the wizard list may have changed, sent in every status message.
   with function Get_Wizard_State return Virtual_String;
   with
     procedure Handle_Wizard_Request
       (Action : String; Request : Virtual_String; Status : out Positive; Response : out Virtual_String);
   --  Handle POST wizard/Action with body Request. Status is the HTTP status. Response is JSON for status 200 and
   --  text otherwise. Action "cancel" calls Cancel_Gcode when Request names the running setup wizard, and so is only
   --  called from Canceller.
   Port : GNAT.Sockets.Port_Type;
package Prunt.Web_Server is

   procedure Wait_For_User_To_Allow_Update;
   --  Mark a firmware update as awaiting approval and block until the web client allows it. Each call waits for its
   --  own approval, as an approval given for an earlier update does not cover this one. The web client then shows the
   --  update as running until Notify_Startup_Done or Notify_Update_Finished. A call while startup is done shows the
   --  prompt too, as the hardware may need an update when it restarts.

   procedure Notify_Startup_Done;
   --  Publish that controller startup has completed so the web UI can leave its startup state. An update approved
   --  before this has finished.

   procedure Notify_Update_Finished;
   --  Publish that an update approved before this has finished, as the controller does once Start_Hardware has
   --  returned or raised.

   procedure Task_Termination_Set_Specific_Handler (Handler : Ada.Task_Termination.Termination_Handler);
   --  Install Handler as the termination handler for the package's server task.

   procedure Reset;
   --  Restart the server uptime counter, so that open pages reload. Startup stays done once Notify_Startup_Done has
   --  been called, as the controller only starts up once: a reload runs the controller again without leaving Run.

   procedure Publish_Gcode_Command_Update
     (Command_ID : Gcode_Command_ID; Kind : Gcode_Command_Update_Kind; Message : Virtual_String := "");
   --  Immediately broadcast an interactive command update.

   procedure Publish_Wizard_Update (State : Virtual_String);
   --  Immediately broadcast the state of the setup wizard run, as Get_Wizard_State returns it. It only queues the
   --  message, with a protected procedure call, so it can be called from any task and from a protected action, which
   --  the controller uses to keep successive states in order.

private

   function Trim (S : String) return String;
   --  Return S without leading or trailing whitespace.

   function Ends_With (Source, Pattern : String) return Boolean;
   --  Return True when Pattern is a suffix of Source.

   function Starts_With (Source, Pattern : String) return Boolean;
   --  Return True when Pattern is a prefix of Source.

   function Is_UTF_8 (Item : String) return Boolean;
   --  Return True when Item is well-formed UTF-8, so that VSS can convert it to a Virtual_String.

   function Patch_Config_Values (Patch : String; Conflict : out Boolean) return Virtual_String;
   --  Apply a JSON configuration patch and return the resulting values, their revision, and any validation errors as
   --  JSON. Conflict is True when the patch named a base revision that is no longer stored, so nothing was applied.

   type Firmware_Update_State is (No_Update, Awaiting_Approval, Approved, Running);
   --  Approved lasts from the approval until Wait_For_Update_Allowed takes it, which happens before the protected
   --  action that approved the update ends, as the waiting call is then queued on an open barrier.

   protected Startup_Manager is
      procedure Set_Update_Required;
      --  Start waiting for approval of a new update. An approval given for an earlier one does not carry over.

      entry Wait_For_Update_Allowed;
      --  Wait until the update that Set_Update_Required started is approved, then count it as running.

      procedure Set_Update_Allowed (Succeeded : out Boolean);
      --  Approve the update awaiting approval. Succeeded is False when none is.

      procedure Set_Update_Finished;
      --  Count a running update as finished. An update still awaiting approval stays so.

      procedure Set_Startup_Done;
      --  Count startup as done, and a running update as finished.

      function Get_Startup_State return String;
      --  The startup state for the web client: Update_Required while an update awaits approval, Update_Running
      --  while one is approved and not finished, and otherwise Done once startup is done and Waiting before that.
   private
      Update       : Firmware_Update_State := No_Update;
      Startup_Done : Boolean := False;
   end Startup_Manager;

   Buffer_Size      : constant := 5_000;
   Post_Buffer_Size : constant := 100_000;

   package Post_Bodies is new Ada.Strings.Bounded.Generic_Bounded_Length (Post_Buffer_Size);

   type Post_Body_Destination is new Content_Destination with record
      Content : Post_Bodies.Bounded_String := Post_Bodies.Null_Bounded_String;
      Failed  : Boolean := False;
   end record;

   overriding
   procedure Commit (Destination : in out Post_Body_Destination);
   --  Complete a buffered POST body after all chunks have already been accumulated by Put.

   overriding
   procedure Put (Destination : in out Post_Body_Destination; Data : String);
   --  Append one received request-body chunk to Destination's bounded buffer.

   type Virtual_String_Source is new Content_Source with record
      Content    : Virtual_String;
      Next_Start : Positive := Positive'Last;
      --  Next_Start needs to be set manually when we use it, but we can't use a raise expression here as we need to
      --  default initialise this when it's not used, so instead we use a large value where it will be obvious that we
      --  forgot to set it.
   end record;

   overriding
   function Get (Source : access Virtual_String_Source) return String;
   --  Return the next bounded UTF-8 chunk of Source.Content and advance its cursor.

   type Array_Stream_Type is new Root_Stream_Type with record
      Content  : access constant Ada.Streams.Stream_Element_Array;
      Position : Stream_Element_Offset;
      Done     : Boolean;
   end record;

   overriding
   procedure Read
     (Stream : in out Array_Stream_Type; Item : out Stream_Element_Array; Last : out Stream_Element_Offset);
   --  Copy the next bytes from Stream.Content into Item and report an empty read after the content is exhausted.

   overriding
   procedure Write (Stream : in out Array_Stream_Type; Item : Stream_Element_Array);
   --  Reject writes because Array_Stream_Type is a read-only view of embedded content.

   type Prunt_HTTP_Factory
     (Request_Length  : Positive;
      Input_Size      : Buffer_Length;
      Output_Size     : Buffer_Length;
      Max_Connections : Positive)
   is new Connections_Factory with null record;

   type Prunt_Client;

   type Prunt_Client_Access is access Prunt_Client;

   function "<" (Left, Right : Prunt_Client_Access) return Boolean;
   --  Order distinct client pointers by address, with null before every non-null client.

   type Put_Fail_Reason_Kind is
     (No_Failure_Kind,
      Uploads_Not_Dir_Kind,
      File_Not_Regular_Kind,
      File_Name_Malformed_Kind,
      File_Name_Not_UTF_8_Kind,
      Wrong_Directory_Kind,
      Wrong_Request_Target_Kind,
      Multipart_Body_Kind,
      Too_Many_Uploads_Kind,
      Unhandled_Exception_Kind);

   Incomplete_Uploads_Directory : constant String := "uploads/.incomplete";
   --  Uploads are written here until their whole body has arrived and been written to storage. Files inside it can
   --  not be named by any request, and the uploads listing only shows regular files, so an incomplete upload can never
   --  be listed, fetched or run.

   type Upload_Finish_ID is mod 2**64;
   --  Names an upload handed to Upload_Finisher.

   No_Upload_Finish : constant Upload_Finish_ID := 0;

   Max_Unfinished_Uploads : constant := 16;
   --  How many uploads may be received or waiting for Upload_Finisher at once. Each holds an open descriptor and a
   --  temporary file until Upload_Finisher has finished it, also after its client has disconnected, so without a bound
   --  clients that drop their connections while storage is slow could pile up uploads until the controller can not
   --  open a file or accept a connection. A PUT beyond the bound is refused before its body is written anywhere.

   type Directory_Content_Step is (Starting, First_Entry, Continuing_Entries, Finished);

   type Directory_Content is new Content_Source with record
      Step   : Directory_Content_Step := Starting;
      Search : Ada.Directories.Search_Type;
   end record;

   overriding
   function Get (Source : access Directory_Content) return String;
   --  Emit the next chunk of a JSON array containing upload-directory entry names. Names that are not valid UTF-8 are
   --  left out, so the array is always complete.

   overriding
   procedure Finalize (Source : in out Directory_Content);
   --  Finalize the inherited content-source state after directory streaming completes or is abandoned.

   type Extra_Client_Content is record
      Self_Access               : Prunt_Client_Access := null;
      --  Embedded file GET requests:
      Array_Stream              : aliased Array_Stream_Type;
      --  Content from Get_Extra_HTTP_Content that Array_Stream may still read, held until Release_Extra_Content:
      Extra_Content             : access constant Ada.Streams.Stream_Element_Array := null;
      --  Virtual_String GET requests:
      Big_String_Content        : aliased Virtual_String_Source;
      --  POST requests:
      Post_Content              : aliased Post_Body_Destination;
      --  File GET and PUT requests:
      File                      : File_Type;
      --  File PUT requests:
      Put_Fail_Reason           : Put_Fail_Reason_Kind := No_Failure_Kind;
      Upload_Temporary_Path     : Ada.Strings.Unbounded.Unbounded_String;
      --  The file in Incomplete_Uploads_Directory that File is writing the request body to, or empty when no upload
      --  is in progress. It replaces Upload_Destination_Path only once the whole body has been received.
      Upload_Destination_Path   : Ada.Strings.Unbounded.Unbounded_String;
      Upload_Slot_Reserved      : Boolean := False;
      --  Whether this client holds one of the Max_Unfinished_Uploads slots of Upload_Finishes for the upload it is
      --  receiving. Body_Received hands the slot to the upload's job, and Discard_Incomplete_Upload gives it back.
      Upload_Finish             : Upload_Finish_ID := No_Upload_Finish;
      --  The received upload that Upload_Finisher is writing to storage and moving into place, which the reply to this
      --  request waits for, or No_Upload_Finish.
      --  POST /cancel and POST wizard/cancel requests:
      Cancellation_Queued       : Boolean := False;
      --  Whether this request has handed its cancellation to Canceller, whose result the reply waits for.
      --  GET /uploads requests:
      Uploads_Directory_Content : aliased Directory_Content;
   end record;

   procedure Write (Stream : access Root_Stream_Type'Class; Item : Extra_Client_Content);
   for Extra_Client_Content'Write use Write;

   type WebSocket_Message_Index_Type is mod 2**32;

   type Prunt_Client
     (Listener       : access Connections_Server'Class;
      Request_Length : Positive;
      Input_Size     : Buffer_Length;
      Output_Size    : Buffer_Length)
   is
     new HTTP_Client
          (Listener => Listener,
           Request_Length => Request_Length,
           Input_Size => Input_Size,
           Output_Size => Output_Size)
   with record
      Content                 : Extra_Client_Content;
      WebSocket_Speed_Divisor : WebSocket_Message_Index_Type := 20;
      WebSocket_Send_Failed   : Boolean := False;
      --  Set by the server task when a send to this WebSocket fails, or when it closes the WebSocket for missing a
      --  broadcast. It sends nothing more to it, so that the failure is logged once while the socket server closes the
      --  connection.
   end record;

   function Checked_Self_Access (Client : in out Prunt_Client) return Prunt_Client_Access;
   --  Return an access value designating Client, raising Constraint_Error if Client is a copy of the record that the
   --  factory allocated.

   function Server_Start_Time_JSON (Start_Time : Ada.Real_Time.Time) return String;
   --  Return the WebSocket message that tells a browser when the server started.

   function Broadcast_Message (Next : WebSocket_Broadcasts.Item; Start_Time : Ada.Real_Time.Time) return String;
   --  Return the WebSocket message for Next, taken from the broadcast queue, with Start_Time as the server start time.

   package WebSocket_Receiver_Sets is new Ada.Containers.Ordered_Sets (Prunt_Client_Access);

   Dispensable_Broadcast_Size_Limit : constant := 2**20;
   Broadcast_Size_Limit             : constant := 4 * 2**20;
   --  The limits of the broadcast queue (see Prunt.WebSocket_Broadcasts). The server task normally sends each message
   --  as it is queued, so the queue only fills when messages come faster than it can send them to every receiver,
   --  such as from a G-code file that logs on every line while planning takes most of the processor. A message waits
   --  behind everything queued before it, so the lower limit also bounds how long log messages can hold back the end
   --  of a command.

   type WebSocket_Job_Kind is (Send_To_All, Greet, Close_Lagging);

   type WebSocket_Job is record
      Kind    : WebSocket_Job_Kind := Send_To_All;
      Client  : Prunt_Client_Access;
      --  The receiver to greet or close, or null for Send_To_All.
      Message : Ada.Strings.Unbounded.Unbounded_String;
      --  The message to send to every receiver or to Client, or empty for Close_Lagging.
   end record;

   protected WebSocket_Receivers is
      --  The server task sends to WebSocket receivers from outside the socket server's worker task, so a send can wait
      --  until the worker has written what it queued for that client. The worker must therefore never wait for the
      --  server task: everything here except Remove returns at once, and Remove only waits while the server task is
      --  sending to the client being removed, a send that ends promptly because the socket server disables the client
      --  before removing it.
      --
      --  Broadcasts are queued in the bounded queue of Prunt.WebSocket_Broadcasts, which drops log messages and
      --  command output when they come faster than the server task sends them. When even what it can not drop does
      --  not fit, every receiver is closed and the queue emptied, as each would otherwise stay connected after missing
      --  a message, which html/src/ws.ts relies on never happening.

      procedure Register (Client : Prunt_Client_Access);
      --  Add Client to the receivers and queue its greeting with the server start time.

      entry Remove (Client : Prunt_Client_Access);
      --  Remove Client from the receivers and return once the server task is not sending to it. Client may never have
      --  been registered, as the socket server also finalizes a client whose upgrade failed before
      --  WebSocket_Initialize, such as one whose echoed Sec-WebSocket-Protocol header overran the output buffer.

      procedure Broadcast (Message : String);
      --  Queue Message, which must not be empty and can not be dropped, for every receiver, or drop it when there are
      --  none.

      procedure Broadcast_Log (Message : String);
      --  As Broadcast, for the log message Message, which may be dropped.

      procedure Broadcast_Output (Command_ID : Gcode_Command_ID; Message : String);
      --  As Broadcast, for Message, an output update of command Command_ID, which may be dropped.

      procedure Broadcast_Wizard_State (Message : String);
      --  As Broadcast, for Message, a wizard state, which replaces the one still queued, if any.

      procedure Reset_Server_Start_Time;
      --  Restart the server uptime counter and queue the new start time for every receiver.

      entry Next_Job (Job : out WebSocket_Job);
      --  Wait for a receiver to close, a greeting or a broadcast, in that order. A receiver to greet or close counts
      --  as being sent to until End_Send is called.

      procedure Next_Receiver (Client : in out Prunt_Client_Access);
      --  Replace Client, which is null to start, by the receiver after it in address order, or by null after the last
      --  receiver, and record the result as the client being sent to.

      procedure End_Send;
      --  Record that the server task is not sending to any client.

      procedure Stop;
      --  Drop every receiver and queued message and ignore later registrations, for when the server task stops.
   private
      entry Wait_For_Send_End;

      procedure Handle_Overflow (Overflowed : Boolean);
      --  If Overflowed, empty the queue and move every receiver to Lagging, for the server task to close.

      Receivers         : WebSocket_Receiver_Sets.Set;
      Ungreeted         : WebSocket_Receiver_Sets.Set;
      Lagging           : WebSocket_Receiver_Sets.Set;
      --  Former receivers that missed a broadcast when the queue overflowed and are still to be closed.
      Broadcasts        :
        WebSocket_Broadcasts.Queue
          (Dispensable_Size_Limit => Dispensable_Broadcast_Size_Limit, Size_Limit => Broadcast_Size_Limit);
      --  A start time is read when it is taken from the queue, so that one queued before a later reset can not reach a
      --  receiver after the newer start time, such as one greeted in between.
      Sending_To        : Prunt_Client_Access := null;
      Removing          : Prunt_Client_Access := null;
      Stopped           : Boolean := False;
      Server_Start_Time : Ada.Real_Time.Time := Ada.Real_Time.Clock;
      --  Used by client to force a reload if the server has been restarted.
   end WebSocket_Receivers;

   type Upload_Finish_Job is record
      ID               : Upload_Finish_ID;
      Descriptor       : GNAT.OS_Lib.File_Descriptor;
      --  A duplicate of the descriptor that wrote the upload, so that syncing it reports any error in those writes.
      Temporary_Path   : Ada.Strings.Unbounded.Unbounded_String;
      Destination_Path : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   type Upload_Finish_Result is record
      Client : Prunt_Client_Access;
      --  The client waiting for the job, or null once it has stopped waiting.
      Done   : Boolean := False;
      Error  : Ada.Strings.Unbounded.Unbounded_String;
      --  Why the upload failed, or empty when it is in place and written to storage.
   end record;

   package Upload_Finish_Job_Lists is new Ada.Containers.Doubly_Linked_Lists (Upload_Finish_Job);

   package Upload_Finish_Result_Maps is new Ada.Containers.Ordered_Maps (Upload_Finish_ID, Upload_Finish_Result);

   protected Upload_Finishes is
      --  The socket server's worker task hands each received upload to Upload_Finisher here, as syncing a large file
      --  to storage can take long enough to stall every connection. Like WebSocket_Receivers, the worker must never
      --  wait for Upload_Finisher: everything here except Stop_Waiting returns at once, and Stop_Waiting only waits
      --  while Upload_Finisher is waking the client that stops waiting, which takes no longer than a WebSocket send.

      procedure Reserve (Reserved : out Boolean);
      --  Take one of the Max_Unfinished_Uploads slots for an upload whose body is about to be received, or set
      --  Reserved to False when all of them are taken. A taken slot is given back by Release if the upload is
      --  discarded, or else goes with the upload to Submit and is given back once Complete records its result.

      procedure Release;
      --  Give back a slot that Reserve took for an upload that will not be submitted.

      procedure Submit
        (Client           : Prunt_Client_Access;
         Descriptor       : GNAT.OS_Lib.File_Descriptor;
         Temporary_Path   : String;
         Destination_Path : String;
         ID               : out Upload_Finish_ID);
      --  Queue syncing Descriptor, which now belongs to Upload_Finisher, and then moving Temporary_Path to
      --  Destination_Path, taking over the slot that Reserve took for the upload. Client is woken once the result can
      --  be taken.

      entry Next (Job : out Upload_Finish_Job);
      --  Wait for the next queued job, oldest first.

      procedure Complete (ID : Upload_Finish_ID; Error : String; Wake : out Prunt_Client_Access);
      --  Record the result of job ID, with an empty Error on success, give back its slot, and return the client to
      --  wake, or null when no client is waiting. A returned client counts as being woken until End_Wake is called.

      procedure End_Wake;
      --  Record that Upload_Finisher is not waking any client.

      procedure Take_Result
        (ID : Upload_Finish_ID; Done : out Boolean; Error : out Ada.Strings.Unbounded.Unbounded_String);
      --  Set Done when job ID has finished, and if so return and forget its result.

      entry Stop_Waiting (ID : Upload_Finish_ID; Client : Prunt_Client_Access);
      --  Forget the result of job ID, which still runs if it has not finished, and return once Upload_Finisher is not
      --  waking Client. ID may be No_Upload_Finish, so that a client can be released after taking its result.
   private
      entry Wait_For_Wake_End;

      Jobs      : Upload_Finish_Job_Lists.List;
      Results   : Upload_Finish_Result_Maps.Map;
      Last_ID   : Upload_Finish_ID := No_Upload_Finish;
      Waking    : Prunt_Client_Access := null;
      Releasing : Prunt_Client_Access := null;
      Taken     : Natural range 0 .. Max_Unfinished_Uploads := 0;
      --  The slots held by uploads being received and by jobs that have not completed.
   end Upload_Finishes;

   task Upload_Finisher;
   --  Sync each upload handed to Upload_Finishes to storage, move it into place and sync the uploads directory, then
   --  wake the client waiting to reply.

   function Sync_Directory (Directory : String) return String;
   --  Write the entries of Directory to storage and return why that failed, or an empty string on success.

   function Finish_Upload (Job : Upload_Finish_Job) return String;
   --  Do the work of Upload_Finisher for Job and return why it failed, or an empty string on success. Closes
   --  Job.Descriptor. On failure before the upload is moved into place its temporary file is deleted and the
   --  destination is left as it was. Never raises.

   type Cancellation_Kind is (Gcode_Cancellation, Wizard_Cancellation);
   --  Whether a call is for POST /cancel, which calls Cancel_Gcode, or for POST wizard/cancel, which calls
   --  Handle_Wizard_Request so that the run is checked against the one the request names just before it is
   --  cancelled.

   type Cancellation_Job is record
      Kind           : Cancellation_Kind := Gcode_Cancellation;
      Wizard_Request : Ada.Strings.Unbounded.Unbounded_String;
      --  The UTF-8 body of a POST wizard/cancel request, naming the run to cancel.
   end record;

   type Cancellation_Result is record
      Succeeded       : Boolean := False;
      --  What Cancel_Gcode returned, for a G-code cancellation.
      Wizard_Status   : Positive := 500;
      Wizard_Response : Ada.Strings.Unbounded.Unbounded_String;
      --  The HTTP status and UTF-8 response that Handle_Wizard_Request returned, for a wizard cancellation.
      Error           : Ada.Strings.Unbounded.Unbounded_String;
      --  The information of the exception that the call raised, as UTF-8 with each ill-formed sequence replaced by
      --  U+FFFD, or empty when it returned. Canceller puts a fixed message here instead when recording the
      --  information fails.
   end record;

   type Cancellation_State is (No_Cancellation, Cancellation_Waiting, Cancellation_Running, Cancellation_Finished);

   protected Cancellations is
      --  The socket server's worker task hands each POST /cancel and POST wizard/cancel to Canceller here. Both call
      --  Cancel_Gcode, which only returns once the machine has stopped and the hardware has executed everything
      --  queued for it, which can take seconds, or longer while a homing move waits for its switch, and on the worker
      --  every other request would wait for it, the emergency stop's too. As for Upload_Finishes, the worker must
      --  never wait for Canceller: everything here except Stop_Waiting returns at once, and Stop_Waiting only waits
      --  while Canceller is waking the client that stops waiting.

      procedure Submit (Client : Prunt_Client_Access; Job : Cancellation_Job; Queued : out Boolean);
      --  Queue the call that Job describes for Client, which is woken once the result can be taken. Queued is False,
      --  and nothing is queued, while the call for another request has not finished or its result has not been taken.

      entry Next (Job : out Cancellation_Job);
      --  Wait for a queued call, mark it as running and return it.

      procedure Complete (Result : Cancellation_Result; Wake : out Prunt_Client_Access);
      --  Record the result of the running call and return the client to wake, or null when it has stopped waiting. A
      --  returned client counts as being woken until End_Wake is called.

      procedure End_Wake;
      --  Record that Canceller is not waking any client.

      procedure Take_Result (Client : Prunt_Client_Access; Done : out Boolean; Result : out Cancellation_Result);
      --  Set Done when the call that Client queued has finished, and if so return its result and forget it.

      entry Stop_Waiting (Client : Prunt_Client_Access);
      --  Forget that Client waits for the call it queued, which still runs if it has not finished, and return once
      --  Canceller is not waking Client. Client need not have queued anything.
   private
      entry Wait_For_Wake_End;

      State     : Cancellation_State := No_Cancellation;
      Waiter    : Prunt_Client_Access := null;
      --  The client that the queued, running or finished call is for, or null once it has stopped waiting.
      Job       : Cancellation_Job;
      --  The queued call, kept until Next returns it.
      Result    : Cancellation_Result;
      Waking    : Prunt_Client_Access := null;
      Releasing : Prunt_Client_Access := null;
   end Cancellations;

   task Canceller;
   --  Run each call queued in Cancellations, then wake the client waiting to reply.

   task Server;

   overriding
   procedure Reply_HTML
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True);
   --  Identical to overridden procedure aside from sending the Content-Length header when Get = False. This procedure
   --  does whereas the original does not.

   overriding
   procedure Reply_Text
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True);
   --  Identical to overridden procedure aside from sending the Content-Length header when Get = False. This procedure
   --  does whereas the original does not.

   procedure Reply_JSON
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True);
   --  Send a non-cacheable JSON response from a String, omitting its body when Get is False.

   procedure Reply_JSON
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : Virtual_String; Get : Boolean := True);
   --  Stream a non-cacheable JSON response from a Virtual_String, omitting its body when Get is False.

   function Prepare_Uploads_Directory return Boolean;
   --  Create the uploads directory and Incomplete_Uploads_Directory if they do not exist and delete the incomplete
   --  uploads left in the latter by an earlier run, which are the regular files named by a decimal number. Returns
   --  False after recording a fatal error if this fails. The Server task calls this before it starts its socket
   --  server, so no upload can be in progress yet.

   procedure Delete_Incomplete_Upload (Temporary_Path : String);
   --  Delete Temporary_Path if it is not empty and exists. Never raises; a file that can not be deleted is logged and
   --  left for the next Prepare_Uploads_Directory.

   procedure Stop_Waiting_For_Upload (Client : in out Prunt_Client);
   --  Stop waiting for the upload that Upload_Finisher is finishing for Client, if any, and return once
   --  Upload_Finisher is not waking Client.

   procedure Discard_Incomplete_Upload (Client : in out Prunt_Client);
   --  Close Client.Content.File if it is open, delete the incomplete upload it was writing, if any, leaving the
   --  upload's destination as it was, and give back the upload's slot. Never raises; a file that can not be deleted
   --  is logged and left for the next Prepare_Uploads_Directory.

   overriding
   procedure Body_Received (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class);
   --  Close the upload file after its whole request body has been received and hand it to Upload_Finisher, which
   --  syncs it to storage and atomically replaces the upload's destination with it. On failure the destination is
   --  left as it was and the failure is recorded on Client.

   overriding
   procedure Body_Error
     (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class; Error : Exception_Occurrence);
   --  Discard the incomplete upload whose file could not be written and record the exception so that the PUT receives
   --  an error response once the rest of its body has been read.

   procedure Release_Extra_Content (Client : in out Prunt_Client);
   --  Pass any content Client still holds from Get_Extra_HTTP_Content to Release_Extra_HTTP_Content, first clearing
   --  Client.Content.Array_Stream if it designates that content so that the stream can never read it afterwards.
   --  Never raises; an exception from Release_Extra_HTTP_Content is logged.

   overriding
   procedure Body_Sent (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class; Get : Boolean);
   --  Close any file and release any extra content used to stream a completed response body.

   overriding
   procedure Body_Error
     (Client : in out Prunt_Client; Content : in out Content_Destination'Class; Error : Exception_Occurrence);
   --  Save a body-transfer exception and mark both POST and PUT handling so the request receives an error response.

   overriding
   procedure Do_Get (Client : in out Prunt_Client);
   --  Dispatch a GET request and include the selected response body.

   overriding
   procedure Do_Head (Client : in out Prunt_Client);
   --  Dispatch a HEAD request using GET routing while suppressing the response body.

   procedure Forget_Request_Body (Client : in out Prunt_Client);
   --  Clear what Do_Body, Body_Error and Body_Received recorded about the body of the request that Client has just
   --  replied to. The HTTP server goes on to parse a request pipelined behind it on the same connection, even after a
   --  Connection: close reply, and only calls Do_Body for a request with a body, so without this the next request
   --  would see this one's body before its own, or be refused with this one's failure.

   procedure Reply_To_Post (Client : in out Prunt_Client);
   --  Dispatch controller actions and configuration or G-code submissions carried by a POST request, or raise
   --  Content_Not_Ready so that the HTTP server calls Do_Post again while the reply waits for Canceller.

   overriding
   procedure Do_Post (Client : in out Prunt_Client);
   --  Reply to a POST request with Reply_To_Post, then forget its body.

   function Check_Upload_Request (Client : Prunt_Client) return Put_Fail_Reason_Kind;
   --  Return why the current PUT request of Client can not replace an upload, or No_Failure_Kind if it can.

   procedure Reply_To_Put (Client : in out Prunt_Client);
   --  Reply to an upload PUT according to the validation or transfer result recorded while receiving its body, or to
   --  Check_Upload_Request for a PUT without a body, or raise Content_Not_Ready so that the HTTP server calls Do_Put
   --  again while Upload_Finisher is still finishing it.

   overriding
   procedure Do_Put (Client : in out Prunt_Client);
   --  Reply to an upload PUT with Reply_To_Put, then forget its body.

   overriding
   procedure Do_Body (Client : in out Prunt_Client);
   --  Select and initialize the body destination for POST buffering or a validated upload PUT. An upload PUT only
   --  receives its body if it can take a slot from Upload_Finishes, and is otherwise refused.

   overriding
   procedure Finalize (Client : in out Prunt_Client);
   --  Release open files, buffered content, extra content, directory searches, and inherited HTTP client state, and
   --  stop waiting for any upload that Upload_Finisher is finishing, which still goes into place.

   overriding
   procedure Connected (Client : in out Prunt_Client);
   --  Configure TCP keepalive on a new client socket before running the inherited connection hook.

   overriding
   function Create
     (Factory : access Prunt_HTTP_Factory; Listener : access Connections_Server'Class; From : Sock_Addr_Type)
      return Connection_Ptr;
   --  Allocate a Prunt client while the listener is below Factory.Max_Connections, otherwise return null.

   procedure Do_Get_Head (Client : in out Prunt_Client; Get : Boolean);
   --  Process a GET or HEAD request, emitting a response body only when Get is True.

   overriding
   function WebSocket_Open (Client : access Prunt_Client) return WebSocket_Accept;
   --  Accept the combined status-and-log WebSocket endpoint and reject every other request target.

   overriding
   procedure WebSocket_Received (Client : in out Prunt_Client; Message : String);
   --  Interpret Message as the requested status-send divisor, retaining the previous value when it is invalid.

   overriding
   procedure WebSocket_Initialize (Client : in out Prunt_Client);
   --  Configure bounded WebSocket send behavior and register Client to receive status and log broadcasts.

   overriding
   procedure WebSocket_Finalize (Client : in out Prunt_Client);
   --  Unregister Client from status and log broadcasts when its WebSocket closes.

end Prunt.Web_Server;
