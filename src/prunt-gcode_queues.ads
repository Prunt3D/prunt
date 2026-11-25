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

with Prunt.Machine_Control;

private with Prunt.Limited_Shared_Pointers;
private with Prunt.Mockable.Text_IO;

package Prunt.Gcode_Queues is

   type Line_Reader is limited private;
   --  Reads a G-code file line by line, numbering lines from 1. The queue and the print-time estimator read the same
   --  file through separate readers, so that line N means the same line to both. A reader starts closed, and closes
   --  its file when it is finalized. Readers can not be copied, but Move hands one's file to another.

   procedure Open (Reader : in out Line_Reader; Name : Virtual_String)
   with Pre => not Is_Open (Reader);
   --  Open Name before its first line. GNAT only lets a file be open more than once if every open of it says how it is
   --  shared, so this opens with shared=no, which also keeps the readers' positions apart. Raises the Text_IO
   --  exceptions of a failed open.

   procedure Open_Again (Reader : in out Line_Reader; Source : Line_Reader)
   with Pre => not Is_Open (Reader) and then Is_Open (Source);
   --  Open Reader as a second reader of the file that Source has open, before its first line and with its own
   --  position. It reads the file that Source opened, with the same size, even if the file's name has since been
   --  given to another file, as an upload that replaces it does. Raises the Text_IO exceptions of a failed open.

   procedure Close (Reader : in out Line_Reader);
   --  Close the file, if one is open, and go back to line 0.

   function Is_Open (Reader : Line_Reader) return Boolean;
   --  Return whether a file is open.

   Line_Read_Error : exception;
   --  Raised when the file can not be read or a line is not valid UTF-8. The message says which, in lower case and
   --  without a full stop, so that it can follow other text.

   function End_Of_File (Reader : Line_Reader) return Boolean
   with Pre => Is_Open (Reader);
   --  Return whether every line has been read. Raises Line_Read_Error if the file can not be read.

   procedure Read_Line (Reader : in out Line_Reader; Line : out Virtual_String)
   with Pre => Is_Open (Reader) and then not End_Of_File (Reader);
   --  Read the next line, without its terminator. Raises Line_Read_Error if the file can not be read or the line is
   --  not valid UTF-8, after counting the line in Line_Number.

   function Line_Number (Reader : Line_Reader) return File_Line_Count;
   --  Return the number of the last line read, including one that Read_Line could not read, or 0 before the first.

   function Bytes_Read (Reader : Line_Reader) return Long_Long_Integer;
   --  Return the bytes read so far, counting one for each line terminator, which the last line may lack, but no more
   --  than File_Size unless that is 0.

   function File_Size (Reader : Line_Reader) return Long_Long_Integer;
   --  Return the size of the file that was opened, when it was opened, or 0 if it could not be found.

   procedure Rewind (Reader : in out Line_Reader)
   with Pre => Is_Open (Reader);
   --  Go back to before the first line.

   procedure Move (Source : in out Line_Reader; Target : in out Line_Reader);
   --  Close Target, give it the file and position of Source, and leave Source closed. Does nothing if Source and
   --  Target are the same reader.

   type Queue_Item_Kind is (Command_Item, File_Item, Estimate_Item, Control_Item);
   --  An Estimate_Item has no line. It asks the consumer to estimate the print time of File_Name, with the reader that
   --  Queue.Take_Pending_Estimate hands over, from the state that the G-code before it left.
   --
   --  A Control_Item has no line either. It asks the consumer to run a machine control request, see
   --  Prunt.Machine_Control, as it runs an interactive command.

   type Cancellation_Generation is mod 2**64;
   --  Counts the calls to Queue.Cancel_All.

   type Queue_Item_Source (Kind : Queue_Item_Kind := Command_Item) is record
      Generation : Cancellation_Generation := 0;
      --  The queue's cancellation generation when the line was removed, captured in the same protected action.

      case Kind is
         when Command_Item =>
            Command_ID : Gcode_Command_ID := 0;

         when File_Item | Estimate_Item =>
            File_Name    : Virtual_String;
            Line_Number  : File_Line_Count := 0;
            --  Always 0 for an Estimate_Item, and for the File_Item of a file with no lines.
            Read_Failure : Virtual_String;
            --  For a File_Item, why the line could not be read, as the message of Line_Read_Error, or empty if it was
            --  read. Always empty for an Estimate_Item.

         when Control_Item =>
            Request_ID  : Gcode_Command_ID := 0;
            Request     : Machine_Control.Request;
            Beside_File : Boolean := False;
            --  True when a file was being read when the request was removed, so the file follows the request. The file
            --  was set after the request was accepted, as no request is accepted while a file is open.
      end case;
   end record;
   --  Immutable origin information captured when a line is removed from the queue.

   type File_Submission_Result is (File_Queued, Queue_Busy, File_Open_Failed);
   --  The result of submitting a file to run or to estimate.
   --  File_Queued: the file, or its estimate, is queued.
   --  Queue_Busy: G-code that stands in the way is queued or running, or the queue is claimed, see Queue.Try_Set_File
   --  and Queue.Try_Set_Estimate, so the file was not opened.
   --  File_Open_Failed: nothing stood in the way, but the file could not be opened for reading.

   protected type Queue is
      procedure Try_Claim
        (Reason : Virtual_String; Machine_Busy : not null access function return Boolean; Succeeded : out Boolean);
      --  Reserve the queue for a producer other than the G-code consumer, such as a setup wizard. Succeeded is False
      --  if the queue is already claimed, a file, command, control request or estimate is queued or running, a file
      --  is starting (see Try_Set_File), the consumer has not called Finish_Item for the last item that Get_Next_Line
      --  returned, or Machine_Busy returns True. While the queue is claimed, Try_Set_File, Try_Set_Command and
      --  Try_Set_Estimate fail, Try_Set_Control returns Machine_Control.Queue_Claimed, and Claim_Reason returns
      --  Reason. A successful claim therefore leaves the consumer with nothing to process until Release_Claim.
      --
      --  The consumer finishes an item once it has queued the item's motion, which may run for long after that, as may
      --  a block end such as a heater wait. A caller that must also refuse while that runs, or while the machine is
      --  paused, makes Machine_Busy say so. It is called in the same protected action as the checks above, so that
      --  nothing can be queued and handed out between them, and nothing is queued after it until Release_Claim. It
      --  must not wait or call this queue.

      procedure Release_Claim;
      --  End the claim made by Try_Claim. Cancel_All does not end it.

      function Claim_Reason return Virtual_String;
      --  Return the reason given to Try_Claim while the queue is claimed, or an empty string.

      procedure Try_Set_File
        (File_Name    : Virtual_String;
         File_Running : not null access function return Boolean;
         Result       : out File_Submission_Result);
      --  Set the next file to run as soon as possible. Result is Queue_Busy if a file is already queued, being read or
      --  starting, if File_Running returns True, or if the queue is claimed. Otherwise it is File_Open_Failed if
      --  opening the file raises Name_Error, Use_Error, or Device_Error, and File_Queued if the file opens. Other
      --  exceptions propagate.
      --
      --  A file is starting from when Get_Next_Line returns its first line, which closes a file of one line, until the
      --  consumer takes its estimate reader with Take_Estimate_Reader, which it does once it tracks the file. A
      --  consumer that tracks files until their motion has run can therefore make File_Running say whether one still
      --  runs, and no file is accepted until then: File_Running is called in the same protected action as the checks
      --  above, so no file can start between them. It must not wait or call this queue.
      --  The file is also opened a second time for Take_Estimate_Reader, from the open file rather than by name (see
      --  Open_Again), so that both readers read the same file even if an upload replaces it at any time. A failure of
      --  that second open only means that there is no estimate reader.

      procedure Try_Set_Estimate
        (File_Name     : Virtual_String;
         Gcode_Running : not null access function return Boolean;
         Result        : out File_Submission_Result);
      --  Queue a print-time estimate of File_Name and open a reader of it. Result is Queue_Busy if a file is queued,
      --  being read or starting (see Try_Set_File), if a command, control request or estimate is queued, if
      --  Gcode_Running returns True, or if the queue is claimed. Otherwise it is File_Open_Failed or File_Queued as in
      --  Try_Set_File. Get_Next_Line then returns an Estimate_Item before any file or command queued later.
      --
      --  The queue only holds a command or control request until Get_Next_Line returns it, and a file until its last
      --  line has been read, while each may run for long after that. A caller that must also refuse while one runs
      --  makes Gcode_Running say so. It is called in the same protected action as the checks above, so that nothing
      --  can be queued and handed out between them, and anything queued after it comes after the estimate. It must not
      --  wait or call this queue.

      procedure Drop_Estimate (File_Name : Virtual_String);
      --  Close the reader of a queued estimate of File_Name, if there is one, so that it does not run.

      procedure Take_Pending_Estimate (Reader : in out Line_Reader);
      --  Move the reader of the estimate that Get_Next_Line last returned an Estimate_Item for into Reader, see Move.
      --  Reader is left closed if Cancel_All has dropped the estimate.

      procedure Take_Estimate_Reader (Reader : in out Line_Reader);
      --  Move the second reader of the file whose first line Get_Next_Line last returned into Reader, see Move. Reader
      --  is left closed if there is none or it has already been taken. The reader is kept after its file ends, as that
      --  line may be the last, until it is taken, the first line of another file is returned, or Cancel_File runs.
      --  This also ends the start of the file, see Try_Set_File.

      procedure Stop_Waiting;
      --  Wake any task blocked in Get_Next_Line and have its next call return with Stopped = True.

      procedure Reset_Stop_Request;
      --  Clear an unconsumed stop request, and an item that the previous consumer did not finish, between controller
      --  runs, after the previous consumer has terminated.

      procedure Finish_Item;
      --  Record that the consumer has finished the item that Get_Next_Line last returned, including every retry of its
      --  line. Try_Claim fails until then, as the consumer may still queue motion for the item.

      procedure Cancel_File;
      --  Cancel the currently enqueued or running file, and close any estimate reader that was not taken.

      procedure Try_Set_Command (Command : Virtual_String; Command_ID : Gcode_Command_ID; Succeeded : out Boolean);
      --  Set a command to run as soon as possible. Will only succeed if no file is enqueued or running, no command is
      --  enqueued and the queue is not claimed. Command_ID is returned in the immutable source snapshot when the
      --  command is dequeued. An empty command is queued and dequeued like any other, as an empty line.

      procedure Cancel_Command;
      --  Cancel the currently enqueued command.

      procedure Try_Set_Control
        (Request       : Machine_Control.Request;
         Request_ID    : Gcode_Command_ID;
         Gcode_Running : not null access function return Boolean;
         Result        : out Machine_Control.Submission_Result);
      --  Set a machine control request, a Machine_Control.Idle_Request_Kind, to run as soon as possible. Result is
      --  Queue_Claimed if the queue is claimed, Control_Busy if a control request or a command is queued, Gcode_Busy
      --  if a file is queued, being read or starting (see Try_Set_File), Machine_Busy if Gcode_Running returns True,
      --  and Accepted otherwise. Request_ID is returned in the source snapshot when the request is removed. A file set
      --  after the request but before it is removed comes after it, and the request is then removed with Beside_File
      --  set.
      --
      --  As for Try_Set_Estimate, a caller that must also refuse while a command that Get_Next_Line has returned still
      --  runs makes Gcode_Running say so. It is called in the same protected action as the checks above, so that no
      --  command can be queued and handed out between them, and one queued after it comes after the request. It must
      --  not wait or call this queue.

      procedure Cancel_All;
      --  Cancel all queued or running G-code, including a queued control request, and forget the current file. Every
      --  line already removed by Get_Next_Line becomes stale, see Line_Is_Stale.

      function Line_Is_Stale (Source : Queue_Item_Source) return Boolean;
      --  Return True when Cancel_All has run since Get_Next_Line returned Source. A consumer that removes a line
      --  before it can hold off cancellation uses this, once cancellation is held off, to drop a line that a
      --  completed cancellation could not have waited for.

      function Get_Current_File return Virtual_String;
      --  Get the name of the currently running file. Returns empty string if no file is running.

      function Get_Current_Line_Number return File_Line_Count;

      function Get_Current_Command return Virtual_String;
      --  Get the currently queued command. Returns empty string if no command is queued or the queued command is
      --  empty.

      entry Get_Next_Line
        (Line : out Virtual_String; Source : out Queue_Item_Source; End_Of_Item : out Boolean; Stopped : out Boolean);
      --  Get the next gcode line to process. Once the last line in a file is read the file will be cleared and
      --  Try_Set_File will succeed. Once a direct command is read then Try_Set_Command will succeed as long as there
      --  is not also a file queued.
      --
      --  End_Of_Item is set to True when Line is the final line for the submitted command or file item. A file with no
      --  lines is returned as one empty line numbered 0 with End_Of_Item set. An Estimate_Item or a Control_Item comes
      --  with an empty line and End_Of_Item set.
      --
      --  If the next line of the current file can not be read, the file is closed as if it had ended there, and the
      --  line comes empty, with End_Of_Item set and Source.Read_Failure saying why. Its Line_Number is the line that
      --  could not be read. If a line was read but the file could not be read past it, that line is dropped and its
      --  number is used, as it can not be known to be the last.
      --
      --  Items are returned in this order: an estimate that Get_Next_Line has not returned yet, a control request, the
      --  next line of the current file, and then a command. A control request therefore comes before a file that was
      --  set after it was accepted.
      --
      --  Stopped is set to True when Stop_Waiting has been requested and no line should be processed. Otherwise the
      --  consumer calls Finish_Item once it has processed the line.
   private
      procedure Close_Current_File;
      --  Close the current file and its estimate reader if Get_Next_Line has not handed it over.

      Current_File       : Line_Reader;
      Estimate_Reader    : Line_Reader;
      --  The second reader of the current file, until Get_Next_Line returns its first line.
      Started_Reader     : Line_Reader;
      --  The second reader of the file whose first line Get_Next_Line last returned, until Take_Estimate_Reader.
      File_Starting      : Boolean := False;
      --  Get_Next_Line has returned the first line of a file and Take_Estimate_Reader has not run since.
      Current_File_Name  : Virtual_String := "";
      Current_Command    : Virtual_String := "";
      Current_Command_ID : Gcode_Command_ID := 0;
      Command_Pending    : Boolean := False;
      --  Whether Current_Command is queued. It is kept apart from the text, as an empty command is still queued.
      Control_Pending    : Boolean := False;
      Pending_Control    : Machine_Control.Request;
      Pending_Control_ID : Gcode_Command_ID := 0;
      Pending_Estimate   : Line_Reader;
      Estimate_Name      : Virtual_String := "";
      Estimate_Announced : Boolean := False;
      --  A queued estimate's reader and file, and whether Get_Next_Line has returned its Estimate_Item. An estimate is
      --  queued while its reader is open.
      Stop_Requested     : Boolean := False;
      Cancellation_Count : Cancellation_Generation := 0;
      Claimed            : Boolean := False;
      Current_Claim      : Virtual_String := "";
      Item_In_Flight     : Boolean := False;
      --  Whether Get_Next_Line has returned an item that the consumer has not finished, see Finish_Item.
   end Queue;

private

   type Reader_State is limited record
      File       : Mockable.Text_IO.File_Type;
      Line       : File_Line_Count := 0;
      Bytes      : Long_Long_Integer := 0;
      Total_Size : Long_Long_Integer := 0;
   end record;
   --  The file of an open reader and the reader's position in it.

   procedure Close_File (State : in out Reader_State);
   --  Close State.File if it is open, when the last reference to State goes. A failure to close it is ignored, as
   --  nothing was written to it.

   package Reader_State_Pointers is new Limited_Shared_Pointers (Reader_State, Release => Close_File);

   type Line_Reader is limited record
      State : Reader_State_Pointers.Ref;
      --  Null while the reader is closed. Line_Reader is limited and Move clears the source's reference, so only one
      --  reader ever refers to a state.
   end record;

end Prunt.Gcode_Queues;
