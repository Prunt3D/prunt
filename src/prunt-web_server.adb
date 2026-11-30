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

with Ada.Characters.Handling;
with Ada.Directories; use Ada.Directories;
with Ada.Exceptions.Is_Null_Occurrence;
with Ada.Real_Time;   use Ada.Real_Time;
with Ada.Streams.Stream_IO.C_Streams;
with Ada.Strings;
with Ada.Strings.Fixed;
with Interfaces.C;
with Interfaces.C_Streams;
with Prunt.JSON;
with Prunt.Web_Server_Resources;
with System;
with VSS.Strings.Conversions;

package body Prunt.Web_Server is

   pragma Extensions_Allowed (On);

   use type GNAT.OS_Lib.File_Descriptor;
   use type Interfaces.C.int;

   function C_Dup (Descriptor : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "dup";

   function C_Fsync (Descriptor : Interfaces.C.int) return Interfaces.C.int
   with Import, Convention => C, External_Name => "fsync";

   type Upload_Number is mod 2**32;

   Last_Upload_Number : Upload_Number := 0;
   --  Names the files in Incomplete_Uploads_Directory. Only the socket server's worker task, which makes every HTTP
   --  callback, uses this.

   procedure Wait_For_User_To_Allow_Update is
   begin
      Startup_Manager.Set_Update_Required;
      Startup_Manager.Wait_For_Update_Allowed;
   end Wait_For_User_To_Allow_Update;

   procedure Notify_Startup_Done is
   begin
      Startup_Manager.Set_Startup_Done;
   end Notify_Startup_Done;

   procedure Notify_Update_Finished is
   begin
      Startup_Manager.Set_Update_Finished;
   end Notify_Update_Finished;

   protected body Startup_Manager is
      procedure Set_Update_Required is
      begin
         Update := Awaiting_Approval;
      end Set_Update_Required;

      entry Wait_For_Update_Allowed when Update = Approved is
      begin
         Update := Running;
      end Wait_For_Update_Allowed;

      procedure Set_Update_Allowed (Succeeded : out Boolean) is
      begin
         Succeeded := Update = Awaiting_Approval;
         if Succeeded then
            Update := Approved;
         end if;
      end Set_Update_Allowed;

      procedure Set_Update_Finished is
      begin
         if Update = Running then
            Update := No_Update;
         end if;
      end Set_Update_Finished;

      procedure Set_Startup_Done is
      begin
         Startup_Done := True;
         Set_Update_Finished;
      end Set_Startup_Done;

      function Get_Startup_State return String
      is (case Update is
            when Awaiting_Approval  => "Update_Required",
            when Approved | Running => "Update_Running",
            when No_Update          => (if Startup_Done then "Done" else "Waiting"));
   end Startup_Manager;

   function Trim (S : String) return String is
   begin
      return Ada.Strings.Fixed.Trim (S, Side => Ada.Strings.Both);
   end Trim;

   function Ends_With (Source, Pattern : String) return Boolean is
   begin
      return Source'Length >= Pattern'Length and then Ada.Strings.Fixed.Tail (Source, Pattern'Length) = Pattern;
   end Ends_With;

   function Starts_With (Source, Pattern : String) return Boolean is
   begin
      return Source'Length >= Pattern'Length and then Ada.Strings.Fixed.Head (Source, Pattern'Length) = Pattern;
   end Starts_With;

   function Is_UTF_8 (Item : String) return Boolean is
      Ignored : Virtual_String;
   begin
      Ignored := Conversions.To_Virtual_String (Item);
      return True;
   exception
      when Constraint_Error =>
         --  VSS raises this for ill-formed UTF-8, in every build profile.
         return False;
   end Is_UTF_8;

   overriding
   procedure Read
     (Stream : in out Array_Stream_Type; Item : out Stream_Element_Array; Last : out Stream_Element_Offset) is
   begin
      --  Nothing read, also when Item is empty.
      Last := Item'First - 1;

      if Stream.Position > Stream.Content'Last then
         Stream.Done := True;
      end if;

      if not Stream.Done then
         for I in Item'Range loop
            Last := I;
            Item (I) := Stream.Content (Stream.Position);

            if Stream.Position = Stream.Content'Last then
               Stream.Done := True;
               exit;
            else
               Stream.Position := Stream.Position + 1;
            end if;
         end loop;
      end if;
   end Read;

   overriding
   procedure Write (Stream : in out Array_Stream_Type; Item : Stream_Element_Array) is
   begin
      raise Constraint_Error with "Writing not supported.";
   end Write;

   overriding
   function Get (Source : access Directory_Content) return String is
      Dir : Directory_Entry_Type;
   begin
      case Source.Step is
         when Starting                         =>
            Source.Step := First_Entry;
            return "[";

         when First_Entry | Continuing_Entries =>
            while More_Entries (Source.Search) loop
               Get_Next_Entry (Source.Search, Dir);
               declare
                  Name : constant String := Simple_Name (Dir);
               begin
                  --  A name that is not UTF-8 can not be put in the JSON array, and converting it would raise in the
                  --  middle of the chunked body, which the HTTP library ends without the closing bracket. Such a file
                  --  can only come from outside Prunt, since Do_Body refuses to create one, so it is left out.
                  if Is_UTF_8 (Name) then
                     declare
                        Item : constant String := Conversions.To_UTF_8_String (JSON.Escape_String (+Name));
                     begin
                        if Source.Step = First_Entry then
                           Source.Step := Continuing_Entries;
                           return Item;
                        else
                           return "," & Item;
                        end if;
                     end;
                  end if;
               end;
            end loop;

            Source.Step := Finished;
            return "]";

         when Finished                         =>
            return "";
      end case;
   end Get;

   overriding
   procedure Finalize (Source : in out Directory_Content) is
   begin
      Finalize (Content_Source (Source));
   end Finalize;

   overriding
   function Get (Source : access Virtual_String_Source) return String is
      Old_Next_Start : constant Positive := Source.Next_Start;
      New_Next_Start : constant Positive :=
        Positive'Min (Source.Next_Start + Buffer_Size - 100, Conversions.To_UTF_8_String (Source.Content)'Last + 1);
   begin
      Source.Next_Start := New_Next_Start;

      return Conversions.To_UTF_8_String (Source.Content) (Old_Next_Start .. New_Next_Start - 1);
      --  TODO: Is GCC smart enough to optimise this so that only the slice ends up on the stack and not the entire
      --  original string?
   end Get;

   overriding
   procedure Connected (Client : in out Prunt_Client) is
   begin
      GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, IP_Protocol_For_TCP_Level, (Keep_Alive_Idle, 30));
      GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, IP_Protocol_For_TCP_Level, (Keep_Alive_Interval, 10));
      GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, IP_Protocol_For_TCP_Level, (Keep_Alive_Count, 3));
      GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, Socket_Level, (Keep_Alive, True));

      Connected (HTTP_Client (Client));
   end Connected;

   overriding
   procedure Commit (Destination : in out Post_Body_Destination) is
   begin
      null;
   end Commit;

   overriding
   procedure Put (Destination : in out Post_Body_Destination; Data : String) is
   begin
      Post_Bodies.Append (Destination.Content, Data);
   end Put;

   procedure Write (Stream : access Root_Stream_Type'Class; Item : Extra_Client_Content) is
   begin
      null;
   end Write;

   function Patch_Config_Values (Patch : String; Conflict : out Boolean) return Virtual_String is
      Patch_Errors : Config.Config_Error_Vectors.Vector;
      Result       : Virtual_String;
      Revision     : Virtual_String;
      Errors       : Virtual_String := "[";
   begin
      Apply_Config_Patch (Conversions.To_Virtual_String (Patch), Result, Revision, Patch_Errors, Conflict);

      for Error of Patch_Errors loop
         if Errors /= "[" then
            Errors.Append (",");
         end if;

         Errors.Append ("{""Path"":[");
         declare
            First : Boolean := True;
         begin
            for E of Error.Path loop
               if not First then
                  Errors.Append (",");
               end if;

               Errors.Append (JSON.Escape_String (E));
               First := False;
            end loop;
         end;

         Errors.Append ("],""Message"":" & JSON.Escape_String (Error.Message) & "}");
      end loop;

      return
        "{""Values"":"
        & Result
        & ",""Revision"":"
        & JSON.Escape_String (Revision)
        & ",""Conflict"":"
        & Virtual_String'(if Conflict then "true" else "false")
        & ",""Errors"":"
        & Errors
        & "]}";
   end Patch_Config_Values;

   overriding
   procedure Reply_HTML
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True) is
   begin
      Send_Status_Line (Client, Code, Reason);
      Send_Date (Client);
      Send_Content_Type (Client, "text/html");
      Send_Connection (Client, Persistent => False);
      Send (Client, "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
      Send_Body (Client, Message, Get);
   end Reply_HTML;

   overriding
   procedure Reply_Text
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True) is
   begin
      Send_Status_Line (Client, Code, Reason);
      Send_Date (Client);
      Send_Content_Type (Client, "text/plain");
      Send_Connection (Client, Persistent => False);
      Send (Client, "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
      Send_Body (Client, Message, Get);
   end Reply_Text;

   procedure Reply_JSON
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : String; Get : Boolean := True) is
   begin
      Send_Status_Line (Client, Code, Reason);
      Send_Date (Client);
      Send_Content_Type (Client, "application/json");
      Send_Connection (Client, Persistent => False);
      Send (Client, "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
      Send_Body (Client, Message, Get);
   end Reply_JSON;

   procedure Reply_JSON
     (Client : in out Prunt_Client; Code : Positive; Reason : String; Message : Virtual_String; Get : Boolean := True)
   is
   begin
      Send_Status_Line (Client, Code, Reason);
      Send_Date (Client);
      Send_Content_Type (Client, "application/json");
      Send_Connection (Client, Persistent => False);
      Send (Client, "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
      Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);

      Client.Content.Big_String_Content.Content := Message;
      Client.Content.Big_String_Content.Next_Start := Conversions.To_UTF_8_String (Message)'First;

      Send_Body (Client, Client.Content.Big_String_Content'Access, Get);
   end Reply_JSON;

   overriding
   procedure Body_Error
     (Client : in out Prunt_Client; Content : in out Content_Destination'Class; Error : Exception_Occurrence) is
   begin
      Save_Occurrence (Client, Error);
      --  It doesn't matter if we set both fields here as Do_Put or Do_Post will be called later, will use the correct
      --  field, and clears both once it has replied.
      Client.Content.Post_Content.Failed := True;
      Client.Content.Put_Fail_Reason := Unhandled_Exception_Kind;
   end Body_Error;

   function Prepare_Uploads_Directory return Boolean is
      Search : Search_Type;
      Item   : Directory_Entry_Type;
   begin
      if not Exists ("uploads") then
         Create_Directory ("uploads");

         --  Upload_Finisher only syncs the uploads directory, but an upload is not on storage until the new directory
         --  is as well.
         declare
            Message : constant String := Sync_Directory (".");
         begin
            if Message /= "" then
               raise Ada.Directories.Use_Error with "Can not write the new uploads directory to storage: " & Message;
            end if;
         end;
      elsif Kind ("uploads") /= Directory then
         raise Constraint_Error
           with """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.";
      end if;

      if not Exists (Incomplete_Uploads_Directory) then
         Create_Directory (Incomplete_Uploads_Directory);
      elsif Kind (Incomplete_Uploads_Directory) /= Directory then
         raise Constraint_Error
           with
             """"
             & Incomplete_Uploads_Directory
             & """ is not a directory. Delete or rename the file named "
             & Incomplete_Uploads_Directory
             & " and restart Prunt.";
      else
         Start_Search
           (Search    => Search,
            Directory => Incomplete_Uploads_Directory,
            Pattern   => "*",
            Filter    => [Ordinary_File => True, others => False]);
         while More_Entries (Search) loop
            Get_Next_Entry (Search, Item);
            declare
               Name : constant String := Simple_Name (Item);
            begin
               --  Only names that Do_Body gives incomplete uploads, in case the directory holds other files, such as
               --  when it was not made by Prunt.
               if Name'Length > 0 and then (for all C of Name => C in '0' .. '9') then
                  Delete_File (Full_Name (Item));
               end if;
            end;
         end loop;
      end if;

      return True;
   exception
      when E : others =>
         Exception_Occurrence_Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Server'Identity, E);
         return False;
   end Prepare_Uploads_Directory;

   procedure Delete_Incomplete_Upload (Temporary_Path : String) is
   begin
      if Temporary_Path /= "" and then Exists (Temporary_Path) then
         Delete_File (Temporary_Path);
      end if;
   exception
      when E : others =>
         My_Logger.Log
           (Exception_Occurrence_Holders.UTF_8_Text
              ("Failed to delete incomplete upload " & Temporary_Path & ": " & Exception_Information (E)));
   end Delete_Incomplete_Upload;

   procedure Discard_Incomplete_Upload (Client : in out Prunt_Client) is
      Temporary_Path : constant String := Ada.Strings.Unbounded.To_String (Client.Content.Upload_Temporary_Path);
   begin
      Client.Content.Upload_Temporary_Path := Ada.Strings.Unbounded.Null_Unbounded_String;
      Client.Content.Upload_Destination_Path := Ada.Strings.Unbounded.Null_Unbounded_String;

      begin
         if Is_Open (Client.Content.File) then
            Close (Client.Content.File);
         end if;
      exception
         when others =>
            null;
            --  Failing to write out buffered data does not matter when the file is being discarded.
      end;

      Delete_Incomplete_Upload (Temporary_Path);

      if Client.Content.Upload_Slot_Reserved then
         Client.Content.Upload_Slot_Reserved := False;
         Upload_Finishes.Release;
      end if;
   end Discard_Incomplete_Upload;

   procedure Stop_Waiting_For_Upload (Client : in out Prunt_Client) is
   begin
      Upload_Finishes.Stop_Waiting (Client.Content.Upload_Finish, Client.Content.Self_Access);
      Client.Content.Upload_Finish := No_Upload_Finish;
   end Stop_Waiting_For_Upload;

   overriding
   procedure Body_Received (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class) is
      Temporary_Path   : constant String := Ada.Strings.Unbounded.To_String (Client.Content.Upload_Temporary_Path);
      Destination_Path : constant String := Ada.Strings.Unbounded.To_String (Client.Content.Upload_Destination_Path);
      Descriptor       : GNAT.OS_Lib.File_Descriptor := GNAT.OS_Lib.Invalid_FD;
   begin
      if Temporary_Path /= "" then
         --  Flushing first leaves Close nothing to write, so every write of the upload goes through the descriptor
         --  that Upload_Finisher syncs, and the sync reports any error in them.
         Flush (Client.Content.File);
         Descriptor :=
           GNAT.OS_Lib.File_Descriptor
             (C_Dup
                (Interfaces.C.int
                   (Interfaces.C_Streams.fileno (Ada.Streams.Stream_IO.C_Streams.C_Stream (Client.Content.File)))));
         if Descriptor = GNAT.OS_Lib.Invalid_FD then
            raise Ada.Directories.Use_Error
              with "Can not keep " & Destination_Path & " open to sync it: " & GNAT.OS_Lib.Errno_Message;
         end if;
      end if;

      if Is_Open (Client.Content.File) then
         Close (Client.Content.File);
      end if;

      if Temporary_Path /= "" then
         --  Syncing can take seconds for a large file, which would stall every connection if done here.
         Upload_Finishes.Submit
           (Checked_Self_Access (Client), Descriptor, Temporary_Path, Destination_Path, Client.Content.Upload_Finish);
         Descriptor := GNAT.OS_Lib.Invalid_FD;

         --  The temporary file and the upload's slot belong to Upload_Finisher now.
         Client.Content.Upload_Slot_Reserved := False;
         Client.Content.Upload_Temporary_Path := Ada.Strings.Unbounded.Null_Unbounded_String;
         Client.Content.Upload_Destination_Path := Ada.Strings.Unbounded.Null_Unbounded_String;
      end if;
   exception
      when E : others =>
         if Descriptor /= GNAT.OS_Lib.Invalid_FD then
            GNAT.OS_Lib.Close (Descriptor);
         end if;
         Discard_Incomplete_Upload (Client);
         Save_Occurrence (Client, E);
         Client.Content.Put_Fail_Reason := Unhandled_Exception_Kind;
   end Body_Received;

   function Sync_Directory (Directory : String) return String is
      Descriptor : constant GNAT.OS_Lib.File_Descriptor := GNAT.OS_Lib.Open_Read (Directory, GNAT.OS_Lib.Binary);
   begin
      if Descriptor = GNAT.OS_Lib.Invalid_FD then
         return GNAT.OS_Lib.Errno_Message;
      elsif C_Fsync (Interfaces.C.int (Descriptor)) /= 0 then
         declare
            Message : constant String := GNAT.OS_Lib.Errno_Message;
         begin
            GNAT.OS_Lib.Close (Descriptor);
            return Message;
         end;
      else
         GNAT.OS_Lib.Close (Descriptor);
         return "";
      end if;
   end Sync_Directory;

   function Finish_Upload (Job : Upload_Finish_Job) return String is
      Temporary_Path   : constant String := Ada.Strings.Unbounded.To_String (Job.Temporary_Path);
      Destination_Path : constant String := Ada.Strings.Unbounded.To_String (Job.Destination_Path);
      Descriptor       : GNAT.OS_Lib.File_Descriptor := Job.Descriptor;
      Replaced         : Boolean;
   begin
      --  The new name can reach storage before the data, so without this a power cut shortly after the reply could
      --  leave an empty or partly written file in place of the upload and of whatever it replaced.
      if C_Fsync (Interfaces.C.int (Descriptor)) /= 0 then
         declare
            Message : constant String := GNAT.OS_Lib.Errno_Message;
         begin
            GNAT.OS_Lib.Close (Descriptor);
            Descriptor := GNAT.OS_Lib.Invalid_FD;
            Delete_Incomplete_Upload (Temporary_Path);
            return "Can not write " & Destination_Path & " to storage: " & Message;
         end;
      end if;

      GNAT.OS_Lib.Close (Descriptor);
      Descriptor := GNAT.OS_Lib.Invalid_FD;

      --  rename(2) atomically replaces any existing destination, so a reader sees either the whole old upload or the
      --  whole new one.
      GNAT.OS_Lib.Rename_File (Temporary_Path, Destination_Path, Replaced);
      if not Replaced then
         declare
            Message : constant String := GNAT.OS_Lib.Errno_Message;
         begin
            Delete_Incomplete_Upload (Temporary_Path);
            return "Can not replace " & Destination_Path & ": " & Message;
         end;
      end if;

      --  A print-time estimate of the file that this replaced describes that file, not this one.
      Forget_Replaced_File (Conversions.To_Virtual_String (Destination_Path));

      --  The rename only reaches storage once the directory holding the new name has been synced.
      declare
         Directory : constant String := Containing_Directory (Destination_Path);
         Message   : constant String := Sync_Directory (Directory);
      begin
         if Message /= "" then
            return
              "Replaced "
              & Destination_Path
              & ", but can not write "
              & Directory
              & " to storage, so a power cut may undo the replacement: "
              & Message;
         end if;
      end;

      return "";
   exception
      when E : others =>
         if Descriptor /= GNAT.OS_Lib.Invalid_FD then
            GNAT.OS_Lib.Close (Descriptor);
         end if;
         Delete_Incomplete_Upload (Temporary_Path);
         return Exception_Information (E);
   end Finish_Upload;

   protected body Upload_Finishes is
      procedure Reserve (Reserved : out Boolean) is
      begin
         Reserved := Taken < Max_Unfinished_Uploads;
         if Reserved then
            Taken := @ + 1;
         end if;
      end Reserve;

      procedure Release is
      begin
         Taken := @ - 1;
      end Release;

      procedure Submit
        (Client           : Prunt_Client_Access;
         Descriptor       : GNAT.OS_Lib.File_Descriptor;
         Temporary_Path   : String;
         Destination_Path : String;
         ID               : out Upload_Finish_ID) is
      begin
         Last_ID := @ + 1;
         if Last_ID = No_Upload_Finish then
            Last_ID := @ + 1;
         end if;

         Results.Insert (Last_ID, (Client => Client, others => <>));
         begin
            Jobs.Append
              ((ID               => Last_ID,
                Descriptor       => Descriptor,
                Temporary_Path   => Ada.Strings.Unbounded.To_Unbounded_String (Temporary_Path),
                Destination_Path => Ada.Strings.Unbounded.To_Unbounded_String (Destination_Path)));
         exception
            when others =>
               Results.Delete (Last_ID);
               raise;
         end;

         ID := Last_ID;
      end Submit;

      entry Next (Job : out Upload_Finish_Job) when not Jobs.Is_Empty is
      begin
         Job := Jobs.First_Element;
         Jobs.Delete_First;
      end Next;

      procedure Complete (ID : Upload_Finish_ID; Error : String; Wake : out Prunt_Client_Access) is
         Position : constant Upload_Finish_Result_Maps.Cursor := Results.Find (ID);
      begin
         Wake := null;

         --  First, so that a failure to store the result can not keep the slot taken forever.
         Taken := @ - 1;

         if Upload_Finish_Result_Maps.Has_Element (Position) then
            if Upload_Finish_Result_Maps.Element (Position).Client = null then
               Results.Delete (ID);
            else
               Results (Position).Done := True;
               Results (Position).Error := Ada.Strings.Unbounded.To_Unbounded_String (Error);
               Wake := Results (Position).Client;
               Waking := Wake;
            end if;
         end if;
      end Complete;

      procedure End_Wake is
      begin
         Waking := null;
      end End_Wake;

      procedure Take_Result
        (ID : Upload_Finish_ID; Done : out Boolean; Error : out Ada.Strings.Unbounded.Unbounded_String)
      is
         Position : constant Upload_Finish_Result_Maps.Cursor := Results.Find (ID);
      begin
         if not Upload_Finish_Result_Maps.Has_Element (Position) then
            Done := True;
            Error := Ada.Strings.Unbounded.To_Unbounded_String ("The result of the upload was lost.");
         elsif Upload_Finish_Result_Maps.Element (Position).Done then
            Done := True;
            Error := Upload_Finish_Result_Maps.Element (Position).Error;
            Results.Delete (ID);
         else
            Done := False;
            Error := Ada.Strings.Unbounded.Null_Unbounded_String;
         end if;
      end Take_Result;

      entry Stop_Waiting (ID : Upload_Finish_ID; Client : Prunt_Client_Access) when Releasing = null is
         Position : constant Upload_Finish_Result_Maps.Cursor := Results.Find (ID);
      begin
         if Upload_Finish_Result_Maps.Has_Element (Position) then
            if Upload_Finish_Result_Maps.Element (Position).Done then
               Results.Delete (ID);
            else
               Results (Position).Client := null;
            end if;
         end if;

         if Client /= null and then Waking = Client then
            Releasing := Client;
            requeue Wait_For_Wake_End;
         end if;
      end Stop_Waiting;

      entry Wait_For_Wake_End when Waking /= Releasing is
      begin
         Releasing := null;
      end Wait_For_Wake_End;
   end Upload_Finishes;

   task body Upload_Finisher is
   begin
      loop
         declare
            Job  : Upload_Finish_Job;
            Wake : Prunt_Client_Access;
         begin
            Upload_Finishes.Next (Job);
            Upload_Finishes.Complete (Job.ID, Finish_Upload (Job), Wake);

            if Wake /= null then
               --  Otherwise the reply would wait until the socket server next polls every blocked connection.
               Unblock_Send (Wake.all);
            end if;

            Upload_Finishes.End_Wake;
         exception
            when E : others =>
               Upload_Finishes.End_Wake;
               My_Logger.Log
                 (Exception_Occurrence_Holders.UTF_8_Text
                    ("Unhandled exception in Web_Server.Upload_Finisher: " & Exception_Information (E)));
         end;
      end loop;
   end Upload_Finisher;

   protected body Cancellations is
      procedure Submit (Client : Prunt_Client_Access; Job : Cancellation_Job; Queued : out Boolean) is
      begin
         Queued := State = No_Cancellation;
         if Queued then
            State := Cancellation_Waiting;
            Waiter := Client;
            Cancellations.Job := Submit.Job;
         end if;
      end Submit;

      entry Next (Job : out Cancellation_Job) when State = Cancellation_Waiting is
      begin
         State := Cancellation_Running;
         Next.Job := Cancellations.Job;
         Cancellations.Job := (others => <>);
      end Next;

      procedure Complete (Result : Cancellation_Result; Wake : out Prunt_Client_Access) is
      begin
         Wake := Waiter;
         if Waiter = null then
            State := No_Cancellation;
         else
            State := Cancellation_Finished;
            Cancellations.Result := Complete.Result;
            Waking := Waiter;
         end if;
      end Complete;

      procedure End_Wake is
      begin
         Waking := null;
      end End_Wake;

      procedure Take_Result (Client : Prunt_Client_Access; Done : out Boolean; Result : out Cancellation_Result) is
      begin
         if Client = null or else Waiter /= Client then
            Done := True;
            Take_Result.Result :=
              (Error  => Ada.Strings.Unbounded.To_Unbounded_String ("The result of the cancellation was lost."),
               others => <>);
         elsif State = Cancellation_Finished then
            Done := True;
            Take_Result.Result := Cancellations.Result;
            State := No_Cancellation;
            Waiter := null;
         else
            Done := False;
            Take_Result.Result := (others => <>);
         end if;
      end Take_Result;

      entry Stop_Waiting (Client : Prunt_Client_Access) when Releasing = null is
      begin
         if Client /= null and then Waiter = Client then
            Waiter := null;
            if State = Cancellation_Finished then
               State := No_Cancellation;
            end if;
         end if;

         if Client /= null and then Waking = Client then
            Releasing := Client;
            requeue Wait_For_Wake_End;
         end if;
      end Stop_Waiting;

      entry Wait_For_Wake_End when Waking /= Releasing is
      begin
         Releasing := null;
      end Wait_For_Wake_End;
   end Cancellations;

   task body Canceller is
   begin
      loop
         declare
            Job     : Cancellation_Job;
            Result  : Cancellation_Result;
            Wake    : Prunt_Client_Access;
            Running : Boolean := False;
            --  Whether Complete has yet to record the end of the call that Next returned. Until it does, the client of
            --  the call waits for a reply that never comes and Submit refuses every later cancellation.
         begin
            Cancellations.Next (Job);
            Running := True;
            begin
               case Job.Kind is
                  when Gcode_Cancellation  =>
                     Cancel_Gcode (Result.Succeeded);

                  when Wizard_Cancellation =>
                     declare
                        Response : Virtual_String;
                     begin
                        Handle_Wizard_Request
                          ("cancel",
                           Conversions.To_Virtual_String (Ada.Strings.Unbounded.To_String (Job.Wizard_Request)),
                           Result.Wizard_Status,
                           Response);
                        Result.Wizard_Response :=
                          Ada.Strings.Unbounded.To_Unbounded_String (Conversions.To_UTF_8_String (Response));
                     end;
               end case;
            exception
               when E : others =>
                  --  The message can hold any bytes, such as hardware text or a multibyte character that the runtime
                  --  cut at 200 bytes, so ill-formed UTF-8 is replaced here rather than left to fail a conversion.
                  Result.Succeeded := False;
                  Result.Error :=
                    Ada.Strings.Unbounded.To_Unbounded_String
                      (Conversions.To_UTF_8_String (Exception_Occurrence_Holders.Exception_Information_Text (E)));
            end;
            Running := False;
            Cancellations.Complete (Result, Wake);

            if Wake /= null then
               --  Otherwise the reply would wait until the socket server next polls every blocked connection.
               Unblock_Send (Wake.all);
            end if;

            Cancellations.End_Wake;

            --  Logged only once the result is published, so that nothing that goes wrong with the log message can
            --  leave the cancellation running.
            if Ada.Strings.Unbounded.Length (Result.Error) /= 0 then
               My_Logger.Log
                 (Exception_Occurrence_Holders.UTF_8_Text
                    ("Unhandled exception in Web_Server.Canceller: "
                     & Ada.Strings.Unbounded.To_String (Result.Error)));
            end if;
         exception
            when E : others =>
               if Running then
                  --  The failure came before the result was published. The waiting client is not woken here, so it
                  --  gets this when the socket server next polls it.
                  Cancellations.Complete
                    ((Error  =>
                        Ada.Strings.Unbounded.To_Unbounded_String
                          ("The cancellation failed. The log holds the details."),
                      others => <>),
                     Wake);
               end if;
               Cancellations.End_Wake;
               My_Logger.Log
                 (Exception_Occurrence_Holders.UTF_8_Text
                    ("Unhandled exception in Web_Server.Canceller: " & Exception_Information (E)));
         end;
      end loop;
   end Canceller;

   overriding
   procedure Body_Error
     (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class; Error : Exception_Occurrence) is
   begin
      Discard_Incomplete_Upload (Client);
      Save_Occurrence (Client, Error);
      Client.Content.Put_Fail_Reason := Unhandled_Exception_Kind;
   end Body_Error;

   procedure Release_Extra_Content (Client : in out Prunt_Client) is
      Content : constant access constant Stream_Element_Array := Client.Content.Extra_Content;
   begin
      if Content /= null then
         Client.Content.Extra_Content := null;
         if Client.Content.Array_Stream.Content = Content then
            Client.Content.Array_Stream.Content := null;
         end if;
         Release_Extra_HTTP_Content (Content);
      end if;
   exception
      when E : others =>
         --  Finalize calls this, and must still release the rest of the client.
         My_Logger.Log
           (Exception_Occurrence_Holders.UTF_8_Text
              ("Unhandled exception in Release_Extra_HTTP_Content: " & Exception_Information (E)));
   end Release_Extra_Content;

   overriding
   procedure Body_Sent (Client : in out Prunt_Client; Stream : in out Root_Stream_Type'Class; Get : Boolean) is
   begin
      --  The HTTP server calls this after its final read of the response stream, or straight from Send_Body for a
      --  HEAD request, and never reads the stream again.
      Release_Extra_Content (Client);

      if Is_Open (Client.Content.File) then
         Close (Client.Content.File);
      end if;
   end Body_Sent;

   overriding
   function Create
     (Factory : access Prunt_HTTP_Factory; Listener : access Connections_Server'Class; From : Sock_Addr_Type)
      return Connection_Ptr
   is
      Result : Prunt_Client_Access;
   begin
      if Get_Clients_Count (Listener.all) < Factory.Max_Connections then
         if Get_Clients_Count (Listener.all) > Positive (Float (Factory.Max_Connections) * 0.7) then
            --  TODO: Should we force the printer to pause and the heaters to cool down if the maximum is reached?
            My_Logger.Log
              (Conversions.To_Virtual_String
                 ("Warning: More than 70% of available HTTP connections used (Maximum = "
                  & Factory.Max_Connections'Image
                  & ")"));
         end if;

         Result :=
           new Prunt_Client
                 (Listener => Listener.all'Unchecked_Access,
                  Request_Length => Factory.Request_Length,
                  Input_Size => Factory.Input_Size,
                  Output_Size => Factory.Output_Size);

         --  Receive_Body_Tracing (Prunt_Client (Result.all), True);
         --  Receive_Header_Tracing (Prunt_Client (Result.all), True);
         Result.Content.Self_Access := Result;

         return Result.all'Unrestricted_Access;
      else
         My_Logger.Log
           (Conversions.To_Virtual_String
              ("Warning: All available HTTP connections used (Maximum = " & Factory.Max_Connections'Image & ")"));
         return null;
      end if;
   end Create;

   procedure Do_Get_Head (Client : in out Prunt_Client; Get : Boolean) is
      Status : constant Status_Line := Get_Status_Line (Client);

      use type Web_Server_Resources.Content_Access;
   begin
      --  TODO: Status.Kind may be None. Are there any browsers that send a request with no request target, and if so
      --  should we handle it as if the target was "/"?
      if Status.Kind = File then
         if Status.File = "config/schema" then
            Reply_JSON (Client, 200, "OK", Get_Config_Schema_String, Get);
         elsif Status.File = "config/values" then
            declare
               Ignored_Conflict : Boolean;
            begin
               Reply_JSON (Client, 200, "OK", Patch_Config_Values ("{}", Ignored_Conflict), Get);
            end;
         elsif Status.File = "status/schema" then
            Reply_JSON (Client, 200, "OK", Status_Schema_String, Get);
         elsif Status.File = "status/values" then
            Reply_JSON (Client, 200, "OK", Get_Status_Values_String, Get);
         elsif Status.File = "gcode-schema" then
            Reply_JSON (Client, 200, "OK", Gcode_JSON_String, Get);
         elsif Status.File = "wizard/list" then
            Reply_JSON (Client, 200, "OK", Get_Wizard_List, Get);
         elsif Status.File = "wizard/state" then
            Reply_JSON (Client, 200, "OK", Get_Wizard_State, Get);
         elsif Status.File = "update-check" then
            declare
               Result : constant My_Update_Checker.Check_Result := My_Update_Checker.Latest_Result;
            begin
               --  The checker may be fetching or waiting to retry, so this replies with what it last published
               --  instead of waiting for it.
               case Result.State is
                  when My_Update_Checker.Pending =>
                     Reply_Text (Client, 503, "Service Unavailable", "Update check has not finished.", Get);

                  when My_Update_Checker.Checked =>
                     Reply_JSON
                       (Client,
                        200,
                        "OK",
                        Virtual_String'
                          (+("{""Available"":" & (if Result.Update_Available then "true" else "false") & ",""URL"":")
                           & JSON.Escape_String (Result.Update_URL)
                           & "}"),
                        Get);

                  when My_Update_Checker.Failed  =>
                     Reply_Text
                       (Client,
                        500,
                        "Internal Server Error",
                        "Update check failed: " & Conversions.To_UTF_8_String (Result.Failure),
                        Get);
               end case;
            end;
         elsif Web_Server_Resources.Get_Content ((if Status.File = "" then "index.html" else Status.File)) /= null then
            Send_Status_Line (Client, 200, "OK");
            Send_Date (Client);
            if Status.File = "" or else Ends_With (Status.File, ".html") then
               Send_Content_Type (Client, "text/html");
            elsif Ends_With (Status.File, ".js") then
               Send_Content_Type (Client, "text/javascript");
            elsif Ends_With (Status.File, ".css") then
               Send_Content_Type (Client, "text/css");
            elsif Ends_With (Status.File, ".ico") then
               Send_Content_Type (Client, "image/vnd.microsoft.icon");
            elsif Ends_With (Status.File, ".png") then
               Send_Content_Type (Client, "image/png");
            elsif Ends_With (Status.File, ".svg") then
               Send_Content_Type (Client, "image/svg+xml");
            elsif Ends_With (Status.File, ".woff2") then
               Send_Content_Type (Client, "font/woff2");
            elsif Ends_With (Status.File, ".webmanifest") then
               Send_Content_Type (Client, "application/manifest+json");
            elsif Ends_With (Status.File, ".xml") then
               Send_Content_Type (Client, "text/xml");
            else
               Send_Content_Type (Client, "text/plain");
            end if;
            Send_Connection (Client, Persistent => False);
            Send
              (Client,
               "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
            Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
            Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
            Client.Content.Array_Stream.Content :=
              Web_Server_Resources.Get_Content ((if Status.File = "" then "index.html" else Status.File));
            Client.Content.Array_Stream.Position := Client.Content.Array_Stream.Content.all'First;
            Client.Content.Array_Stream.Done := False;
            Send_Body (Client, Client.Content.Array_Stream'Access, Get);
         elsif Status.File = "uploads" or else Status.File = "uploads/" then
            --  uploads/ is provided for users manually entering the URL.
            if Kind ("uploads") /= Directory then
               Reply_Text
                 (Client,
                  500,
                  "Internal Server Error",
                  """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.",
                  Get);
            else
               begin
                  Client.Content.Uploads_Directory_Content.Step := Starting;
                  Start_Search
                    (Search    => Client.Content.Uploads_Directory_Content.Search,
                     Directory => "uploads",
                     Pattern   => "*",
                     Filter    => [Ordinary_File => True, others => False]);

                  Send_Status_Line (Client, 200, "OK");
                  Send_Date (Client);
                  Send_Server (Client);
                  Send_Content_Type (Client, "application/json");
                  Send_Connection (Client, Persistent => False);
                  Send
                    (Client,
                     "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
                  Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
                  Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
                  Send_Body (Client, Client.Content.Uploads_Directory_Content'Access, Get);
               exception
                  when Ada.Directories.Use_Error =>
                     Reply_Text (Client, 500, "Internal Server Error", """uploads"" directory is not readable.", Get);
               end;
            end if;
         elsif Starts_With (Status.File, "uploads/") then
            if Kind ("uploads") /= Directory then
               Reply_Text
                 (Client,
                  500,
                  "Internal Server Error",
                  """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.",
                  Get);
            else
               begin
                  declare
                     File_Name : constant String :=
                       Status.File (Status.File'First + String'("uploads/")'Length .. Status.File'Last);
                     File_Path : constant String := Compose (Containing_Directory => "uploads", Name => File_Name);
                  begin
                     if not Exists (File_Path) then
                        Reply_Text (Client, 404, "Not Found", "File not found.", Get);
                     elsif Kind (File_Path) /= Ordinary_File then
                        Reply_Text
                          (Client,
                           400,
                           "Bad Request",
                           "File is not regular. Only regular files directly in uploads directory may be accessed.",
                           Get);
                     else
                        if Is_Open (Client.Content.File) then
                           Close (Client.Content.File);
                        end if;
                        --  GNAT refuses a second open of a file unless every open says how it is shared, and the
                        --  G-code queue and the print-time estimator may be reading it with shared=no.
                        Open (Client.Content.File, In_File, File_Path, Form => "shared=no");
                        Send_Status_Line (Client, 200, "OK");
                        Send_Date (Client);
                        Send_Server (Client);
                        Send_Content_Type (Client, "application/octet-stream");
                        --  The web UI's Content-Security-Policy allows script from this origin, so a browser must not
                        --  be able to sniff an upload as script.
                        Send (Client, "X-Content-Type-Options: nosniff" & Connection_State_Machine.HTTP_Server.CRLF);
                        Send_Connection (Client, Persistent => False);
                        Send
                          (Client,
                           "Cache-Control: no-cache, no-store, must-revalidate"
                           & Connection_State_Machine.HTTP_Server.CRLF);
                        Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
                        Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
                        Send_Body
                          (Client,
                           Stream (Client.Content.File),
                           Stream_Element_Count (Size (Client.Content.File)),
                           Get);
                     end if;
                  end;
               exception
                  when Ada.Directories.Name_Error =>
                     Reply_Text
                       (Client,
                        400,
                        "Bad Request",
                        "File name is malformed. Only regular files directly in uploads directory may be accessed.",
                        Get);
               end;
            end if;
         elsif Starts_With (Status.File, "extras/") then
            declare
               File_Name : constant String :=
                 Status.File (Status.File'First + String'("extras/")'Length .. Status.File'Last);
            begin
               Release_Extra_Content (Client);
               Client.Content.Extra_Content := Get_Extra_HTTP_Content (+File_Name);
               if Client.Content.Extra_Content = null then
                  Reply_Text (Client, 404, "Not Found", "File not found.", Get);
               else
                  Send_Status_Line (Client, 200, "OK");
                  Send_Date (Client);
                  if Status.File = "" or else Ends_With (Status.File, ".html") then
                     Send_Content_Type (Client, "text/html");
                  elsif Ends_With (Status.File, ".js") then
                     Send_Content_Type (Client, "text/javascript");
                  elsif Ends_With (Status.File, ".css") then
                     Send_Content_Type (Client, "text/css");
                  elsif Ends_With (Status.File, ".ico") then
                     Send_Content_Type (Client, "image/vnd.microsoft.icon");
                  elsif Ends_With (Status.File, ".png") then
                     Send_Content_Type (Client, "image/png");
                  elsif Ends_With (Status.File, ".svg") then
                     Send_Content_Type (Client, "image/svg+xml");
                  elsif Ends_With (Status.File, ".woff2") then
                     Send_Content_Type (Client, "font/woff2");
                  elsif Ends_With (Status.File, ".webmanifest") then
                     Send_Content_Type (Client, "application/manifest+json");
                  elsif Ends_With (Status.File, ".xml") then
                     Send_Content_Type (Client, "text/xml");
                  else
                     Send_Content_Type (Client, "application/octet-stream");
                  end if;
                  Send_Connection (Client, Persistent => False);
                  Send
                    (Client,
                     "Cache-Control: no-cache, no-store, must-revalidate" & Connection_State_Machine.HTTP_Server.CRLF);
                  Send (Client, "Pragma: no-cache" & Connection_State_Machine.HTTP_Server.CRLF);
                  Send (Client, "Expires: 0" & Connection_State_Machine.HTTP_Server.CRLF);
                  Client.Content.Array_Stream.Content := Client.Content.Extra_Content;
                  Client.Content.Array_Stream.Position := Client.Content.Array_Stream.Content.all'First;
                  Client.Content.Array_Stream.Done := False;
                  --  The HTTP server keeps reading Array_Stream after this returns, so the extra content is released
                  --  by Body_Sent once the body has been sent, or by Finalize if the connection closes first.
                  Send_Body (Client, Client.Content.Array_Stream'Access, Get);
               end if;
            end;
         else
            Reply_Text (Client, 404, "Not Found", "File not found.", Get);
         end if;
      else
         Reply_Text (Client, 404, "Not Found", "File not found.", Get);
      end if;
   exception
      when Content_Not_Ready =>
         raise;
      when E : others =>
         --  Send_Body only schedules the stream as its last action, which cannot raise, so an exception here means
         --  the HTTP server will never read the extra content.
         Release_Extra_Content (Client);
         Reply_Text (Client, 500, "Internal Server Error", Exception_Information (E), Get);
         My_Logger.Log
           (Exception_Occurrence_Holders.UTF_8_Text
              ("Unhandled exception in Web_Server.Do_Get_Head: " & Exception_Information (E)));
         Save_Occurrence (Client, E);
   end Do_Get_Head;

   overriding
   procedure Do_Get (Client : in out Prunt_Client) is
   begin
      Do_Get_Head (Client, True);
   end Do_Get;

   overriding
   procedure Do_Head (Client : in out Prunt_Client) is
   begin
      Do_Get_Head (Client, False);
   end Do_Head;

   procedure Forget_Request_Body (Client : in out Prunt_Client) is
   begin
      Client.Content.Post_Content.Content := Post_Bodies.Null_Bounded_String;
      Client.Content.Post_Content.Failed := False;
      Client.Content.Put_Fail_Reason := No_Failure_Kind;
   end Forget_Request_Body;

   procedure Reply_To_Post (Client : in out Prunt_Client) is
      Status : constant Status_Line := Get_Status_Line (Client);

      procedure Reply_Wizard (Code : Positive; Response : String);
      --  Reply with what Handle_Wizard_Request returned.

      procedure Reply_Wizard (Code : Positive; Response : String) is
      begin
         if Code = 200 then
            Reply_JSON (Client, 200, "OK", Response, True);
         else
            Reply_Text
              (Client,
               Code,
               (case Code is
                  when 400    => "Bad Request",
                  when 404    => "Not Found",
                  when 409    => "Conflict",
                  when 503    => "Service Unavailable",
                  when others => "Internal Server Error"),
               Response,
               True);
         end if;
      end Reply_Wizard;
   begin
      if Client.Content.Post_Content.Failed then
         declare
            Error : Exception_Occurrence;
         begin
            Get_Occurrence (Client, Error);
            Reply_Text (Client, 413, "Content Too Large", Exception_Information (Error), True);
         end;
      elsif Status.Kind = File then
         if Status.File = "emergency-stop" then
            declare
               Accepted : Boolean;
               Failure  : Virtual_String;
            begin
               Emergency_Stop (Accepted, Failure);
               if not Accepted then
                  Reply_Text (Client, 409, "Conflict", "Prunt has not started, so nothing is moving.", True);
               elsif Failure.Is_Empty then
                  Reply_Text (Client, 204, "No Content", "", True);
               else
                  Reply_Text (Client, 500, "Internal Server Error", Conversions.To_UTF_8_String (Failure), True);
               end if;
            end;
         elsif Status.File = "pause/pause" then
            Pause_Stepgen;
            Reply_Text (Client, 204, "No Content", "", True);
         elsif Status.File = "pause/resume" then
            Resume_Stepgen;
            Reply_Text (Client, 204, "No Content", "", True);
         elsif Status.File = "smart-plug/on" or else Status.File = "smart-plug/off" then
            declare
               Accepted : Boolean;
               Request  : Natural;
               Held     : Boolean;
            begin
               Switch_Smart_Plug (Status.File = "smart-plug/on", Accepted, Request, Held);
               if Accepted then
                  --  The number lets the page tell the status that shows this request from one showing another.
                  Reply_JSON
                    (Client,
                     202,
                     "Accepted",
                     "{"""
                     & (if Held then "Held_Power_Off" else "Request")
                     & """:"
                     & Ada.Strings.Fixed.Trim (Request'Image, Ada.Strings.Both)
                     & "}",
                     True);
               else
                  Reply_Text (Client, 400, "Bad Request", "Smart plug is disabled or its host is invalid.", True);
               end if;
            end;
         elsif Status.File = "cancel" then
            --  Canceller cancels, so that this task serves other requests, such as an emergency stop, while the
            --  cancellation waits for the machine to stop.
            if not Client.Content.Cancellation_Queued then
               Cancellations.Submit
                 (Checked_Self_Access (Client),
                  (Kind => Gcode_Cancellation, others => <>),
                  Client.Content.Cancellation_Queued);
            end if;

            if Client.Content.Cancellation_Queued then
               declare
                  Done   : Boolean;
                  Result : Cancellation_Result;
               begin
                  Cancellations.Take_Result (Client.Content.Self_Access, Done, Result);
                  if not Done then
                     --  The HTTP server calls this again once Canceller wakes this client.
                     raise Content_Not_Ready;
                  end if;

                  Client.Content.Cancellation_Queued := False;
                  if Ada.Strings.Unbounded.Length (Result.Error) /= 0 then
                     Reply_Text
                       (Client, 500, "Internal Server Error", Ada.Strings.Unbounded.To_String (Result.Error), True);
                  elsif Result.Succeeded then
                     Reply_Text (Client, 204, "No Content", "", True);
                  else
                     Reply_Text
                       (Client,
                        409,
                        "Conflict",
                        "Can not cancel G-code while Prunt is not running or another cancellation is in progress.",
                        True);
                  end if;
               end;
            else
               Reply_Text
                 (Client,
                  409,
                  "Conflict",
                  "Can not cancel G-code while Prunt is not running or another cancellation is in progress.",
                  True);
            end if;
         elsif Status.File = "config/values" then
            declare
               Conflict : Boolean;
               Response : constant Virtual_String :=
                 Patch_Config_Values (Post_Bodies.To_String (Client.Content.Post_Content.Content), Conflict);
            begin
               if Conflict then
                  Reply_JSON (Client, 409, "Conflict", Response, True);
               else
                  Reply_JSON (Client, 200, "OK", Response, True);
               end if;
            end;
         elsif Status.File = "run-file" then
            if Kind ("uploads") /= Directory then
               Reply_Text
                 (Client,
                  500,
                  "Internal Server Error",
                  """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.",
                  True);
            else
               declare
                  File_Path : constant String :=
                    Compose
                      (Containing_Directory => "uploads",
                       Name                 => Post_Bodies.To_String (Client.Content.Post_Content.Content));
                  Result    : Gcode_Queues.File_Submission_Result;
               begin
                  if not Exists (File_Path) then
                     Reply_Text (Client, 404, "Not Found", "No such file in the uploads directory.", True);
                  elsif Kind (File_Path) /= Ordinary_File then
                     Reply_Text (Client, 500, "Internal Server Error", "File exists but is not a regular file.", True);
                  else
                     Submit_Gcode_File (+File_Path, Result);
                     case Result is
                        when Gcode_Queues.File_Queued      =>
                           Reply_Text (Client, 204, "No Content", "", True);

                        when Gcode_Queues.Queue_Busy       =>
                           if not Get_Busy_Reason.Is_Empty then
                              Reply_Text
                                (Client, 409, "Conflict", Conversions.To_UTF_8_String (Get_Busy_Reason), True);
                           else
                              Reply_Text
                                (Client, 409, "Conflict", "Can not run file while another file is running.", True);
                           end if;

                        when Gcode_Queues.File_Open_Failed =>
                           --  Such as a file without read permission, or one deleted since the check above.
                           Reply_Text
                             (Client, 500, "Internal Server Error", "The file can not be opened for reading.", True);
                     end case;
                  end if;
               end;
            end if;
         elsif Status.File = "estimate-file" then
            if Kind ("uploads") /= Directory then
               Reply_Text
                 (Client,
                  500,
                  "Internal Server Error",
                  """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.",
                  True);
            else
               declare
                  File_Path : constant String :=
                    Compose
                      (Containing_Directory => "uploads",
                       Name                 => Post_Bodies.To_String (Client.Content.Post_Content.Content));
                  Result    : Gcode_Queues.File_Submission_Result;
               begin
                  if not Exists (File_Path) or else Kind (File_Path) /= Ordinary_File then
                     Reply_Text (Client, 404, "Not Found", "No such file in the uploads directory.", True);
                  else
                     Submit_Print_Time_Estimate (+File_Path, Result);
                     case Result is
                        when Gcode_Queues.File_Queued      =>
                           Reply_Text (Client, 204, "No Content", "", True);

                        when Gcode_Queues.Queue_Busy       =>
                           if not Get_Busy_Reason.Is_Empty then
                              Reply_Text
                                (Client, 409, "Conflict", Conversions.To_UTF_8_String (Get_Busy_Reason), True);
                           else
                              Reply_Text
                                (Client,
                                 409,
                                 "Conflict",
                                 "Can not estimate a file while G-code is queued or running.",
                                 True);
                           end if;

                        when Gcode_Queues.File_Open_Failed =>
                           --  Such as a file without read permission, or one deleted since the check above.
                           Reply_Text
                             (Client, 500, "Internal Server Error", "The file can not be opened for reading.", True);
                     end case;
                  end if;
               end;
            end if;
         elsif Status.File = "run-command" then
            declare
               Succeeded  : Boolean;
               Command_ID : Gcode_Command_ID;
            begin
               Submit_Gcode_Command
                 (+Post_Bodies.To_String (Client.Content.Post_Content.Content), Succeeded, Command_ID);
               if Succeeded then
                  Reply_JSON (Client, 200, "OK", "{""ID"":""" & Trim (Command_ID'Image) & """}", True);
               elsif not Get_Busy_Reason.Is_Empty then
                  Reply_Text (Client, 409, "Conflict", Conversions.To_UTF_8_String (Get_Busy_Reason), True);
               else
                  Reply_Text
                    (Client,
                     500,
                     "Internal Server Error",
                     "Can not run command while another command or file is running.",
                     True);
               end if;
            end;
         elsif Status.File = "allow-firmware-update" then
            declare
               Succeeded : Boolean;
            begin
               Startup_Manager.Set_Update_Allowed (Succeeded);
               if Succeeded then
                  Reply_Text (Client, 204, "No Content", "", True);
               else
                  Reply_Text (Client, 409, "Conflict", "No firmware update is awaiting approval.", True);
               end if;
            end;
         elsif Status.File = "reload-server" then
            declare
               Occurrence : Exception_Occurrence;
               Is_Fatal   : Boolean;
            begin
               Exception_Occurrence_Holder.Get_Snapshot (Occurrence, Is_Fatal);
               if Is_Fatal then
                  Reply_Text (Client, 409, "Conflict", "Can not restart the server after a fatal error.", True);
               else
                  Reload_Server;
                  Reply_Text (Client, 204, "No Content", "", True);
               end if;
            end;
         elsif Status.File = "wizard/cancel" then
            --  As for POST /cancel, Canceller checks that the run that the request names is running and cancels it.
            if not Client.Content.Cancellation_Queued then
               Cancellations.Submit
                 (Checked_Self_Access (Client),
                  (Kind           => Wizard_Cancellation,
                   Wizard_Request =>
                     Ada.Strings.Unbounded.To_Unbounded_String
                       (Post_Bodies.To_String (Client.Content.Post_Content.Content))),
                  Client.Content.Cancellation_Queued);
            end if;

            if Client.Content.Cancellation_Queued then
               declare
                  Done   : Boolean;
                  Result : Cancellation_Result;
               begin
                  Cancellations.Take_Result (Client.Content.Self_Access, Done, Result);
                  if not Done then
                     --  The HTTP server calls this again once Canceller wakes this client.
                     raise Content_Not_Ready;
                  end if;

                  Client.Content.Cancellation_Queued := False;
                  if Ada.Strings.Unbounded.Length (Result.Error) /= 0 then
                     Reply_Text
                       (Client, 500, "Internal Server Error", Ada.Strings.Unbounded.To_String (Result.Error), True);
                  else
                     Reply_Wizard (Result.Wizard_Status, Ada.Strings.Unbounded.To_String (Result.Wizard_Response));
                  end if;
               end;
            else
               Reply_Text
                 (Client, 409, "Conflict", "The setup wizard can not be cancelled during another cancellation.", True);
            end if;
         elsif Starts_With (Status.File, "wizard/") then
            declare
               Action   : constant String := Status.File (Status.File'First + 7 .. Status.File'Last);
               Code     : Positive;
               Response : Virtual_String;
            begin
               Handle_Wizard_Request
                 (Action,
                  Conversions.To_Virtual_String (Post_Bodies.To_String (Client.Content.Post_Content.Content)),
                  Code,
                  Response);
               Reply_Wizard (Code, Conversions.To_UTF_8_String (Response));
            end;
         elsif Starts_With (Status.File, "control/") then
            --  Machine control from the status page: control/jog, control/home, control/motors-off, control/motors-on,
            --  control/heater-target, control/feedrate-scale, control/flow-scale and control/continue, each with a
            --  JSON body described in html/src/api.ts. A queued request replies with its command ID, as run-command
            --  does, and reports how it ends through the same command updates. A live request replies once it has
            --  taken effect.
            declare
               use all type Machine_Control.Parse_Outcome;
               use all type Machine_Control.Submission_Result;

               Parse      : constant Machine_Control.Parse_Result :=
                 Parse_Machine_Control
                   (Action       => Status.File (Status.File'First + 8 .. Status.File'Last),
                    Request_Body => Post_Bodies.To_String (Client.Content.Post_Content.Content));
               Result     : Machine_Control.Submission_Result;
               Command_ID : Gcode_Command_ID;
               Message    : Virtual_String;
            begin
               case Parse.Outcome is
                  when Unknown_Action  =>
                     Reply_Text (Client, 404, "Not Found", Conversions.To_UTF_8_String (Parse.Message), True);

                  when Invalid_Request =>
                     Reply_Text (Client, 400, "Bad Request", Conversions.To_UTF_8_String (Parse.Message), True);

                  when Parsed          =>
                     Submit_Machine_Control (Parse.Parsed_Request, Result, Command_ID, Message);
                     case Result is
                        when Accepted     =>
                           Reply_JSON (Client, 200, "OK", "{""ID"":""" & Trim (Command_ID'Image) & """}", True);

                        when Applied      =>
                           Reply_JSON (Client, 200, "OK", String'("{""Applied"":true}"), True);

                        when Rejected     =>
                           Reply_Text (Client, 400, "Bad Request", Conversions.To_UTF_8_String (Message), True);

                        when Control_Busy =>
                           Reply_Text
                             (Client,
                              409,
                              "Conflict",
                              "Another control request or command is waiting to run. Try again once it starts.",
                              True);

                        when Gcode_Busy   =>
                           Reply_Text
                             (Client,
                              409,
                              "Conflict",
                              "Can not move, home or switch motors while a file is queued or running.",
                              True);

                        when Machine_Busy =>
                           Reply_Text
                             (Client,
                              409,
                              "Conflict",
                              "Can not move, home or switch motors until the machine is idle, with nothing queued "
                              & "or running and not paused.",
                              True);

                        when Queue_Claimed =>
                           Reply_Text
                             (Client, 409, "Conflict", Conversions.To_UTF_8_String (Get_Busy_Reason), True);

                        when Unavailable  =>
                           Reply_Text
                             (Client,
                              503,
                              "Service Unavailable",
                              "The controller is cancelling, shutting down or not running.",
                              True);
                     end case;
               end case;
            end;
         else
            Reply_Text (Client, 404, "Not Found", "File not found.", True);
         end if;
      else
         Reply_Text (Client, 404, "Not Found", "File not found.", True);
      end if;
   exception
      when Content_Not_Ready =>
         raise;
      when E : others =>
         Reply_Text (Client, 500, "Internal Server Error", Exception_Information (E), True);
         My_Logger.Log
           (Exception_Occurrence_Holders.UTF_8_Text
              ("Unhandled exception in Web_Server.Reply_To_Post: " & Exception_Information (E)));
         Save_Occurrence (Client, E);
   end Reply_To_Post;

   overriding
   procedure Do_Post (Client : in out Prunt_Client) is
   begin
      --  Content_Not_Ready leaves the body in place for the next call.
      Reply_To_Post (Client);
      Forget_Request_Body (Client);
   end Do_Post;

   function Check_Upload_Request (Client : Prunt_Client) return Put_Fail_Reason_Kind is
      Status : constant Status_Line := Get_Status_Line (Client);
   begin
      if Status.Kind /= File then
         return Wrong_Request_Target_Kind;
      elsif not Starts_With (Status.File, "uploads/") then
         return Wrong_Directory_Kind;
      elsif Starts_With (Ada.Characters.Handling.To_Lower (Get_Header (Client, Content_Type_Header)), "multipart") then
         --  The HTTP server calls Do_Body and Body_Received for each part of a multipart body, so an upload would be
         --  replaced by its first part before the rest of the request had been received.
         return Multipart_Body_Kind;
      elsif Kind ("uploads") /= Directory then
         return Uploads_Not_Dir_Kind;
      end if;

      declare
         File_Name : constant String :=
           Status.File (Status.File'First + String'("uploads/")'Length .. Status.File'Last);
         File_Path : constant String := Compose (Containing_Directory => "uploads", Name => File_Name);
      begin
         if not Is_UTF_8 (File_Name) then
            --  The uploads listing could not name the file.
            return File_Name_Not_UTF_8_Kind;
         elsif Exists (File_Path) and then Kind (File_Path) /= Ordinary_File then
            return File_Not_Regular_Kind;
         else
            return No_Failure_Kind;
         end if;
      end;
   exception
      when Ada.Directories.Name_Error =>
         return File_Name_Malformed_Kind;
   end Check_Upload_Request;

   procedure Reply_To_Put (Client : in out Prunt_Client) is
   begin
      if Client.Content.Put_Fail_Reason = No_Failure_Kind and then Client.Content.Upload_Finish = No_Upload_Finish then
         --  The HTTP server only calls Do_Body for a request with a body, so a PUT without one has not been checked.
         Client.Content.Put_Fail_Reason := Check_Upload_Request (Client);
      end if;

      case Client.Content.Put_Fail_Reason is
         when No_Failure_Kind           =>
            if Client.Content.Upload_Finish = No_Upload_Finish then
               --  TODO: Currently we send a 204 when the user attempts to upload an empty file, but the file is not
               --  actually created or replaced. We should either send a reply that indicated that or write the file.
               Reply_Text (Client, 204, "No Content", "", True);
            else
               declare
                  Done  : Boolean;
                  Error : Ada.Strings.Unbounded.Unbounded_String;
               begin
                  Upload_Finishes.Take_Result (Client.Content.Upload_Finish, Done, Error);
                  if not Done then
                     --  The HTTP server calls this again once Upload_Finisher wakes this client.
                     raise Content_Not_Ready;
                  end if;

                  Client.Content.Upload_Finish := No_Upload_Finish;
                  if Ada.Strings.Unbounded.Length (Error) = 0 then
                     Reply_Text (Client, 204, "No Content", "", True);
                  else
                     Reply_Text (Client, 500, "Internal Server Error", Ada.Strings.Unbounded.To_String (Error), True);
                  end if;
               end;
            end if;

         when Uploads_Not_Dir_Kind      =>
            Reply_Text
              (Client,
               500,
               "Internal Server Error",
               """uploads"" is not a directory. Delete or rename the file named uploads and restart Prunt.",
               True);

         when File_Not_Regular_Kind     =>
            Reply_Text
              (Client,
               500,
               "Internal Server Error",
               "File exists and is not a regular file. Only regular files may be replaced.",
               True);

         when File_Name_Malformed_Kind  =>
            Reply_Text
              (Client,
               400,
               "Bad Request",
               "File name is malformed. Only regular files directly in the uploads directory may be accessed.",
               True);

         when File_Name_Not_UTF_8_Kind  =>
            Reply_Text (Client, 400, "Bad Request", "File name is not valid UTF-8.", True);

         when Wrong_Directory_Kind      =>
            Reply_Text (Client, 400, "Bad Request", "Files may only be uploaded to the uploads directory.", True);

         when Wrong_Request_Target_Kind =>
            Reply_Text (Client, 400, "Bad Request", "Request target must be a file.", True);

         when Multipart_Body_Kind       =>
            Reply_Text
              (Client,
               415,
               "Unsupported Media Type",
               "An upload must be sent as the file itself, not as a multipart form.",
               True);

         when Too_Many_Uploads_Kind     =>
            Reply_Text
              (Client,
               503,
               "Service Unavailable",
               "Too many uploads are being received or written to storage. Try again once they have finished.",
               True);

         when Unhandled_Exception_Kind  =>
            declare
               Error : Exception_Occurrence;
            begin
               Get_Occurrence (Client, Error);
               Reply_Text (Client, 500, "Internal Server Error", Exception_Information (Error));
            end;
      end case;
   exception
      when Content_Not_Ready =>
         raise;
      when E : others =>
         Reply_Text (Client, 500, "Internal Server Error", Exception_Information (E), True);
         My_Logger.Log
           (Exception_Occurrence_Holders.UTF_8_Text
              ("Unhandled exception in Web_Server.Reply_To_Put: " & Exception_Information (E)));
         Save_Occurrence (Client, E);
   end Reply_To_Put;

   overriding
   procedure Do_Put (Client : in out Prunt_Client) is
   begin
      --  Content_Not_Ready leaves the failure reason in place for the next call.
      Reply_To_Put (Client);
      Forget_Request_Body (Client);
   end Do_Put;

   overriding
   procedure Do_Body (Client : in out Prunt_Client) is
      Status : constant Status_Line := Get_Status_Line (Client);
   begin
      if Client.Get_Method = HTTP_POST then
         Receive_Body (Client, Client.Content.Post_Content'Access);
      elsif Client.Get_Method = HTTP_PUT then
         begin
            Client.Content.Put_Fail_Reason := Check_Upload_Request (Client);
            if Client.Content.Put_Fail_Reason = No_Failure_Kind then
               declare
                  File_Name : constant String :=
                    Status.File (Status.File'First + String'("uploads/")'Length .. Status.File'Last);
                  File_Path : constant String := Compose (Containing_Directory => "uploads", Name => File_Name);
               begin
                  Discard_Incomplete_Upload (Client);
                  Stop_Waiting_For_Upload (Client);

                  Upload_Finishes.Reserve (Client.Content.Upload_Slot_Reserved);
                  if not Client.Content.Upload_Slot_Reserved then
                     --  The HTTP server drops a body that nothing receives, and Do_Put then refuses the upload.
                     Client.Content.Put_Fail_Reason := Too_Many_Uploads_Kind;
                  else
                     --  The body goes to a separate file so that an existing upload of the same name stays intact and
                     --  nothing incomplete can be listed or run. Body_Received moves it into place.
                     if not Exists (Incomplete_Uploads_Directory) then
                        Create_Directory (Incomplete_Uploads_Directory);
                     end if;

                     Last_Upload_Number := @ + 1;
                     Client.Content.Upload_Destination_Path := Ada.Strings.Unbounded.To_Unbounded_String (File_Path);
                     Client.Content.Upload_Temporary_Path :=
                       Ada.Strings.Unbounded.To_Unbounded_String
                         (Compose
                            (Containing_Directory => Incomplete_Uploads_Directory,
                             Name                 => Trim (Last_Upload_Number'Image)));
                     Create
                       (Client.Content.File,
                        Out_File,
                        Ada.Strings.Unbounded.To_String (Client.Content.Upload_Temporary_Path));

                     Receive_Body (Client, Stream (Client.Content.File));
                  end if;
               end;
            end if;
         exception
            when Ada.Directories.Name_Error =>
               Discard_Incomplete_Upload (Client);
               Client.Content.Put_Fail_Reason := File_Name_Malformed_Kind;
            when E : others =>
               Discard_Incomplete_Upload (Client);
               Client.Content.Put_Fail_Reason := Unhandled_Exception_Kind;
               Save_Occurrence (Client, E);
         end;
      end if;
   end Do_Body;

   function Checked_Self_Access (Client : in out Prunt_Client) return Prunt_Client_Access is
   begin
      if Client.Content.Self_Access /= Client'Unrestricted_Access then
         raise Constraint_Error with "Client record was copied at some point. Unrestricted_Access may be unsafe.";
      end if;
      --  It seems like this never occurs, but it's better to have it in case the library changes. I would prefer to
      --  avoid Unrestricted_Access completely, but that is not possible with how the library is designed.

      return Client'Unrestricted_Access;
   end Checked_Self_Access;

   overriding
   procedure WebSocket_Finalize (Client : in out Prunt_Client) is
   begin
      WebSocket_Receivers.Remove (Checked_Self_Access (Client));
   end WebSocket_Finalize;

   overriding
   procedure WebSocket_Initialize (Client : in out Prunt_Client) is
   begin
      GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, Socket_Level, (Send_Timeout, 0.000_001));
      if GNAT.Sockets.Get_Socket_Option (Client.Get_Socket, Socket_Level, Send_Buffer).Size < 20_000 then
         GNAT.Sockets.Set_Socket_Option (Client.Get_Socket, Socket_Level, (Send_Buffer, 20_000));
      end if;
      --  Sending a WebSocket message from a different task bypasses the regular handling of unresponsive clients,
      --  therefore we need to set our own timeout here. The timeout is set to an extremely low value here as the
      --  timeout counter only starts when the syscall is blocked.
      --
      --  TODO: Implement M122 TMC register reporting as a HTTP request so it will not generate a large log message
      --  which overruns the buffer.

      WebSocket_Receivers.Register (Checked_Self_Access (Client));
      --  The greeting is sent by the server task. Sending it here would wait forever, as this task only becomes the
      --  socket's sending context when it receives a frame, so the send would wait for this task to write the queued
      --  101 response.
   end WebSocket_Initialize;

   overriding
   function WebSocket_Open (Client : access Prunt_Client) return WebSocket_Accept is
      Status : constant Status_Line := Get_Status_Line (Client.all);
   begin
      Client.WebSocket_Speed_Divisor := 20;

      if Status.File = "websocket/everything" then
         return (Accepted => True, Length => 0, Size => 5_000, Duplex => True, Chunked => False, Protocols => "");
      else
         return (Accepted => False, Length => 9, Code => 404, Reason => "Not Found");
      end if;
   end WebSocket_Open;

   overriding
   procedure WebSocket_Received (Client : in out Prunt_Client; Message : String) is
   begin
      Client.WebSocket_Speed_Divisor :=
        WebSocket_Message_Index_Type'Max (1, WebSocket_Message_Index_Type'Value (Message));
   exception
      when others =>
         null;
   end WebSocket_Received;

   overriding
   procedure Finalize (Client : in out Prunt_Client) is
   begin
      --  A connection that closes mid-body never reaches Body_Sent or Body_Received.
      Release_Extra_Content (Client);
      Discard_Incomplete_Upload (Client);

      --  Upload_Finisher or Canceller may still be waking this client, which must stay allocated until it is done.
      Stop_Waiting_For_Upload (Client);
      Cancellations.Stop_Waiting (Client.Content.Self_Access);

      Client.Content.Big_String_Content.Content := "";
      Forget_Request_Body (Client);
      End_Search (Client.Content.Uploads_Directory_Content.Search);

      Finalize (HTTP_Client (Client));
   end Finalize;

   function "<" (Left, Right : Prunt_Client_Access) return Boolean is
      use System;
   begin
      if Left = Right then
         return False;
      elsif Left = null then
         return True;
      elsif Right = null then
         return False;
      else
         return Left.all'Address < Right.all'Address;
      end if;
   end "<";

   procedure Task_Termination_Set_Specific_Handler (Handler : Ada.Task_Termination.Termination_Handler) is
   begin
      Ada.Task_Termination.Set_Specific_Handler (Server'Identity, Handler);
   end Task_Termination_Set_Specific_Handler;

   procedure Reset is
   begin
      WebSocket_Receivers.Reset_Server_Start_Time;
   end Reset;

   procedure Publish_Gcode_Command_Update
     (Command_ID : Gcode_Command_ID; Kind : Gcode_Command_Update_Kind; Message : Virtual_String := "")
   is
      Kind_Name     : constant String :=
        (case Kind is
           when Running   => "Running",
           when Output    => "Output",
           when Completed => "Completed",
           when Cancelled => "Cancelled",
           when Failed    => "Failed");
      Message_Field : constant String :=
        (if Kind in Output | Failed
         then ",""Message"":" & Conversions.To_UTF_8_String (JSON.Escape_String (Message))
         else "");
   begin
      --  The controller's step generator tasks start before this package's body is elaborated and can reach this
      --  procedure, so GNAT's static elaboration model warns that these calls may fail an elaboration check. They only
      --  publish once G-code is running, which is long after elaboration, and the check stays in place.
      pragma Warnings (Off, "cannot call * before body seen");
      declare
         Update : constant String :=
           "{""Gcode_Command"":{""ID"":"""
           & Trim (Command_ID'Image)
           & """,""Kind"":"""
           & Kind_Name
           & """"
           & Message_Field
           & "}}";
      begin
         if Kind = Output then
            WebSocket_Receivers.Broadcast_Output (Command_ID, Update);
         else
            WebSocket_Receivers.Broadcast (Update);
         end if;
      end;
      pragma Warnings (On, "cannot call * before body seen");
   end Publish_Gcode_Command_Update;

   procedure Publish_Wizard_Update (State : Virtual_String) is
   begin
      pragma Warnings (Off, "cannot call * before body seen");
      WebSocket_Receivers.Broadcast_Wizard_State ("{""Wizard"":" & Conversions.To_UTF_8_String (State) & "}");
      pragma Warnings (On, "cannot call * before body seen");
   end Publish_Wizard_Update;

   function Server_Start_Time_JSON (Start_Time : Ada.Real_Time.Time) return String is
   begin
      return "{""Server_Start_Time"":""" & Start_Time'Image & """}";
   end Server_Start_Time_JSON;

   function Broadcast_Message (Next : WebSocket_Broadcasts.Item; Start_Time : Ada.Real_Time.Time) return String is
      function Dropped_Text (Kind : String) return String
      is ("The web server dropped "
          & Trim (Next.Dropped'Image)
          & " "
          & Kind
          & (if Next.Dropped = 1 then " message" else " messages")
          & ", as messages came faster than it could send them.");

      function Notice (Message : String) return String
      with Post => Notice'Result'Length <= WebSocket_Broadcasts.Notice_Size;
      --  Return Message, which the queue counted as Notice_Size long.

      function Notice (Message : String) return String
      is (Message);
   begin
      case Next.Kind is
         when WebSocket_Broadcasts.Literal       =>
            return Ada.Strings.Unbounded.To_String (Next.Text);

         when WebSocket_Broadcasts.Start_Time    =>
            return Notice (Server_Start_Time_JSON (Start_Time));

         when WebSocket_Broadcasts.Log_Notice    =>
            return Notice ("{""Log"":""" & Dropped_Text ("log") & """}");

         when WebSocket_Broadcasts.Output_Notice =>
            return
              Notice
                ("{""Gcode_Command"":{""ID"":"""
                 & Trim (Next.Command'Image)
                 & """,""Kind"":""Output"",""Message"":"""
                 & Dropped_Text ("output")
                 & """}}");
      end case;
   end Broadcast_Message;

   protected body WebSocket_Receivers is
      procedure Register (Client : Prunt_Client_Access) is
      begin
         if not Stopped then
            Receivers.Insert (Client);
            Ungreeted.Insert (Client);
         end if;
      end Register;

      entry Remove (Client : Prunt_Client_Access) when Removing = null is
      begin
         Receivers.Exclude (Client);
         Ungreeted.Exclude (Client);
         Lagging.Exclude (Client);
         --  Exclude rather than Delete, as Client may never have been registered.

         if Sending_To = Client then
            --  The socket server disables the client before calling WebSocket_Finalize, which ends a send that is
            --  waiting for the worker task, so this wait is short.
            Removing := Client;
            requeue Wait_For_Send_End;
         end if;
      end Remove;

      entry Wait_For_Send_End when Sending_To /= Removing is
      begin
         Removing := null;
      end Wait_For_Send_End;

      procedure Handle_Overflow (Overflowed : Boolean) is
      begin
         if Overflowed then
            --  A broadcast that the server task is sending ends at its next call to Next_Receiver, as no receiver is
            --  left, and the receiver it is sending to, if any, is closed next.
            Broadcasts.Clear;
            Lagging.Union (Receivers);
            Receivers.Clear;
            Ungreeted.Clear;
         end if;
      end Handle_Overflow;

      procedure Broadcast (Message : String) is
         Overflowed : Boolean;
      begin
         if not Receivers.Is_Empty then
            Broadcasts.Push (Message, Overflowed);
            --  As in Publish_Gcode_Command_Update, which calls this.
            pragma Warnings (Off, "cannot call * before body seen");
            Handle_Overflow (Overflowed);
            pragma Warnings (On, "cannot call * before body seen");
         end if;
      end Broadcast;

      procedure Broadcast_Log (Message : String) is
         Overflowed : Boolean;
      begin
         if not Receivers.Is_Empty then
            Broadcasts.Push_Log (Message, Overflowed);
            Handle_Overflow (Overflowed);
         end if;
      end Broadcast_Log;

      procedure Broadcast_Output (Command_ID : Gcode_Command_ID; Message : String) is
         Overflowed : Boolean;
      begin
         if not Receivers.Is_Empty then
            Broadcasts.Push_Output (Command_ID, Message, Overflowed);
            --  As in Publish_Gcode_Command_Update, which calls this.
            pragma Warnings (Off, "cannot call * before body seen");
            Handle_Overflow (Overflowed);
            pragma Warnings (On, "cannot call * before body seen");
         end if;
      end Broadcast_Output;

      procedure Broadcast_Wizard_State (Message : String) is
         Overflowed : Boolean;
      begin
         if not Receivers.Is_Empty then
            Broadcasts.Push_Wizard_State (Message, Overflowed);
            Handle_Overflow (Overflowed);
         end if;
      end Broadcast_Wizard_State;

      procedure Reset_Server_Start_Time is
         Overflowed : Boolean;
      begin
         Server_Start_Time := Clock;
         if not Receivers.Is_Empty then
            Broadcasts.Push_Start_Time (Overflowed);
            Handle_Overflow (Overflowed);
         end if;
      end Reset_Server_Start_Time;

      entry Next_Job (Job : out WebSocket_Job)
        when not Lagging.Is_Empty or else not Ungreeted.Is_Empty or else not Broadcasts.Is_Empty
      is
         Next : WebSocket_Broadcasts.Item;
      begin
         if not Lagging.Is_Empty then
            Job := (Kind => Close_Lagging, Client => Lagging.First_Element, Message => <>);
            Lagging.Delete_First;
            Sending_To := Job.Client;
         elsif not Ungreeted.Is_Empty then
            --  The start time is read now rather than at registration, so a browser never receives an older start
            --  time after a newer one.
            Job :=
              (Kind    => Greet,
               Client  => Ungreeted.First_Element,
               Message => Ada.Strings.Unbounded.To_Unbounded_String (Server_Start_Time_JSON (Server_Start_Time)));
            Ungreeted.Delete_First;
            Sending_To := Job.Client;
         else
            Broadcasts.Take (Next);
            Job :=
              (Kind    => Send_To_All,
               Client  => null,
               Message => Ada.Strings.Unbounded.To_Unbounded_String (Broadcast_Message (Next, Server_Start_Time)));
         end if;
      end Next_Job;

      procedure Next_Receiver (Client : in out Prunt_Client_Access) is
         use WebSocket_Receiver_Sets;

         Position : Cursor := Receivers.Ceiling (Client);
      begin
         if Has_Element (Position) and then Element (Position) = Client then
            Next (Position);
         end if;

         Client := (if Has_Element (Position) then Element (Position) else null);
         Sending_To := Client;
      end Next_Receiver;

      procedure End_Send is
      begin
         Sending_To := null;
      end End_Send;

      procedure Stop is
      begin
         Stopped := True;
         Receivers.Clear;
         Ungreeted.Clear;
         Lagging.Clear;
         Broadcasts.Clear;
         Sending_To := null;
      end Stop;
   end WebSocket_Receivers;

   task body Server is
      Uploads_Prepared : constant Boolean := Prepare_Uploads_Directory
      with Unreferenced;
      --  Declared before Sockets_Server so that its worker task can not start an upload that this would delete.

      Factory :
        aliased Prunt_HTTP_Factory
                  (Request_Length => Buffer_Size,
                   Input_Size => Buffer_Size,
                   Output_Size => Buffer_Size,
                   Max_Connections => 300);

      Next_Status_Send : Ada.Real_Time.Time := Clock;

      Sockets_Server : GNAT.Sockets.Server.Connections_Server (Factory'Access, Port)
      with Unreferenced;

      WebSocket_Message_Index : WebSocket_Message_Index_Type := 0;

      Job : WebSocket_Job;

      procedure Send_To_WebSocket_Receiver (Client : Prunt_Client_Access; Message : String);
      procedure Send_To_All_WebSocket_Receivers (Message : String; Ignore_Divisors : Boolean);
      procedure Close_Lagging_WebSocket_Receiver (Client : Prunt_Client_Access);
      procedure Logger_Receiver (Message : Virtual_String);
      function Server_Exception_JSON return String;

      procedure Send_To_WebSocket_Receiver (Client : Prunt_Client_Access; Message : String) is
      begin
         if not Client.WebSocket_Send_Failed then
            WebSocket_Send (Client.all, Message);
         end if;
      exception
         when E : others =>
            Client.WebSocket_Send_Failed := True;
            if Exception_Identity (E) /= End_Error'Identity then
               --  The HTTP server raises End_Error once the peer has closed the connection or the WebSocket is
               --  closing, which happens whenever a browser tab is closed, so only other failures are logged.
               My_Logger.Log
                 (Exception_Occurrence_Holders.UTF_8_Text
                    ("Closing a WebSocket connection after a failed send: "
                     & Exception_Name (E)
                     & ": "
                     & Exception_Message (E)));
            end if;
            Client.Shutdown;
            --  Force the socket to close after the send syscall blocks due to buffer overrun, or after the peer has
            --  reset or closed the connection. A failed send to one client must never propagate out of this task, as
            --  that would end status broadcasts for every other client.
            --
            --  TODO: Is there a better way to do this?
      end Send_To_WebSocket_Receiver;

      procedure Send_To_All_WebSocket_Receivers (Message : String; Ignore_Divisors : Boolean) is
         Client : Prunt_Client_Access := null;
      begin
         if not Ignore_Divisors then
            WebSocket_Message_Index := @ + 1;
         end if;

         loop
            WebSocket_Receivers.Next_Receiver (Client);
            exit when Client = null;

            if Ignore_Divisors or else WebSocket_Message_Index mod Client.WebSocket_Speed_Divisor = 0 then
               Send_To_WebSocket_Receiver (Client, Message);
            end if;
         end loop;
      end Send_To_All_WebSocket_Receivers;

      procedure Close_Lagging_WebSocket_Receiver (Client : Prunt_Client_Access) is
      begin
         if not Client.WebSocket_Send_Failed then
            Client.WebSocket_Send_Failed := True;
            My_Logger.Log
              ("Closing a WebSocket connection, as messages for it were queued faster than the server could send "
               & "them.");
            --  The browser reconnects, and knows that it may have missed messages meanwhile, while a connection that
            --  stayed open would have seemed to have received every message.
            Client.Shutdown;
         end if;
      end Close_Lagging_WebSocket_Receiver;

      Log_Handle : My_Logger.Handle;

      procedure Logger_Receiver (Message : Virtual_String) is
      begin
         WebSocket_Receivers.Broadcast_Log
           ("{""Log"":" & Conversions.To_UTF_8_String (JSON.Escape_String (Message)) & "}");
      end Logger_Receiver;

      function Server_Exception_JSON return String is
         Occurrence : Ada.Exceptions.Exception_Occurrence;
         Is_Fatal   : Boolean;
      begin
         Exception_Occurrence_Holder.Get_Snapshot (Occurrence, Is_Fatal);

         if Ada.Exceptions.Is_Null_Occurrence (Occurrence) then
            return "null";
         end if;

         return
           "{""Message"":"
           & Conversions.To_UTF_8_String
               (JSON.Escape_String (Exception_Occurrence_Holders.Exception_Information_Text (Occurrence)))
           & ",""Fatal"":"
           & (if Is_Fatal then "true" else "false")
           & "}";
      end Server_Exception_JSON;

   begin
      --  Trace_On (Factory, Received => GNAT.Sockets.Server.Trace_Decoded, Sent => GNAT.Sockets.Server.Trace_Decoded);
      --  Trace_On (Factory, Received => GNAT.Sockets.Server.Trace_None, Sent => GNAT.Sockets.Server.Trace_None);
      --  TODO: Make the above only log errors instead of producing lots of noise.

      Log_Handle.Set_Receiver (Logger_Receiver'Unrestricted_Access);

      loop
         select
            WebSocket_Receivers.Next_Job (Job);

            case Job.Kind is
               when Send_To_All   =>
                  Send_To_All_WebSocket_Receivers
                    (Ada.Strings.Unbounded.To_String (Job.Message), Ignore_Divisors => True);

               when Greet         =>
                  Send_To_WebSocket_Receiver (Job.Client, Ada.Strings.Unbounded.To_String (Job.Message));
                  WebSocket_Receivers.End_Send;

               when Close_Lagging =>
                  Close_Lagging_WebSocket_Receiver (Job.Client);
                  WebSocket_Receivers.End_Send;
            end case;
         or
            delay until Next_Status_Send;
         end select;

         --  A timed entry call whose barrier is open is accepted even once its delay has expired, so status updates
         --  are sent here rather than in the delay alternative, where a burst of broadcasts would hold them back until
         --  all of it had been sent.
         if Clock >= Next_Status_Send then
            Send_To_All_WebSocket_Receivers
              ("{""Status_Values"":"
               & Conversions.To_UTF_8_String (Get_Status_Values_String)
               & ", ""Smart_Plug"":"
               & Conversions.To_UTF_8_String (Get_Smart_Plug)
               & ", ""Config_Save_Count"":"
               & Trim (Config.Save_Counter'Image (Get_Config_Save_Count))
               & ", ""Wizard_List_Revision"":"
               & Trim (Natural'Image (Get_Wizard_List_Revision))
               & ", ""Server_Exception"":"
               & Server_Exception_JSON
               & ", ""Startup"": """
               & Startup_Manager.Get_Startup_State
               & """}",
               Ignore_Divisors => False);

            Next_Status_Send := Next_Status_Send + Milliseconds (50);
            if Clock > Next_Status_Send then
               Next_Status_Send := Clock;
            end if;
            --  Try to keep to a 50 millisecond interval, but if we can not keep up then avoid building up a backlog.
         end if;
      end loop;
   exception
      when others =>
         WebSocket_Receivers.Stop;
         --  Otherwise a worker task removing the client this task was sending to would wait forever, and so would
         --  this task when it finalizes the socket server.
         raise;
   end Server;

end Prunt.Web_Server;
