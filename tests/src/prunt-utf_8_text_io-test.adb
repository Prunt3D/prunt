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

with Ada.Streams;
with Ada.Text_IO.C_Streams;
with Ada.Text_IO.Text_Streams;
with GNAT.OS_Lib;
with Interfaces.C_Streams;
with System;
with Trendy_Test; use Trendy_Test;
with VSS.Strings.Conversions;

package body Prunt.UTF_8_Text_IO.Test is

   pragma Extensions_Allowed (On);

   use type Ada.Streams.Stream_Element_Array;
   use type System.Address;

   function Written_Bytes (Form : String; Item : String) return Ada.Streams.Stream_Element_Array;
   --  Return the bytes which Put_Line writes for Item to a temporary file created with Form.

   function Written_Bytes (Form : String; Item : String) return Ada.Streams.Stream_Element_Array is
      File   : Ada.Text_IO.File_Type;
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 64);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Form => Form);
      Put_Line (File, Item);
      Ada.Text_IO.Reset (File, Ada.Text_IO.In_File);
      Ada.Streams.Read (Ada.Text_IO.Text_Streams.Stream (File).all, Buffer, Last);
      Ada.Text_IO.Close (File);
      return Buffer (1 .. Last);
   end Written_Bytes;

   function Image (Bytes : Ada.Streams.Stream_Element_Array) return String;
   --  Return Bytes as space-separated hexadecimal pairs.

   function Image (Bytes : Ada.Streams.Stream_Element_Array) return String is
      Digits_Of : constant String := "0123456789ABCDEF";
      Result    : String (1 .. 3 * Bytes'Length) := [others => ' '];
      Position  : Positive := 1;
   begin
      for B of Bytes loop
         Result (Position) := Digits_Of (Natural (B) / 16 + 1);
         Result (Position + 1) := Digits_Of (Natural (B) mod 16 + 1);
         Position := @ + 3;
      end loop;
      return Result;
   end Image;

   --  The thermistor status log ends in " °C". Ada.Text_IO.Put_Line on a UTF-8 file wrote its degree sign as
   --  C3 82 C2 B0.
   Degrees_Celsius : constant String := VSS.Strings.Conversions.To_UTF_8_String ("20 °C");
   Expected        : constant Ada.Streams.Stream_Element_Array :=
     [16#32#, 16#30#, 16#20#, 16#C2#, 16#B0#, 16#43#, 16#0A#];

   procedure Test_UTF_8_Encoding_Method (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Actual : constant Ada.Streams.Stream_Element_Array := Written_Bytes ("WCEM=8", Degrees_Celsius);
      T.Assert (Actual = Expected, "Wrote " & Image (Actual) & ", expected " & Image (Expected));
   end Test_UTF_8_Encoding_Method;

   procedure Test_Brackets_Encoding_Method (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Actual : constant Ada.Streams.Stream_Element_Array := Written_Bytes ("WCEM=b", Degrees_Celsius);
      T.Assert (Actual = Expected, "Wrote " & Image (Actual) & ", expected " & Image (Expected));
   end Test_Brackets_Encoding_Method;

   type Pipe_Ends is array (0 .. 1) of Interfaces.C_Streams.int with Convention => C;

   function Pipe2 (Ends : out Pipe_Ends; Flags : Interfaces.C_Streams.int) return Interfaces.C_Streams.int
   with Import, Convention => C, External_Name => "pipe2";

   O_CLOEXEC : constant Interfaces.C_Streams.int := 8#2000000#;
   --  Linux's value on every architecture Prunt runs on. Without it a process spawned meanwhile by another test
   --  would keep the write end open.

   Pipe_Filler : constant String (1 .. 262_144) := [others => 'x'];
   --  Four times the default capacity of a Linux pipe, so writing it blocks until the pipe is read.

   procedure Test_Blocked_File_Does_Not_Delay_Others (T : in out Trendy_Test.Operation'Class) is
      Ends     : Pipe_Ends;
      Blocked  : Ada.Text_IO.File_Type;
      Other    : Ada.Text_IO.File_Type;
      Finished : Boolean := False;
      --  Whether the line to Other was written within the time allowed.
      Received : Natural := 0;
      --  The number of bytes read from the pipe.
   begin
      T.Register;

      T.Assert (Pipe2 (Ends, O_CLOEXEC) = 0, "Could not create a pipe");
      declare
         Mode   : constant String := "w" & ASCII.NUL;
         Stream : constant Interfaces.C_Streams.FILEs := Interfaces.C_Streams.fdopen (Ends (1), Mode'Address);
      begin
         T.Assert (Stream /= Interfaces.C_Streams.NULL_Stream, "Could not open the pipe as a C stream");
         Ada.Text_IO.C_Streams.Open (Blocked, Ada.Text_IO.Out_File, Stream);
      end;
      Ada.Text_IO.Create (Other, Ada.Text_IO.Out_File);

      --  Nothing in this block may raise, or the block would wait forever for Blocked_Writer.
      declare
         protected Other_Line is
            procedure Mark_Done (Was_Written : Boolean);
            entry Wait (Was_Written : out Boolean);
         private
            Done    : Boolean := False;
            Written : Boolean := False;
         end Other_Line;

         protected body Other_Line is
            procedure Mark_Done (Was_Written : Boolean) is
            begin
               Done := True;
               Written := Was_Written;
            end Mark_Done;

            entry Wait (Was_Written : out Boolean) when Done is
            begin
               Was_Written := Written;
            end Wait;
         end Other_Line;

         task Blocked_Writer;

         task body Blocked_Writer is
         begin
            Put_Line (Blocked, Pipe_Filler);
            Ada.Text_IO.Close (Blocked);
         exception
            when others =>
               begin
                  Ada.Text_IO.Close (Blocked);
               exception
                  when others =>
                     null;
               end;
         end Blocked_Writer;

         task Other_Writer is
            entry Start;
         end Other_Writer;

         task body Other_Writer is
         begin
            accept Start;
            Put_Line (Other, "Other");
            Other_Line.Mark_Done (Was_Written => True);
         exception
            when others =>
               Other_Line.Mark_Done (Was_Written => False);
         end Other_Writer;

         Buffer : String (1 .. 4_096);
         Count  : Integer;
      begin
         --  Bytes only reach the pipe from within Blocked_Writer's Put_Line, and the rest of Pipe_Filler can not fit
         --  until the pipe is read, so once a byte arrives Blocked_Writer is blocked in the middle of its line.
         Count := GNAT.OS_Lib.Read (GNAT.OS_Lib.File_Descriptor (Ends (0)), Buffer'Address, 1);
         if Count > 0 then
            Received := Count;
         end if;

         Other_Writer.Start;
         select
            Other_Line.Wait (Finished);
         or
            delay 10.0;
         end select;

         --  Read the rest, including the terminator which Close writes, so that Blocked_Writer can finish.
         while Count > 0 and then Received < Pipe_Filler'Length + 1 loop
            Count := GNAT.OS_Lib.Read (GNAT.OS_Lib.File_Descriptor (Ends (0)), Buffer'Address, Buffer'Length);
            if Count > 0 then
               Received := Received + Count;
            end if;
         end loop;
         GNAT.OS_Lib.Close (GNAT.OS_Lib.File_Descriptor (Ends (0)));
      end;

      Ada.Text_IO.Close (Other);
      T.Assert (Finished, "A write to a file failed or waited for a write blocked on a pipe that nothing read");
      T.Assert
        (Received = Pipe_Filler'Length + 1,
         "Read" & Received'Image & " bytes from the pipe, expected" & Natural'Image (Pipe_Filler'Length + 1));
   end Test_Blocked_File_Does_Not_Delay_Others;

   --  Under the default SIGPIPE action, the flush below ended the test program with signal 13 instead of raising, as
   --  writing to a standard output whose reader had exited ended the controller before its safe shutdown.
   procedure Test_Broken_Pipe_Raises_Device_Error (T : in out Trendy_Test.Operation'Class) is
      use type Interfaces.C_Streams.FILEs;

      type Descriptor_Pair is array (0 .. 1) of Interfaces.C_Streams.int with Convention => C;

      function Pipe (Descriptors : out Descriptor_Pair) return Interfaces.C_Streams.int
      with Import, Convention => C, External_Name => "pipe";

      Write_Mode  : aliased constant String := "w" & ASCII.NUL;
      Descriptors : Descriptor_Pair;
      File        : Ada.Text_IO.File_Type;
      Raised      : Boolean := False;
   begin
      T.Register;

      T.Assert (Pipe (Descriptors) = 0, "Unable to create a pipe");
      Stream : constant Interfaces.C_Streams.FILEs :=
        Interfaces.C_Streams.fdopen (Descriptors (1), Write_Mode'Address);
      T.Assert (Stream /= Interfaces.C_Streams.NULL_Stream, "Unable to open the pipe's write end as a stream");
      Ada.Text_IO.C_Streams.Open (File, Ada.Text_IO.Out_File, Stream);
      GNAT.OS_Lib.Close (GNAT.OS_Lib.File_Descriptor (Descriptors (0)));

      begin
         Put_Line (File, "Nobody reads this line.");
         Ada.Text_IO.Flush (File);
      exception
         when Ada.Text_IO.Device_Error =>
            Raised := True;
      end;

      begin
         Ada.Text_IO.Close (File);
      exception
         when Ada.Text_IO.Device_Error =>
            --  Closing flushes the unwritten line again.
            null;
      end;

      T.Assert (Raised, "Writing to a pipe whose reader has gone did not raise Device_Error");
   end Test_Broken_Pipe_Raises_Device_Error;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_UTF_8_Encoding_Method'Access,
         Test_Brackets_Encoding_Method'Access,
         Test_Blocked_File_Does_Not_Delay_Others'Access,
         Test_Broken_Pipe_Raises_Device_Error'Access];
   end All_Tests;

end Prunt.UTF_8_Text_IO.Test;
