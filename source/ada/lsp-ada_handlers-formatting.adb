------------------------------------------------------------------------------
--                         Language Server Protocol                         --
--                                                                          --
--                     Copyright (C) 2018-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

with Ada.Characters.Wide_Wide_Latin_1;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Gnatformat.Formatting;

with Langkit_Support.Diagnostics;
with Langkit_Support.Generic_API.Unparsing;
with Langkit_Support.Token_Data_Handlers;
with Langkit_Support.Types;

with Libadalang.Lexer;

with LSP.Enumerations;
with VSS.Characters.Latin;
with VSS.Regular_Expressions;
with VSS.String_Vectors;
with VSS.Strings.Conversions;
with VSS.Strings.Cursors.Iterators.Characters;
with VSS.Strings.Cursors.Markers;
with VSS.Strings.Hash;
with VSS.Strings.Line_Iterators;
with VSS.Transformers.Casing;

package body LSP.Ada_Handlers.Formatting is

   GNATformat_Exception_Found_Msg : constant VSS.Strings.Virtual_String :=
     "GNATformat: exception raised when parsing source code";
   --  Error message when an exception is raised in GNATformat.

   Fallback_Exception_Found_Msg : constant VSS.Strings.Virtual_String :=
     "Exception raised in the fallback indenter";
   --  Error message when an exception is raised in the fallback indenter

   Incorrect_Code_Msg : constant VSS.Strings.Virtual_String :=
     "GNATformat: Syntactically invalid code can't be formatted";
   --  Error message sent when trying to format invalid code.

   --------------------
   -- Format_Snippet --
   --------------------

   procedure Format_Snippet
     (Context    : LSP.Ada_Contexts.Context;
      URI        : LSP.Structures.DocumentUri;
      Text       : VSS.Strings.Virtual_String;
      Offset     : Natural;
      Is_Snippet : Boolean;
      Formatted  : out VSS.Strings.Virtual_String;
      Success    : out Boolean);
   --  Format independently of the source, preserving placeholder syntax.

   procedure Format_Snippet
     (Context    : LSP.Ada_Contexts.Context;
      URI        : LSP.Structures.DocumentUri;
      Text       : VSS.Strings.Virtual_String;
      Offset     : Natural;
      Is_Snippet : Boolean;
      Formatted  : out VSS.Strings.Virtual_String;
      Success    : out Boolean)
   is
      use Ada.Strings.Unbounded;
      use VSS.Strings;

      package Encoding_Maps is new Ada.Containers.Indefinite_Hashed_Maps
        (Key_Type        => VSS.Strings.Virtual_String,
         Element_Type    => VSS.Strings.Virtual_String,
         Hash            => VSS.Strings.Hash,
         Equivalent_Keys => VSS.Strings."=");

      Rule : constant Libadalang.Common.Grammar_Rule :=
        Libadalang.Common.Param_Assoc_Rule;
      --  A parameter association can contain a call or an aggregate.

      Encoding : Encoding_Maps.Map;
      --  Map of Snippet fake name to snippet:
      --  {"foobar_1" : "$1", "foobar_2" : "${2: Integer}"}
      --  $0 will not be replaced

      Placeholder_Prefix : Virtual_String := "foobar_";

      function Encode_String (S : Virtual_String) return Virtual_String;
      --  Create pseudo code for the snippet

      function Decode_String (S : Virtual_String) return Virtual_String;
      --  Recreate the snippet via the pseudo code

      function Snippet_Placeholder (S : Virtual_String) return Virtual_String
      is (Placeholder_Prefix & S);
      --  Generate a fake entity for a snippet (S is the index of the snippet)
      --  The length of the placeholder will affect where the strings is cut
      --  to avoid exceeding line length => 8/9 characters seems to be
      --  reasonable (most of the time a placeholder is replacing the
      --  parameter type's name)

      function Find_Next_Placeholder
        (S     : Virtual_String;
         Start :
           VSS.Strings.Cursors.Iterators.Characters.Character_Iterator'Class)
         return VSS.Regular_Expressions.Regular_Expression_Match;
      --  Find the next placeholder starting from Start in S

      function Post_Pretty_Print (S : Virtual_String) return Virtual_String;
      --  Indent the block using the initial location and add back $0 (it has
      --  been removed to not generate invalid pseudo code)

      -------------------
      -- Encode_String --
      -------------------

      function Encode_String (S : Virtual_String) return Virtual_String is
         Res           : Virtual_String;
         Start_Encoded : VSS.Strings.Cursors.Markers.Character_Marker;
         Search_Index  : Boolean := False;
         Encoded_Index : Virtual_String;
         In_Snippet    : Boolean := False;

         procedure Add_Placeholder
           (Cursor : VSS.Strings.Cursors.Abstract_Cursor'Class);

         ---------------------
         -- Add_Placeholder --
         ---------------------

         procedure Add_Placeholder
           (Cursor : VSS.Strings.Cursors.Abstract_Cursor'Class)
         is
            Placeholder : constant Virtual_String :=
              Snippet_Placeholder (Encoded_Index);
         begin
            if not Encoded_Index.Is_Empty then
               Encoding.Insert
                 (Placeholder,
                  S.Slice (S.At_Character (Start_Encoded), Cursor));
               Append (Res, Placeholder);
               Encoded_Index.Clear;
            end if;
         end Add_Placeholder;

         I     : VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
           S.At_First_Character;
         Dummy : Boolean;
      begin
         while I.Has_Element loop
            case I.Element is
               when '$' =>
                  Search_Index := True;
                  Start_Encoded := I.Marker;
                  Encoded_Index.Clear;

               when '{' =>
                  In_Snippet := True;

               when '}' =>
                  Add_Placeholder (I);
                  In_Snippet := False;
                  Search_Index := False;

               when '0' .. '9' =>
                  if Search_Index then
                     Append (Encoded_Index, I.Element);
                  elsif not In_Snippet then
                     Append (Res, I.Element);
                  end if;

               when others =>
                  Search_Index := False;
                  if not In_Snippet then
                     Add_Placeholder (I);
                     Append (Res, I.Element);
                  end if;
            end case;
            Dummy := I.Forward;
         end loop;

         --  Do nothing for $0 which will be removed at the end

         return Res;
      end Encode_String;

      -------------------
      -- Decode_String --
      -------------------

      function Decode_String (S : Virtual_String) return Virtual_String is
         use type VSS.Characters.Virtual_Character;

         Res   : Virtual_String;
         U     : Virtual_String := S;
         Dummy : Boolean;
      begin
         --  Remove the extra whitespace at the start
         while U.At_First_Character.Element = VSS.Characters.Latin.Space loop
            U.Delete (U.At_First_Character, U.At_First_Character);
         end loop;

         declare
            Iterator :
              VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
                U.At_First_Character;
         begin
            loop
               declare
                  Match :
                    constant VSS
                               .Regular_Expressions
                               .Regular_Expression_Match :=
                      Find_Next_Placeholder (U, Iterator);
               begin
                  exit when not Match.Has_Match;
                  declare
                     Pos :
                       VSS
                         .Strings
                         .Cursors
                         .Iterators
                         .Characters
                         .Character_Iterator :=
                         U.At_Character (Match.First_Marker);
                  begin
                     Dummy := Pos.Backward;
                     Append (Res, U.Slice (Iterator, Pos));
                  end;
                  Append
                    (Res,
                     Encoding
                       (VSS.Transformers.Casing.To_Lowercase.Transform
                          (Match.Captured)));
                  Iterator.Set_At (Match.Last_Marker);
                  Dummy := Iterator.Forward;
               end;
            end loop;

            Append (Res, U.Slice (Iterator, U.At_Last_Character));
         end;

         return Res;
      end Decode_String;

      ---------------------------
      -- Find_Next_Placeholder --
      ---------------------------

      function Find_Next_Placeholder
        (S     : Virtual_String;
         Start :
           VSS.Strings.Cursors.Iterators.Characters.Character_Iterator'Class)
         return VSS.Regular_Expressions.Regular_Expression_Match
      is
         Placeholder_Regexp :
           constant VSS.Regular_Expressions.Regular_Expression :=
             VSS.Regular_Expressions.To_Regular_Expression
               (Placeholder_Prefix & "[0-9]+",
                Options =>
                  [VSS.Regular_Expressions.Case_Insensitive => True,
                   others                                   => False]);
      begin
         return Placeholder_Regexp.Match (S, Start);
      end Find_Next_Placeholder;

      -----------------------
      -- Post_Pretty_Print --
      -----------------------

      function Post_Pretty_Print (S : Virtual_String) return Virtual_String is
         Res : Virtual_String;
      begin
         --  Remove this condition when V725-006 is fixed
         if Ends_With (S, New_Line_Function) then
            declare
               C     :
                 VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
                   S.At_Last_Character;
               Dummy : Boolean;
            begin
               Dummy := C.Backward;
               Res := Slice (S, S.At_First_Character, C);
            end;
         else
            Res := S;
         end if;

         --  Add the offset for each lines except the first one which is
         --  already aligned with the cursor
         declare
            Lines : constant VSS.String_Vectors.Virtual_String_Vector :=
              Res.Split_Lines
                (Terminators     =>
                   (VSS.Strings.CR | VSS.Strings.CRLF | VSS.Strings.LF => True,
                    others                                             =>
                      False),
                 Keep_Terminator => True);
            First : Boolean := True;
         begin
            Res := Empty_Virtual_String;
            for Line of Lines loop
               if First then
                  First := False;
                  Res.Append (Line);
               else
                  Res.Append
                    (VSS.Strings.Conversions.To_Virtual_String
                       (Ada.Strings.Fixed."*" (Offset, " "))
                     & Line);
               end if;
            end loop;
         end;

         --  All providers terminate their snippets with the final tab stop.
         if Is_Snippet then
            Append (Res, "$0");
         end if;
         return Res;
      end Post_Pretty_Print;

   begin
      Formatted.Clear;
      Success := False;

      --  Keep real names in the snippet distinct from temporary identifiers.
      while Find_Next_Placeholder (Text, Text.At_First_Character).Has_Match
      loop
         Placeholder_Prefix.Prepend ("als_");
      end loop;

      declare
         Output   : Unbounded_String;
         S        : Virtual_String;
         Tmp_Unit : Libadalang.Analysis.Analysis_Unit;
      begin
         declare
            Full          : constant String :=
              VSS.Strings.Conversions.To_UTF_8_String
                (if Is_Snippet then Encode_String (Text) else Text);
            Error         : VSS.Strings.Virtual_String;
            --  Use the destination document's base name to honour its
            --  source-specific layout and keyword casing options.
            Configuration :
              constant Langkit_Support
                         .Generic_API
                         .Unparsing
                         .Unparsing_Configuration :=
                Context.Get_Unparsing_Configuration
                  (Format_Options  => Context.Get_Format_Options,
                   Source_Filename =>
                     Context.URI_To_File (URI).Display_Base_Name,
                   Error           => Error);
         begin
            --  The loader has logged the diagnostics. Keep the generated
            --  snippet intact when its requested layout cannot be loaded.
            if not Error.Is_Empty then
               return;
            end if;

            --  LAL keeps a unit's parsing rule, so use one unit per rule.
            Tmp_Unit :=
              Libadalang.Analysis.Get_From_Buffer
                (Context  => Context.Snippet_Context,
                 Filename => Rule'Image,
                 Buffer   => Full,
                 Rule     => Rule);
            Output :=
              Gnatformat.Formatting.Format
                (Unit           => Tmp_Unit,
                 Format_Options => Context.Get_Format_Options,
                 Configuration  => Configuration);

         exception
            when E : others =>
               --  Failed to pretty print the snippet, keep the previous
               --  value.
               Context.Tracer.Trace_Exception (E);
               return;
         end;

         S := VSS.Strings.Conversions.To_Virtual_String (To_String (Output));

         if not S.Is_Empty then
            --  Indent before restoring the placeholder hints. A hint such
            --  as an access-to-procedure type can span several lines. Adding
            --  indentation inside it would change the placeholder text and
            --  make Format_Completion reject the formatting edits.
            S := Post_Pretty_Print (S);
            Formatted := (if Is_Snippet then Decode_String (S) else S);
            Success := True;
         end if;
      end;
   end Format_Snippet;

   -----------------------
   -- Format_Completion --
   -----------------------

   procedure Format_Completion
     (Context    : LSP.Ada_Contexts.Context;
      Document   : not null LSP.Ada_Documents.Document_Access;
      Position   : LSP.Structures.Position;
      Text       : VSS.Strings.Virtual_String;
      Offset     : Natural;
      Is_Snippet : Boolean;
      Qualifier  : VSS.Strings.Virtual_String;
      Edits      : out LSP.Structures.TextEdit_Vector;
      Success    : out Boolean)
   is
      use VSS.Strings;
      use VSS.Strings.Cursors.Iterators.Characters;
      use type Langkit_Support.Slocs.Line_Number;
      use type Langkit_Support.Slocs.Column_Number;
      use type Libadalang.Analysis.Ada_Node;
      use type Libadalang.Common.Ada_Node_Kind_Type;
      use type VSS.Characters.Virtual_Character;

      Placeholder : constant VSS.Regular_Expressions.Regular_Expression :=
        VSS.Regular_Expressions.To_Regular_Expression
          ("\$\{[0-9]+:([^}]*)\}|\$\{[0-9]+\}|\$[0-9]+");
      --  Match ${n:default}, ${n} and $n as generated by our providers.
      --  Group 1 is the default text inserted by the editor; the other forms
      --  insert no text but still mark a boundary between editable literals.

      Formatted : Virtual_String;
      Prefix    : Virtual_String;
      Indent    : Natural := Offset;
      Expected  : Virtual_String;
      Gaps      : LSP.Structures.TextEdit_Vector;
      Sloc      : Langkit_Support.Slocs.Source_Location :=
        Document.To_Source_Location (Position);

      procedure Advance (Value : Virtual_String);
      --  Walk characters and lines in Langkit coordinates. Let the document
      --  convert them to LSP positions, including UTF-16 columns.

      procedure Append_Gap (Old_Text, New_Text : Virtual_String);
      --  Record an editable literal part outside the snippet placeholders.

      procedure Advance (Value : Virtual_String) is
         Line   : VSS.Strings.Line_Iterators.Line_Iterator :=
           Value.At_First_Line
             (Terminators => LSP.Text_Documents.LSP_New_Line_Function_Set);
         Ignore : Boolean
         with Unreferenced;
      begin
         while Line.Has_Element loop
            if Line.Has_Line_Terminator then
               Sloc.Line := Sloc.Line + 1;
               Sloc.Column := 1;

            else
               Sloc.Column :=
                 Sloc.Column
                 + Langkit_Support.Slocs.Column_Number
                     (Line.Element.Character_Length);
            end if;

            Ignore := Line.Forward;
         end loop;
      end Advance;

      procedure Append_Gap (Old_Text, New_Text : Virtual_String) is
         Replacement : constant Virtual_String :=
           (if Gaps.Is_Empty then Qualifier & New_Text else New_Text);
         Old_First   : Character_Iterator := Old_Text.At_First_Character;
         New_First   : Character_Iterator := Replacement.At_First_Character;
         Old_Last    : Character_Iterator := Old_Text.At_Last_Character;
         New_Last    : Character_Iterator := Replacement.At_Last_Character;
         Start       : constant Langkit_Support.Slocs.Source_Location := Sloc;
         Span        : LSP.Structures.A_Range;
         Ignore      : Boolean
         with Unreferenced;
      begin
         --  Keep unchanged text at both boundaries. For example, when ", "
         --  becomes ",\n   ", keep the comma and final space and insert only
         --  "\n  " between them. Deleting the whole gap first would collapse
         --  the neighbouring placeholder marks onto the same position, then
         --  move them into the replacement text when it is inserted.
         while Old_First.Has_Element
           and then New_First.Has_Element
           and then Old_First.Element = New_First.Element
         loop
            Ignore := Old_First.Forward;
            Ignore := New_First.Forward;
         end loop;

         while Old_Last.Has_Element
           and then New_Last.Has_Element
           and then Old_Last.Character_Index >= Old_First.Character_Index
           and then New_Last.Character_Index >= New_First.Character_Index
           and then Old_Last.Element = New_Last.Element
         loop
            Ignore := Old_Last.Backward;
            Ignore := New_Last.Backward;
         end loop;

         Advance (Old_Text.Head_Before (Old_First));
         Span.start := Document.To_LSP_Position (Sloc);
         Sloc := Start;
         Advance (Old_Text.Head_To (Old_Last));
         Span.an_end := Document.To_LSP_Position (Sloc);
         Sloc := Start;
         Advance (Old_Text);
         Expected.Append (Old_Text);
         Gaps.Append
           (LSP.Structures.TextEdit'
              (a_range => Span,
               newText => Replacement.Slice (New_First, New_Last)));
      end Append_Gap;

   begin
      Edits.Clear;

      --  In Pkg.Subprogram, Pkg is the prefix and Subprogram is the selector
      --  (the name after the dot). Completing Pkg.Subp replaces only Subp
      --  with Subprogram and its arguments; Pkg. stays in the document.
      --  Include Pkg. when formatting so continuation lines use Pkg's column,
      --  not Subprogram's column, as their indentation base:
      --
      --     Pkg.Subprogram
      --       (Argument => ...);
      declare
         Node : Libadalang.Analysis.Ada_Node :=
           Document.Get_Node_At (Context, Position);
      begin
         while not Node.Is_Null
           and then not Node.Parent.Is_Null
           and then Node.Parent.Kind = Libadalang.Common.Ada_Dotted_Name
           and then Node.Parent.As_Dotted_Name.F_Suffix.As_Ada_Node = Node
         loop
            Node := Node.Parent;
         end loop;

         if not Node.Is_Null
           and then Node.Kind = Libadalang.Common.Ada_Dotted_Name
         then
            declare
               Start : constant Langkit_Support.Slocs.Source_Location :=
                 Langkit_Support.Slocs.Start_Sloc (Node.Sloc_Range);
            begin
               Prefix :=
                 Document.Slice ((Document.To_LSP_Position (Start), Position));
               if not Prefix.Is_Empty then
                  Indent := Natural (Start.Column) - 1;
               end if;
            end;
         end if;
      end;

      Format_Snippet
        (Context,
         Document.URI,
         Prefix & Text,
         Indent,
         Is_Snippet,
         Formatted,
         Success);

      if not Success then
         return;
      end if;

      Success := False;

      if not Prefix.Is_Empty then
         --  The prefix was included only to provide formatting context.
         --  Remove it from the result so the edits do not insert Pkg. twice.
         if not Formatted.Starts_With (Prefix) then
            return;
         end if;

         declare
            Cursor : Character_Iterator := Formatted.At_First_Character;
            Ignore : Boolean
            with Unreferenced;
         begin
            for J in 1 .. Prefix.Character_Length loop
               Ignore := Cursor.Forward;
            end loop;

            Formatted := Formatted.Tail_From (Cursor);
         end;
      end if;

      if Is_Snippet then
         --  Walk the original and formatted snippets together. Equal
         --  placeholders bound the literal parts that can safely be edited.
         declare
            Old_Cursor : Character_Iterator := Text.At_First_Character;
            New_Cursor : Character_Iterator := Formatted.At_First_Character;
            Ignore     : Boolean
            with Unreferenced;
         begin
            loop
               declare
                  Old_Match :
                    constant VSS
                               .Regular_Expressions
                               .Regular_Expression_Match :=
                      Placeholder.Match (Text, Old_Cursor);
                  New_Match :
                    constant VSS
                               .Regular_Expressions
                               .Regular_Expression_Match :=
                      Placeholder.Match (Formatted, New_Cursor);
               begin
                  if Old_Match.Has_Match /= New_Match.Has_Match then
                     return;
                  end if;

                  exit when not Old_Match.Has_Match;

                  if Old_Match.Captured /= New_Match.Captured then
                     return;
                  end if;

                  declare
                     Old_Last : Character_Iterator :=
                       Text.At_Character (Old_Match.First_Marker);
                     New_Last : Character_Iterator :=
                       Formatted.At_Character (New_Match.First_Marker);
                  begin
                     Ignore := Old_Last.Backward;
                     Ignore := New_Last.Backward;
                     Append_Gap
                       (Text.Slice (Old_Cursor, Old_Last),
                        Formatted.Slice (New_Cursor, New_Last));
                  end;

                  --  Defaults are already present in the editor. Skip them
                  --  when computing edits, even if they are not valid Ada.
                  Expected.Append (Old_Match.Captured (1));
                  Advance (Old_Match.Captured (1));
                  Old_Cursor.Set_At (Old_Match.Last_Marker);
                  New_Cursor.Set_At (New_Match.Last_Marker);
                  Ignore := Old_Cursor.Forward;
                  Ignore := New_Cursor.Forward;
               end;
            end loop;

            Append_Gap
              (Text.Slice (Old_Cursor, Text.At_Last_Character),
               Formatted.Slice (New_Cursor, Formatted.At_Last_Character));
         end;

      else
         Append_Gap (Text, Formatted);
      end if;

      --  A command may arrive after further typing. Never format a different
      --  completion or apply edits based on stale placeholder positions.
      if Document.Slice ((Position, Document.To_LSP_Position (Sloc)))
        /= Expected
      then
         return;
      end if;

      for Gap of Gaps loop
         if Document.Slice (Gap.a_range) /= Gap.newText then
            Edits.Append (Gap);
         end if;
      end loop;

      Success := True;

   exception
      when Constraint_Error =>
         Edits.Clear;
         Success := False;
   end Format_Completion;

   -------------------
   -- Reindent_Line --
   -------------------

   function Reindent_Line
     (Filename   : GNATCOLL.VFS.Virtual_File;
      Line       : VSS.Strings.Virtual_String;
      Options    : Gnatformat.Configuration.Format_Options_Type;
      Pos        : LSP.Structures.Position;
      New_Indent : Natural) return LSP.Structures.TextEdit
   is
      use type VSS.Characters.Virtual_Character;
      use VSS.Strings;

      --  Get the full line because we want to remove its existing blank
      --  characters.
      New_Prefix      : constant Virtual_String :=
        VSS.Strings."*" (Character_Count (New_Indent), ' ');
      Character_It    :
        VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
          Line.Before_First_Character;
      First_Non_Blank : Natural := 0;
   begin
      --  Count the number of Blank characters at the start
      while Character_It.Forward loop
         if Character_It.Element = VSS.Characters.Latin.Space
           or else
             Character_It.Element = VSS.Characters.Latin.Character_Tabulation
         then
            First_Non_Blank := First_Non_Blank + 1;
         else
            exit;
         end if;
      end loop;

      return LSP.Structures.TextEdit'
               (a_range => (Pos, (Pos.line, First_Non_Blank)),
                newText =>
                  Handle_Tabs
                    (Filename => Filename,
                     Options  => Options,
                     S        => New_Prefix));
   end Reindent_Line;

   ------------
   -- Format --
   ------------

   procedure Format
     (Context  : LSP.Ada_Contexts.Context;
      Document : not null LSP.Ada_Documents.Document_Access;
      Options  : Gnatformat.Configuration.Format_Options_Type;
      Success  : out Boolean;
      Response : out LSP.Structures.TextEdit_Vector;
      Error    : out LSP.Errors.ResponseError)
   is
      Error_Message : VSS.Strings.Virtual_String;
   begin
      if Document.Has_Diagnostics (Context) then
         Success := False;
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => Incorrect_Code_Msg);

         return;
      end if;

      --  Layout loading failures are expected errors. Return their complete
      --  diagnostics to the client instead of the generic exception message
      --  used for unexpected formatter failures below.

      Document.Format (Context, Options, Response, Error_Message);
      Success := Error_Message.Is_Empty;

      if not Success then
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => Error_Message);
      end if;

   exception
      when E : others =>
         Context.Tracer.Trace_Exception (E, GNATformat_Exception_Found_Msg);
         Success := False;
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => GNATformat_Exception_Found_Msg);
   end Format;

   ------------------
   -- Range_Format --
   ------------------

   procedure Range_Format
     (Context  : LSP.Ada_Contexts.Context;
      Document : not null LSP.Ada_Documents.Document_Access;
      Span     : LSP.Structures.A_Range;
      Options  : Gnatformat.Configuration.Format_Options_Type;
      Narrow   : Boolean;
      Success  : out Boolean;
      Response : out LSP.Structures.TextEdit_Vector;
      Error    : out LSP.Errors.ResponseError)
   is
      Error_Message : VSS.Strings.Virtual_String;
   begin
      if Document.Has_Diagnostics (Context) then
         Success := False;
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => Incorrect_Code_Msg);

         return;
      end if;

      --  Use the same failure response for full and narrow selections as for
      --  document formatting, preserving all layout loading diagnostics.

      Document.Range_Format
        (Context, Span, Options, Narrow, Response, Error_Message);
      Success := Error_Message.Is_Empty;
      if not Success then
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => Error_Message);
      end if;

   exception
      when E : others =>
         Context.Tracer.Trace_Exception (E, GNATformat_Exception_Found_Msg);
         Success := False;
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => GNATformat_Exception_Found_Msg);
   end Range_Format;

   -------------------------
   -- Narrow_Range_Format --
   -------------------------

   procedure Narrow_Range_Format
     (Unit    : Libadalang.Analysis.Analysis_Unit;
      Span    : Langkit_Support.Slocs.Source_Location_Range;
      Edit    : Gnatformat.Edits.Formatting_Edit_Type;
      Result  : out VSS.Strings.Virtual_String;
      Success : out Boolean)
   is
      use type Langkit_Support.Slocs.Column_Number;
      use type Langkit_Support.Slocs.Source_Location;
      use type Langkit_Support.Token_Data_Handlers.Token_Index;
      use type Libadalang.Common.Token_Reference;
      use all type Langkit_Support.Slocs.Relative_Position;

      UTF_8 : constant Ada.Strings.Unbounded.Unbounded_String :=
        Ada.Strings.Unbounded.To_Unbounded_String ("utf-8");

      function Start_Sloc
        (Span : Langkit_Support.Slocs.Source_Location_Range)
         return Langkit_Support.Slocs.Source_Location
      renames Langkit_Support.Slocs.Start_Sloc;

      function End_Sloc
        (Span : Langkit_Support.Slocs.Source_Location_Range)
         return Langkit_Support.Slocs.Source_Location
      renames Langkit_Support.Slocs.End_Sloc;

      function Sloc_Range
        (Token : Libadalang.Common.Token_Reference)
         return Langkit_Support.Slocs.Source_Location_Range
      is (Libadalang.Common.Sloc_Range (Libadalang.Common.Data (Token)));

      function Start_Sloc
        (Token : Libadalang.Common.Token_Reference)
         return Langkit_Support.Slocs.Source_Location
      is (Start_Sloc (Sloc_Range (Token)));

      function End_Sloc
        (Token : Libadalang.Common.Token_Reference)
         return Langkit_Support.Slocs.Source_Location
      is (End_Sloc (Sloc_Range (Token)));

      function Is_Inside
        (Sloc : Langkit_Support.Slocs.Source_Location;
         Span : Langkit_Support.Slocs.Source_Location_Range) return Boolean
      is (Langkit_Support.Slocs.Compare (Span, Sloc) = Inside);

      function Index
        (Token : Libadalang.Common.Token_Reference)
         return Langkit_Support.Token_Data_Handlers.Token_Index
      is (Libadalang.Common.Index (Libadalang.Common.Data (Token)));

      function Get_Start_Token
        (TDH : Langkit_Support.Token_Data_Handlers.Token_Data_Handler)
         return Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index;
      --  Return the very first (non-trivia) token in TDH

      function Get_First_Token
        (From : Langkit_Support.Slocs.Source_Location)
         return Libadalang.Common.Token_Reference;
      --  Get first (non-trivia) token after From

      function Get_Last_Token
        (To : Langkit_Support.Slocs.Source_Location)
         return Libadalang.Common.Token_Reference;
      --  Get last (non-trivia) token before To

      type Spacing is record
         New_Line_Before : Boolean;
         New_Line_After  : Boolean;
      end record;

      procedure Rewind_To_Begin_Of_Line
        (TDH  : in out Langkit_Support.Token_Data_Handlers.Token_Data_Handler;
         From : in out Positive;
         Pad  : in out Boolean);
      --  Rewind From to the beggining of the line and clean up all chars. This
      --  way we drop extra tokens that gnatformat could put on the same line.
      --  Example:
      --
      --  1 +
      --  2 +   <-- selection is just this line
      --  3;
      --
      --  gnatformat returns `1 + 2 + 3;`  but we change it to `    2 +\n`, so
      --  result is
      --  1 +       <-- kept unformatted (because outside of range)
      --      2 +   <-- indent to position it has in `1 + 2 + 3;`
      --  3;        <-- kept unformatted (because outside of range)
      --
      --  Use extra new line before the first line according to Pad parameter.

      function Has_Comment
        (Token : Libadalang.Common.Token_Reference;
         Sloc  : Langkit_Support.Slocs.Source_Location) return Boolean;
      --  Check is there is a comment between Token and Sloc.

      function Has_Empty_Line
        (Token : Libadalang.Common.Token_Reference;
         Sloc  : Langkit_Support.Slocs.Source_Location) return Boolean;
      --  Check is there is an empty line between Token and Sloc.

      ---------------------
      -- Get_First_Token --
      ---------------------

      function Get_First_Token
        (From : Langkit_Support.Slocs.Source_Location)
         return Libadalang.Common.Token_Reference
      is
         Result : Libadalang.Common.Token_Reference :=
           Unit.Lookup_Token (From);
      begin
         while Result /= Libadalang.Common.No_Token
           and then
             (Libadalang.Common.Is_Trivia (Result)
              or Start_Sloc (Result) < From)
         loop
            Result := Libadalang.Common.Next (@, True);
         end loop;

         return Result;
      end Get_First_Token;

      --------------------
      -- Get_Last_Token --
      --------------------

      function Get_Last_Token
        (To : Langkit_Support.Slocs.Source_Location)
         return Libadalang.Common.Token_Reference
      is
         Result : Libadalang.Common.Token_Reference := Unit.Lookup_Token (To);
      begin
         while Result /= Libadalang.Common.No_Token
           and then
             (Libadalang.Common.Is_Trivia (Result) or End_Sloc (Result) > To)
         loop
            Result := Libadalang.Common.Previous (@, True);
         end loop;

         return Result;
      end Get_Last_Token;

      ---------------------
      -- Get_Start_Token --
      ---------------------

      function Get_Start_Token
        (TDH : Langkit_Support.Token_Data_Handlers.Token_Data_Handler)
         return Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index
      is
         Result : Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index :=
           Langkit_Support.Token_Data_Handlers.First_Token_Or_Trivia (TDH);
      begin
         if Result.Token = Langkit_Support.Token_Data_Handlers.No_Token_Index
         then
            Result := Langkit_Support.Token_Data_Handlers.Next (@, TDH, True);
         end if;

         return Result;
      end Get_Start_Token;

      --------------------
      -- Has_Empty_Line --
      --------------------

      function Has_Empty_Line
        (Token : Libadalang.Common.Token_Reference;
         Sloc  : Langkit_Support.Slocs.Source_Location) return Boolean
      is
         use type Langkit_Support.Slocs.Line_Number;
         Forward : constant Boolean := Start_Sloc (Token) < Sloc;
      begin
         if Forward then
            --  Check at least one line after Token
            return Start_Sloc (Token).Line + 1 < Sloc.Line;
         else
            --  Check at least one line before Token
            return Start_Sloc (Token).Line /= Sloc.Line;
         end if;
      end Has_Empty_Line;

      -----------------
      -- Has_Comment --
      -----------------

      function Has_Comment
        (Token : Libadalang.Common.Token_Reference;
         Sloc  : Langkit_Support.Slocs.Source_Location) return Boolean
      is
         use all type Libadalang.Common.Token_Kind;

         function Kind
           (Token : Libadalang.Common.Token_Reference)
            return Libadalang.Common.Token_Kind
         is (Libadalang.Common.Kind (Libadalang.Common.Data (Token)));

         Next    : Libadalang.Common.Token_Reference := Token;
         Forward : constant Boolean := Start_Sloc (Token) < Sloc;
      begin
         if Forward then
            while Next /= Libadalang.Common.No_Token
              and then Start_Sloc (Next) < Sloc
            loop
               if Kind (Next) = Ada_Comment then
                  return True;
               end if;

               Next := Libadalang.Common.Next (Next);
            end loop;
         else
            while Next /= Libadalang.Common.No_Token
              and then Start_Sloc (Next) > Sloc
            loop
               if Kind (Next) = Ada_Comment then
                  return True;
               end if;

               Next := Libadalang.Common.Previous (Next);
            end loop;
         end if;

         return False;
      end Has_Comment;

      -----------------------------
      -- Rewind_To_Begin_Of_Line --
      -----------------------------

      procedure Rewind_To_Begin_Of_Line
        (TDH  : in out Langkit_Support.Token_Data_Handlers.Token_Data_Handler;
         From : in out Positive;
         Pad  : in out Boolean)
      is
         use all type VSS.Characters.General_Category;

         function Is_New_Line (Item : Wide_Wide_Character) return Boolean
         is (Item
             in Ada.Characters.Wide_Wide_Latin_1.CR
              | Ada.Characters.Wide_Wide_Latin_1.LF);

         function Is_Space (Item : Wide_Wide_Character) return Boolean
         is (VSS.Characters.Get_General_Category
               (VSS.Characters.Virtual_Character'Base (Item))
             = Space_Separator
             or Item = Ada.Characters.Wide_Wide_Latin_1.HT);

      begin
         for J in reverse TDH.Source_First .. From - 1 loop
            exit when Is_New_Line (TDH.Source_Buffer (J));

            TDH.Source_Buffer (J) := (if Is_Space (@) then @ else ' ');
            --  replace any non-space character by space
            From := J;
         end loop;

         if Pad and From > TDH.Source_First then
            From := @ - 1;
            TDH.Source_Buffer (From) := Ada.Characters.Wide_Wide_Latin_1.LF;
            Pad := False;
         end if;
      end Rewind_To_Begin_Of_Line;

      package Origin is
         --  Values related to text before formatting

         Start_Token : constant Libadalang.Common.Token_Reference :=
           Edit.Formatted_Node.Token_Start;
         --  The first (non-trivia) token returned by gnatformat

         From : constant Langkit_Support.Slocs.Source_Location :=
           Start_Sloc (Span);
         --  Beginning of formatted range

         To : constant Langkit_Support.Slocs.Source_Location :=
           End_Sloc (Span);
         --  End of formatted range

         First_Token : constant Libadalang.Common.Token_Reference :=
           Get_First_Token (From);
         --  The first (non-trivia) token of formatted range

         Last_Token : constant Libadalang.Common.Token_Reference :=
           Get_Last_Token (To);
         --  The last (non-trivia) token of formatted range
      end Origin;

      package Fix is
         --  Values related to text after formatting (fix)

         TDH : Langkit_Support.Token_Data_Handlers.Token_Data_Handler;
         --  Token Data Handler

         Start_Token :
           Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index;
         --  The first (non-trivia) token returned by gnatformat

         First_Token :
           Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index;
         --  The first (non-trivia) token of formatted range

         From : Positive;
         --  Beginning of formatted range (position in bytes?)

         Last_Token :
           Langkit_Support.Token_Data_Handlers.Token_Or_Trivia_Index;
         --  The last (non-trivia) token of formatted range

         To : Natural;
         --  End of formatted range (position in bytes?)
      end Fix;

      Padding : Spacing :=
        (New_Line_Before =>
           Has_Empty_Line (Origin.First_Token, Start_Sloc (Span)),
         New_Line_After  =>
           Has_Empty_Line (Origin.Last_Token, End_Sloc (Span)));

      Ignore : Langkit_Support.Diagnostics.Diagnostics_Vectors.Vector;
   begin
      if Libadalang.Common.No_Token in Origin.First_Token | Origin.Last_Token
        or else not Is_Inside (Start_Sloc (Origin.First_Token), Span)
        or else not Is_Inside (End_Sloc (Origin.Last_Token), Span)
        or else Has_Comment (Origin.First_Token, Start_Sloc (Span))
        or else Has_Comment (Origin.Last_Token, End_Sloc (Span))
        or else Span.Start_Column /= 1
        or else Span.End_Column /= 1
      then
         --  We can't proceed if
         --  * there is no tokens in the range
         --  * there is a comment in the range before the first token or
         --    after the last token, if comment flow is reformated we don't
         --    fine correct line bounds. Example:
         --
         --  -- Comment outside of range.
         --  -- Comment in range.         <--  selection starts at this line
         --  -- null;  --  some code
         --  -- Comment in range.         <--  selection ends at this line
         --  -- Comment outside of range.
         --
         --  if gnatformat returns:
         --  -- Comment outside of range. Comment in range.
         --  -- null;  --  some code
         --  -- Comment in range. Comment outside of range.
         --  The current algorithm can't handle this.

         Success := False;
         return;
      end if;

      Libadalang.Lexer.Extract_Tokens
        (Input       =>
           (Kind     => Langkit_Support.Types.Bytes_Buffer,
            Read_BOM => False,
            Bytes    => Edit.Text_Edit.Text,
            Charset  => UTF_8),
         With_Trivia => False,
         TDH         => Fix.TDH,
         Diagnostics => Ignore);

      Fix.Start_Token := Get_Start_Token (Fix.TDH);

      Fix.First_Token.Token :=
        Fix.Start_Token.Token
        + Index (Origin.First_Token)
        - Index (Origin.Start_Token);

      Fix.Last_Token.Token :=
        Fix.Start_Token.Token
        + Index (Origin.Last_Token)
        - Index (Origin.Start_Token);

      Fix.From :=
        Langkit_Support.Token_Data_Handlers.Get_Token
          (Fix.TDH, Fix.First_Token.Token)
          .Source_First;

      Fix.To :=
        Langkit_Support.Token_Data_Handlers.Get_Token
          (Fix.TDH, Fix.Last_Token.Token)
          .Source_Last;

      Rewind_To_Begin_Of_Line (Fix.TDH, Fix.From, Padding.New_Line_Before);

      Result :=
        VSS.Strings.To_Virtual_String
          (Fix.TDH.Source_Buffer (Fix.From .. Fix.To));

      Result.Append (VSS.Characters.Latin.Line_Feed);

      if Padding.New_Line_Before then
         Result.Prepend (VSS.Characters.Latin.Line_Feed);
      end if;

      if Padding.New_Line_After then
         Result.Append (VSS.Characters.Latin.Line_Feed);
      end if;

      Success := True;
   end Narrow_Range_Format;

   ---------------------
   -- Get_Indentation --
   ---------------------

   function Get_Indentation
     (Filename : GNATCOLL.VFS.Virtual_File;
      Buffer   : VSS.Strings.Virtual_String;
      Span     : LSP.Structures.A_Range;
      Options  : Gnatformat.Configuration.Format_Options_Type)
      return LSP.Formatters.Fallback_Indenter.Indentation_Array
   is
      Indentation      : constant Positive :=
        Gnatformat.Configuration.Get_Indentation
          (Options, Filename.Display_Full_Name);
      Indentation_Cont : constant Positive :=
        Gnatformat.Configuration.Get_Indentation_Continuation
          (Options, Filename.Display_Full_Name);
   begin
      return LSP.Formatters.Fallback_Indenter.Get_Indentation
               (Buffer          =>
                  VSS.Strings.Conversions.To_UTF_8_String (Buffer),
                From            => Span.start.line + 1,
                To              => Span.an_end.line + 1,
                Indent_Level    => Indentation,
                Indent_Continue => Indentation_Cont);
   end Get_Indentation;

   ------------------
   -- Indent_Lines --
   ------------------

   procedure Indent_Lines
     (Tracer   : not null LSP.Tracers.Tracer_Access;
      Filename : GNATCOLL.VFS.Virtual_File;
      Document : LSP.Text_Documents.Text_Document'Class;
      Options  : Gnatformat.Configuration.Format_Options_Type;
      Span     : LSP.Structures.A_Range := LSP.Text_Documents.Empty_Range;
      Success  : out Boolean;
      Response : out LSP.Structures.TextEdit_Vector;
      Error    : out LSP.Errors.ResponseError)
   is
      use LSP.Structures;
      use LSP.Text_Documents;
      use VSS.Strings;

      Actual_Span : constant A_Range :=
        (if Span = Empty_Range
         then ((0, 0), (Integer'Max (Document.Line_Count - 1, 0), 0))
         else Span);
      --  If no span is provided, indent the whole document.

      Buffer : constant VSS.Strings.Virtual_String :=
        (if Span = Empty_Range
         then Document.Text
         else
           Document.Slice
             (((0, 0),
               (Natural'Min
                  (Document.Line_Count - 1, Actual_Span.an_end.line + 1),
                0))));
      --  Get the relevant buffer to indent.
      --  If no span is provided, get the whole document buffer.
      --  Otherwise get the buffer from the start of the document
      --  to the end of the given span.

      Indent_Lines :
        constant LSP.Formatters.Fallback_Indenter.Indentation_Array :=
          Get_Indentation
            (Filename => Filename,
             Buffer   => Buffer,
             Span     => Actual_Span,
             Options  => Options);
      --  Get the indentation levels for each line in the span.

   begin
      Tracer.Trace_Text (Incorrect_Code_Msg & ", using the fallback indenter");
      for Line in Indent_Lines'Range loop
         if Indent_Lines (Line) /= -1 then
            --  Generate a text edit to reindent the line.
            Response.Append
              (Reindent_Line
                 (Filename   => Filename,
                  Line       => Document.Get_Line (Line),
                  Options    => Options,
                  Pos        => (Line, 0),
                  New_Indent => Indent_Lines (Line)));
         end if;
      end loop;
      Success := True;
   exception
      when E : others =>
         Tracer.Trace_Exception (E, Fallback_Exception_Found_Msg);
         Success := False;
         Error :=
           (code    =>
              LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
            message => Fallback_Exception_Found_Msg);
   end Indent_Lines;

   -----------------
   -- Handle_Tabs --
   -----------------

   function Handle_Tabs
     (Filename : GNATCOLL.VFS.Virtual_File;
      Options  : Gnatformat.Configuration.Format_Options_Type;
      S        : VSS.Strings.Virtual_String) return VSS.Strings.Virtual_String
   is
      use Gnatformat.Configuration;
      use type VSS.Characters.Virtual_Character;
      use VSS.Strings;

      Indentation  : constant Character_Count :=
        Character_Count
          (Get_Indentation (Options, Filename.Display_Full_Name));
      Use_Tabs     : constant Boolean :=
        Get_Indentation_Kind (Options, Filename.Display_Full_Name) = Tabs;
      Res          : VSS.Strings.Virtual_String;
      Character_It :
        VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
          S.Before_First_Character;
   begin
      if Use_Tabs then
         declare
            Count_Space : Character_Count := 0;
         begin
            --  Convert spaces to tabs
            while Character_It.Forward loop
               if Character_It.Element = VSS.Characters.Latin.Space then
                  Count_Space := Count_Space + 1;
                  if Count_Space = Indentation then
                     Res.Append (VSS.Characters.Latin.Character_Tabulation);
                     Count_Space := 0;
                  end if;
               else
                  exit;
               end if;
            end loop;

            --  Add the remaining spaces
            if Count_Space > 0 then
               Res.Append (Count_Space * VSS.Characters.Latin.Space);
            end if;

            --  Add the rest of the line
            Res.Append (S.Slice (Character_It, S.At_Last_Character));
         end;
      else
         --  Convert tabs to spaces
         while Character_It.Forward loop
            if Character_It.Element = VSS.Characters.Latin.Character_Tabulation
            then
               Res.Append (Indentation * VSS.Characters.Latin.Space);
            else
               exit;
            end if;
         end loop;

         --  Add the rest of the line
         Res.Append (S.Slice (Character_It, S.At_Last_Character));
      end if;

      return Res;
   end Handle_Tabs;

   ----------------------------
   -- Get_Formatting_Options --
   ----------------------------

   function Get_Formatting_Options
     (Context     : LSP.Ada_Contexts.Context;
      LSP_Options : LSP.Structures.FormattingOptions)
      return Gnatformat.Configuration.Format_Options_Type
   is
      use Gnatformat.Configuration;

      function Get_LSP_Options return Format_Options_Type;

      ---------------------
      -- Get_LSP_Options --
      ---------------------

      function Get_LSP_Options return Format_Options_Type is
         Format_Options_Builder : Format_Options_Builder_Type :=
           Create_Format_Options_Builder;
      begin
         if LSP_Options.tabSize /= 0 then
            --  FormattingOptions is not optional, however in case a client
            --  forgot to set it try to be resilient.
            Format_Options_Builder.With_Indentation (LSP_Options.tabSize);
         end if;
         Format_Options_Builder.With_Indentation_Kind
           ((if LSP_Options.insertSpaces then Spaces else Tabs));

         if LSP_Options.gnatFormatMaxSize.Is_Set then
            Format_Options_Builder.With_Width
              (LSP_Options.gnatFormatMaxSize.Value);
         end if;

         if LSP_Options.gnatFormatContinuationLineIndent.Is_Set then
            Format_Options_Builder.With_Indentation_Continuation
              (LSP_Options.gnatFormatContinuationLineIndent.Value);
         end if;

         if LSP_Options.gnatKeywordCasing.Is_Set then
            case LSP_Options.gnatKeywordCasing.Value is
               when LSP.Enumerations.Keep =>
                  Format_Options_Builder.With_Keyword_Casing (Keep);

               when LSP.Enumerations.Lower =>
                  Format_Options_Builder.With_Keyword_Casing (Lower);

               when LSP.Enumerations.Upper =>
                  Format_Options_Builder.With_Keyword_Casing (Upper);
            end case;
         end if;

         if LSP_Options.gnatIdentifierCasing.Is_Set then
            case LSP_Options.gnatIdentifierCasing.Value is
               when LSP.Enumerations.Keep =>
                  Format_Options_Builder.With_Identifier_Casing (Keep);

               when LSP.Enumerations.Definition =>
                  Format_Options_Builder.With_Identifier_Casing (Definition);

               when LSP.Enumerations.Lower =>
                  Format_Options_Builder.With_Identifier_Casing (Lower);

               when LSP.Enumerations.Upper =>
                  Format_Options_Builder.With_Identifier_Casing (Upper);

               when LSP.Enumerations.Mixed =>
                  Format_Options_Builder.With_Identifier_Casing (Mixed);
            end case;
         end if;

         return Format_Options_Builder.Build;
      end Get_LSP_Options;

      Full_Format_Options : Format_Options_Type := Default_Format_Options;
      --  Start with the default options
   begin
      --  Overwrite is lazy and will not affect options which are not
      --  explicitly defined. By order of precedence use Default then overwrite
      --  it with the LSP options and finally overwrite them with the project
      --  options.
      Full_Format_Options.Overwrite (Get_LSP_Options);
      Full_Format_Options.Overwrite (Context.Get_Format_Options);
      return Full_Format_Options;
   end Get_Formatting_Options;

end LSP.Ada_Handlers.Formatting;
