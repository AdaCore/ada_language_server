------------------------------------------------------------------------------
--                         Language Server Protocol                         --
--                                                                          --
--                     Copyright (C) 2025-2026, AdaCore                     --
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

with Ada.Tags.Generic_Dispatching_Constructor;

with LAL_Refactor;
with VSS.JSON.Streams;
with VSS.Strings.Conversions;

with LSP.Ada_Handlers.Formatting;
with LSP.Ada_Handlers.Refactor.Auto_Import;
with LSP.Enumerations;
with LSP.Structures.LSPAny_Vectors;

package body LSP.Ada_Handlers.Completion_Commands is

   ------------
   -- Create --
   ------------

   overriding function Create
     (Any : not null access LSP.Structures.LSPAny_Vector) return Command
   is
      use VSS.JSON.Streams;
      use VSS.Strings;
      use LSP.Structures.JSON_Event_Vectors;
      use LSP.Structures.LSPAny_Vectors;

      C : Cursor := Any.First;
   begin
      return Self : Command do
         Next (C);
         Next (C);

         while Has_Element (C) and then Element (C).Kind /= End_Object loop
            declare
               Key : constant Virtual_String := Element (C).Key_Name;
            begin
               Next (C);

               if Key = "where" then
                  Self.Where := From_Any (C);

               elsif Key = "text" then
                  Self.Text := Element (C).String_Value;

               elsif Key = "offset" then
                  Self.Offset := From_Any (C);

               elsif Key = "snippet" then
                  Self.Is_Snippet := From_Any (C);

               elsif Key = "autoImport" then
                  --  Keep the existing auto-import argument array intact so
                  --  its own command reader can reconstruct the operation.
                  declare
                     First : constant Positive := To_Index (C);
                  begin
                     Skip_Value (C);

                     for Index in First .. To_Index (C) loop
                        Self.Import_Arguments.Append (Any (Index));
                     end loop;
                  end;

               else
                  Skip_Value (C);
               end if;
            end;

            Next (C);
         end loop;
      end return;
   end Create;

   -------------
   -- Execute --
   -------------

   overriding procedure Execute
     (Self     : Command;
      Handler  : not null access LSP.Ada_Handlers.Message_Handler'Class;
      Response : in out LSP.Structures.LSPAny_Or_Null;
      Error    : in out LSP.Errors.ResponseError_Optional)
   is
      pragma Unreferenced (Response);
      use LSP.Structures;
      use type LSP.Ada_Documents.Document_Access;
      use type LSP.Ada_Context_Sets.Context_Access;

      function Create_Import is new Ada.Tags.Generic_Dispatching_Constructor
        (T           => LSP.Ada_Commands.Command,
         Parameters  => LSP.Structures.LSPAny_Vector,
         Constructor => LSP.Ada_Commands.Create);

      Document                  : constant LSP.Ada_Documents.Document_Access :=
        Handler.Get_Open_Document (Self.Where.textDocument.uri);
      Context                   :
        constant LSP.Ada_Context_Sets.Context_Access :=
          Handler.Get_Best_Context (Self.Where.textDocument.uri);
      Apply                     : ApplyWorkspaceEditParams;
      Imports, Formatting_Edits : TextEdit_Vector;
      Qualifier                 : VSS.Strings.Virtual_String;
      Success                   : Boolean;

      function Is_Qualifier (Edit : TextEdit) return Boolean
      is (Edit.a_range.start = Self.Where.position
          and then Edit.a_range.an_end = Self.Where.position);
      --  Qualification and formatting can both insert at the call's start.
      --  Fold the qualifier into the formatted literal to avoid overlap.

   begin
      Error := (Is_Set => False);

      if Document = null or else Context = null then
         return;
      end if;

      if not Self.Import_Arguments.Is_Empty then
         declare
            Arguments      : aliased LSPAny_Vector := Self.Import_Arguments;
            Import_Command : constant LSP.Ada_Commands.Command'Class :=
              Create_Import
                (Refactor.Auto_Import.Command'Tag, Arguments'Access);
            Import_Edits   : LAL_Refactor.Refactoring_Edits;
         begin
            --  Compute edits only. Executing auto-import here would send an
            --  asynchronous applyEdit and leave formatting with stale ranges.
            Refactor.Refactor
              (Refactor.Command'Class (Import_Command), Handler, Import_Edits);

            if not Import_Edits.Diagnostics.Is_Empty then
               Error :=
                 (True,
                  (code    =>
                     LSP.Enumerations.ErrorCodes
                       (LSP.Enumerations.RequestFailed),
                   message => "Could not auto-import the completion"));
               return;
            end if;

            Apply.edit := Handler.To_Workspace_Edit (Import_Edits);
         end;
      end if;

      --  Collect this document's import edits from either workspace-edit
      --  representation. Keep edits for other documents, and add the combined
      --  import and formatting edits for this document only once below.
      if Apply.edit.changes.Contains (Document.URI) then
         Imports := Apply.edit.changes (Document.URI);
         Apply.edit.changes.Delete (Document.URI);
      end if;

      for Index in reverse 1 .. Apply.edit.documentChanges.Last_Index loop
         declare
            Change : constant documentChanges_OfWorkspaceEdit_Item :=
              Apply.edit.documentChanges (Index);
         begin
            if Change.Kind = Variant_1
              and then Change.Variant_1.textDocument.uri = Document.URI
            then
               for Edit of Change.Variant_1.edits loop
                  Imports.Append
                    (if Edit.Is_TextEdit
                     then Edit.TextEdit
                     else TextEdit (Edit.AnnotatedTextEdit));
               end loop;

               Apply.edit.documentChanges.Delete (Index);
            end if;
         end;
      end loop;

      for Edit of Imports loop
         if Is_Qualifier (Edit) then
            Qualifier.Append (Edit.newText);
         end if;
      end loop;

      LSP.Ada_Handlers.Formatting.Format_Completion
        (Context    => Context.all,
         Document   => Document,
         Position   => Self.Where.position,
         Text       => Self.Text,
         Offset     => Self.Offset,
         Is_Snippet => Self.Is_Snippet,
         Qualifier  => Qualifier,
         Edits      => Formatting_Edits,
         Success    => Success);

      if Success and then not Qualifier.Is_Empty then
         --  The formatted literal now includes the qualifier. On formatting
         --  failure, keep the original import and qualification edits instead.
         for Index in reverse 1 .. Imports.Last_Index loop
            if Is_Qualifier (Imports (Index)) then
               Imports.Delete (Index);
            end if;
         end loop;
      end if;

      Imports.Append_Vector (Formatting_Edits);

      if not Imports.Is_Empty then
         Handler.Append_Text_Edits (Apply.edit, Document.URI, Imports);
      end if;

      if not Apply.edit.changes.Is_Empty
        or else not Apply.edit.documentChanges.Is_Empty
      then
         Apply.label := "Complete and format";
         Handler.Sender.On_ApplyEdit_Request
           (Handler.Server.Allocate_Request_Id, Apply);
      end if;
   end Execute;

   --------------------
   -- To_LSP_Command --
   --------------------

   function To_LSP_Command
     (Where       : LSP.Structures.TextDocumentPositionParams;
      Text        : VSS.Strings.Virtual_String;
      Offset      : Natural;
      Is_Snippet  : Boolean;
      Auto_Import : LSP.Structures.Command_Optional)
      return LSP.Structures.Command
   is
      use VSS.JSON.Streams;
      use LSP.Structures.LSPAny_Vectors;
      Args : LSP.Structures.LSPAny_Vector;
   begin
      Args.Append (JSON_Stream_Element'(Kind => Start_Array));
      Args.Append (JSON_Stream_Element'(Kind => Start_Object));
      Add_Key ("where", Args);
      To_Any (Where, Args);
      Add_Key ("text", Args);
      To_Any (Text, Args);
      Add_Key ("offset", Args);
      To_Any (Offset, Args);
      Add_Key ("snippet", Args);
      To_Any (Is_Snippet, Args);

      if Auto_Import.Is_Set then
         Add_Key ("autoImport", Args);
         Args.Append_Vector (Auto_Import.Value.arguments);
      end if;

      Args.Append (JSON_Stream_Element'(Kind => End_Object));
      Args.Append (JSON_Stream_Element'(Kind => End_Array));

      return
        (title     => "Complete and format",
         command   =>
           VSS.Strings.Conversions.To_Virtual_String (Command'External_Tag),
         arguments => Args);
   end To_LSP_Command;
end LSP.Ada_Handlers.Completion_Commands;
