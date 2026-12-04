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

with Ada.Characters.Latin_1;
with Ada.Strings.Unbounded;
with Ada.Strings.UTF_Encoding;
with Ada.Tags;
with Ada.Unchecked_Deallocation;

with GNAT.OS_Lib;

with LSP.Ada_Completions.Aggregates;
with LSP.Ada_Indexing;
with LSP.Ada_Semantic_Diagnostics;
with LSP.Env;
with VSS.Characters.Latin;
with VSS.Strings;
with VSS.Strings.Character_Iterators;
with VSS.Strings.Formatters.Integers;
with VSS.Strings.Formatters.Strings;
with VSS.Strings.Templates;

with Laltools.Common;

with Langkit_Support.Text;

with LAL_Refactor.Auto_Import;
with LAL_Refactor.Delete_Entity;
with LAL_Refactor.Extract_Subprogram;
with LAL_Refactor.Extract_Variable;
with LAL_Refactor.Generate_Package;
with LAL_Refactor.Generate_Subprogram;
with LAL_Refactor.Inline_Variable;
with LAL_Refactor.Introduce_Parameter;
with LAL_Refactor.Pull_Up_Declaration;
with LAL_Refactor.Replace_Type;
with LAL_Refactor.Sort_Case;
with LAL_Refactor.Sort_Dependencies;
with LAL_Refactor.Subprogram_Signature.Change_Parameters_Default_Value;
with LAL_Refactor.Subprogram_Signature.Change_Parameters_Type;
with LAL_Refactor.Subprogram_Signature.Remove_Parameter;
with LAL_Refactor.Suppress_Separate;
with LAL_Refactor.Swap_If_Else;

with LSP.Ada_Completions.Aspects;
with LSP.Ada_Completions.Attributes;
with LSP.Ada_Completions.End_Names;
with LSP.Ada_Completions.Keywords;
with LSP.Ada_Completions.Names;
with LSP.Ada_Completions.Parameters;
with LSP.Ada_Completions.Pragmas;
with LSP.Ada_Completions.Record_Representation;
with LSP.Ada_Completions.Use_Clauses;
with LSP.Ada_Completions;
with LSP.Ada_Documentation;
with LSP.Ada_Empty_Handlers;
with LSP.Ada_Handlers.Alire_Diagnostics;
with LSP.Ada_Handlers.Call_Hierarchy;
with LSP.Ada_Handlers.Formatting;
with LSP.Ada_Handlers.Invisibles;
with LSP.Ada_Handlers.Locations;
with LSP.Ada_Handlers.Named_Parameters_Commands;
with LSP.Ada_Handlers.Project_Diagnostics;
with LSP.Ada_Handlers.Project_Loading;
with LSP.Ada_Handlers.Refactor.Add_Parameter;
with LSP.Ada_Handlers.Refactor.Change_Parameter_Mode;
with LSP.Ada_Handlers.Refactor.Change_Parameters_Default_Value;
with LSP.Ada_Handlers.Refactor.Change_Parameters_Type;
with LSP.Ada_Handlers.Refactor.Delete_Entity;
with LSP.Ada_Handlers.Refactor.Extract_Subprogram;
with LSP.Ada_Handlers.Refactor.Extract_Variable;
with LSP.Ada_Handlers.Refactor.Generate_Package;
with LSP.Ada_Handlers.Refactor.Generate_Subprogram;
with LSP.Ada_Handlers.Refactor.Auto_Import;
with LSP.Ada_Handlers.Refactor.Inline_Variable;
with LSP.Ada_Handlers.Refactor.Introduce_Parameter;
with LSP.Ada_Handlers.Refactor.Move_Parameter;
with LSP.Ada_Handlers.Refactor.Pull_Up_Declaration;
with LSP.Ada_Handlers.Refactor.Remove_Parameter;
with LSP.Ada_Handlers.Refactor.Replace_Type;
with LSP.Ada_Handlers.Refactor.Sort_Case;
with LSP.Ada_Handlers.Refactor.Sort_Dependencies;
with LSP.Ada_Handlers.Refactor.Suppress_Seperate;
with LSP.Ada_Handlers.Refactor.Swap_If_Else;
with LSP.Ada_Handlers.Renaming;
with LSP.Ada_Handlers.Symbols;
with LSP.Ada_Commands;
with LSP.Client_Side_File_Monitors;
with LSP.Errors;
with LSP.Formatters.Texts;
with LSP.Generic_Cancel_Check;
with LSP.GNATCOLL_Tracers.Handle;
with LSP.Search;
with LSP.Servers.FS_Watch;
with LSP.Structures.LSPAny_Vectors;
with LSP.Utils;

package body LSP.Ada_Handlers is

   Tracer_Config : constant LSP.GNATCOLL_Tracers.Tracer :=
     LSP.GNATCOLL_Tracers.Create ("ALS.CONFIG", GNATCOLL.Traces.On);

   pragma Style_Checks ("o");  --  check subprogram bodies in alphabetical ordr

   subtype AlsReferenceKind_Array is LSP.Structures.AlsReferenceKind_Set;

   function Is_Parent return AlsReferenceKind_Array
   is ([LSP.Enumerations.parent => True,
        others                  => False]);

   function Is_Child return AlsReferenceKind_Array
   is ([LSP.Enumerations.child => True,
        others                 => False]);

   procedure Clean_Diagnostics
     (Self     : in out Message_Handler'Class;
      Document : not null LSP.Ada_Documents.Document_Access);
   --  Clean diagnostics up for the document

   function To_DocumentUri
     (X : LSP.Structures.URI) return LSP.Structures.DocumentUri
   is (VSS.Strings.Virtual_String (X) with null record);

   procedure Log_Method_In
     (Self : in out Message_Handler;
      Name : String);

   procedure Log_Method_Out
     (Self : in out Message_Handler;
      Name : String);
   --  Save method in/out in a log file

   function Resolve_Name
     (Self      : in out Message_Handler;
      Id        : LSP.Structures.Integer_Or_Virtual_String;
      Context   : in out LSP.Ada_Contexts.Context;
      Name_Node : Libadalang.Analysis.Name;
      Imprecise : out Boolean) return Libadalang.Analysis.Defining_Name;
   --  Toplayer Resolve_Name based on Laltools.Common.Resolve_Name.
   --  This function is handling Imprecise and Error results during Nameres by
   --  logging them and generating Diagnostics if needed.

   function From_LSP_Range
     (Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : LSP.Structures.A_Range)
      return Langkit_Support.Slocs.Source_Location_Range;

   function To_LSP_Range
     (Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : Langkit_Support.Slocs.Source_Location_Range)
      return LSP.Structures.A_Range;

   function To_LSP_Range
     (Self : in out Message_Handler'Class;
      Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : Langkit_Support.Slocs.Source_Location_Range)
      return LSP.Structures.A_Range;

   overriding function To_LSP_Range
     (Self : in out Message_Handler;
      Node : Libadalang.Analysis.Ada_Node'Class) return LSP.Structures.A_Range
   is (Self.To_LSP_Range (Node.Unit, Node.Sloc_Range));

   overriding function Get_Node_At
     (Self    : in out Message_Handler;
      Context : LSP.Ada_Contexts.Context;
      Value   : LSP.Structures.TextDocumentPositionParams'Class)
      return Libadalang.Analysis.Ada_Node
   is (LSP.Ada_Handlers.Locations.Get_Node_At (Self, Context, Value));

   function Project_Predefined_Units
     (Self    : in out Message_Handler;
      Context : LSP.Ada_Contexts.Context)
      return Libadalang.Analysis.Analysis_Unit_Array;

   ----------------------------------
   -- Ada_File_Diagnostics_Enabled --
   ----------------------------------

   function Ada_File_Diagnostics_Enabled
     (Self : Message_Handler'Class) return Boolean is
   begin
      return Self.Configuration.Ada_File_Diagnostics_Enabled;
   end Ada_File_Diagnostics_Enabled;

   ---------------------------
   -- All_Source_Extensions --
   ---------------------------

   function All_Source_Extensions
     (Self : Message_Handler'Class) return LSP.Ada_File_Sets.Extension_Sets.Set
   is
      Result : LSP.Ada_File_Sets.Extension_Sets.Set;
   begin
      for Context of Self.Contexts.Each_Context loop
         for Ext of Context.List_Source_Extensions loop
            Result.Include (Ext);
         end loop;
      end loop;

      return Result;
   end All_Source_Extensions;

   -----------------------------
   -- Allocate_Progress_Token --
   -----------------------------

   function Allocate_Progress_Token
     (Self      : in out Message_Handler'Class;
      Operation : VSS.Strings.Virtual_String)
      return LSP.Structures.ProgressToken
   is
      Token_Template : VSS.Strings.Templates.Virtual_String_Template :=
        "ada_ls-{}-{}-{}";

   begin
      Self.Token_Id := Self.Token_Id + 1;
      --  Generate an identifier that has little risk of collision with
      --  other language servers, or other occurrences of this server.
      --  (There is still a very small risk of collision with PID recyclings,
      --  but the consequences are acceptable.)

      return
        (Is_Integer     => False,
         Virtual_String =>
           Token_Template.Format
             (VSS.Strings.Formatters.Integers.Image
                (GNAT.OS_Lib.Pid_To_Integer (GNAT.OS_Lib.Current_Process_Id)),
              VSS.Strings.Formatters.Strings.Image (Operation),
              VSS.Strings.Formatters.Integers.Image (Self.Token_Id)));
   end Allocate_Progress_Token;

   ---------------------
   -- Append_Location --
   ---------------------

   overriding procedure Append_Location
     (Self    : in out Message_Handler;
      Context : in out LSP.Ada_Contexts.Context;
      Result  : in out LSP.Structures.Location_Vector;
      Filter  : in out LSP.File_Source_Locations.File_Source_Location_Sets.Set;
      Node    : Libadalang.Analysis.Ada_Node'Class;
      Kinds   : LSP.Structures.AlsReferenceKind_Set := LSP.Constants.Empty)
   is
      Span : constant LSP.File_Source_Locations.File_Source_Location :=
        LSP.File_Source_Locations.To_File_Source_Location (Node);
   begin
      if not LSP.Utils.Is_Synthetic (Node) and then not Filter.Contains (Span)
      then
         Result.Append
           (Context.To_LSP_Location
              (File  => Node.Unit.Get_Filename,
               Span  => Self.To_LSP_Range (Node),
               Kinds => Kinds));

         Filter.Insert (Span);
      end if;
   end Append_Location;

   -----------------------
   -- Append_Text_Edits --
   -----------------------

   procedure Append_Text_Edits
     (Self       : in out Message_Handler'Class;
      Edit       : in out LSP.Structures.WorkspaceEdit;
      URI        : LSP.Structures.DocumentUri;
      Text_Edits : LSP.Structures.TextEdit_Vector;
      Annotation : LSP.Structures.ChangeAnnotationIdentifier_Optional :=
        (Is_Set => False))
   is
      use LSP.Structures;
   begin
      if Self.Client.Versioned_Documents then
         declare
            Change : TextDocumentEdit :=
              (textDocument => Self.Get_Open_Document_Version (URI),
               edits        => <>);
         begin
            Change.edits.Reserve_Capacity (Text_Edits.Capacity);

            for Item of Text_Edits loop
               Change.edits.Append
                 (if Annotation.Is_Set
                  then
                    TextEdit_Or_AnnotatedTextEdit'
                      (Is_TextEdit       => False,
                       AnnotatedTextEdit =>
                         (Item with annotationId => Annotation.Value))
                  else
                    TextEdit_Or_AnnotatedTextEdit'
                      (Is_TextEdit => True,
                       TextEdit    => Item));
            end loop;

            Edit.documentChanges.Append
              (documentChanges_OfWorkspaceEdit_Item'
                 (Kind      => Variant_1,
                  Variant_1 => Change));
         end;
      else
         Edit.changes.Insert (URI, Text_Edits);
      end if;
   end Append_Text_Edits;

   -----------------------
   -- Clean_Diagnostics --
   -----------------------

   procedure Clean_Diagnostics
     (Self     : in out Message_Handler'Class;
      Document : not null LSP.Ada_Documents.Document_Access)
   is
      Diag : LSP.Structures.PublishDiagnosticsParams;
   begin
      if Self.Configuration.Ada_File_Diagnostics_Enabled
        or else Self.Configuration.Source_Info_Diagnostics_Enabled
        or else Self.Configuration.Project_Diagnostics_Enabled
        or else Self.Configuration.Semantic_Diagnostics_Enabled
      then
         Diag.uri := Document.URI;
         Self.Sender.On_PublishDiagnostics_Notification (Diag);
      end if;
   end Clean_Diagnostics;

   -----------------------
   -- Contexts_For_File --
   -----------------------

   overriding function Contexts_For_File
     (Self : Message_Handler;
      File : GNATCOLL.VFS.Virtual_File)
      return LSP.Ada_Context_Sets.Context_Lists.List
   is
      Is_Runtime_File : constant Boolean :=
        Self.Project_Predefined_Sources.Contains (File);
      --  Check if the given file belongs to the runtime.

      function Is_A_Source (Self : LSP.Ada_Contexts.Context) return Boolean
      is (not Self.Is_Fallback_Context
          and then (Is_Runtime_File or else Self.Is_Part_Of_Project (File)));
      --  Return True if File is a source of the project held by Context
      --  Avoid considering runtime files as sources and the fallback context,
      --  if there is no context available for this file then we will still
      --  use the fallback later.

      Contexts : constant LSP.Ada_Context_Sets.Context_Lists.List :=
        (Self.Contexts.Each_Context (Is_A_Source'Unrestricted_Access));
      --  Get the list of contexts that know the given file.

   begin
      --  The file does not exist on disk or does not belong to any project's
      --  subtree context: in that case return the fallback context, if any.
      if not File.Is_Regular_File or else Contexts.Is_Empty then
         declare
            use LSP.Ada_Context_Sets;
            Fallback_Context : constant Context_Access :=
              Self.Contexts.Get_Best_Context
                (Self.To_URI (File.Display_Full_Name));
         begin
            return
              (if Fallback_Context /= null then [Fallback_Context] else []);
         end;
      else
         return Contexts;
      end if;
   end Contexts_For_File;

   ---------------------------
   -- Contexts_For_Position --
   ---------------------------

   overriding function Contexts_For_Position
     (Self : in out Message_Handler;
      Pos  : LSP.Structures.TextDocumentPositionParams'Class)
      return LSP.Ada_Context_Sets.Context_Lists.List
   is
      Best_Context : constant LSP.Ada_Context_Sets.Context_Access :=
        Self.Get_Best_Context (Pos.textDocument.uri);
      --  Find a context which can resolved the node at Pos

      Name_Node : constant Libadalang.Analysis.Name :=
        Laltools.Common.Get_Node_As_Name
          (Self.Get_Node_At (Best_Context.all, Pos));
      --  Find the node

      Def_Name : Libadalang.Analysis.Defining_Name;
      Decl     : Libadalang.Analysis.Basic_Decl;
      --  Resolve the node to find the file defining it

      File : GNATCOLL.VFS.Virtual_File := Self.To_File (Pos.textDocument.uri);
      --  In the worst scenario use initial file to filter the contexts

      Ignored : Boolean;
   begin

      if not Name_Node.Is_Null then
         Def_Name :=
           Resolve_Name
             (Self      => Self,
              Id        => (False, "Getting context for Position"),
              Context   => Best_Context.all,
              Name_Node => Name_Node,
              Imprecise => Ignored);

         if not Def_Name.Is_Null then
            --  The decl can be found, use the file where it was defined
            --  to filter the contexts.
            Decl := Def_Name.P_Basic_Decl;
            File := GNATCOLL.VFS.Create_From_UTF8 (Decl.Unit.Get_Filename);
         end if;
      end if;

      return Self.Contexts_For_File (File);
   end Contexts_For_Position;

   ----------------------
   -- Enqueue_Indexing --
   ----------------------

   overriding procedure Enqueue_Indexing
     (Self : in out Message_Handler;
      File : GNATCOLL.VFS.Virtual_File)
   is
      Files : LSP.Ada_Indexing.File_Sets.Set;
   begin
      Files.Include (File);
      LSP.Ada_Indexing.Schedule_Indexing
        (Server          => Self.Server,
         Handler         => Self'Unchecked_Access,
         Configuration   => Self.Configuration,
         Project_Stamp   => Self.Project_Stamp,
         Files           => Files,
         Index_Runtime   => False,
         Report_Progress => False);
   end Enqueue_Indexing;

   -----------------------------------
   -- Enqueue_Semantic_Diagnostics --
   -----------------------------------

   overriding procedure Enqueue_Semantic_Diagnostics
     (Self     : in out Message_Handler;
      Document : LSP.Ada_Documents.Document_Access := null;
      Ranges   : LSP.Structures.Range_Vector := [])
   is
      use type LSP.Ada_Documents.Document_Access;

      procedure Schedule
        (Doc : LSP.Ada_Documents.Document_Access;
         R   : LSP.Structures.Range_Vector := []);
      --  Create and enqueue a semantic diagnostics job for the given
      --  document.
      --  When R is non-empty, this is the "quick" job that gives
      --  fast local feedback.

      procedure Schedule_All_Open
        (Except : LSP.Ada_Documents.Document_Access := null);
      --  Create and enqueue a semantic diagnostics job for all open documents
      --  except for Except if given. This is used after a document change to
      --  give feedback on all the call sites in the project.

      --------------
      -- Schedule --
      --------------

      procedure Schedule
        (Doc : LSP.Ada_Documents.Document_Access;
         R   : LSP.Structures.Range_Vector := []) is
      begin
         LSP.Ada_Semantic_Diagnostics.Schedule_Semantic_Diagnostics_For_Change
           (Server   => Self.Server,
            Handler  => Self'Unchecked_Access,
            Document => Doc,
            Ranges   => R);
      end Schedule;

      -----------------------
      -- Schedule_All_Open --
      -----------------------

      procedure Schedule_All_Open
        (Except : LSP.Ada_Documents.Document_Access := null) is
      begin
         for Cursor in Self.Open_Documents.Iterate loop
            declare
               Doc : constant LSP.Ada_Documents.Document_Access :=
                 LSP.Ada_Documents.Document_Access
                   (Document_Maps.Element (Cursor));
            begin
               if Doc /= Except then
                  Schedule (Doc);
               end if;
            end;
         end loop;
      end Schedule_All_Open;

   begin
      if Document /= null then
         --  Always enqueue a job for the changed document.  When Ranges is
         --  non-empty this is the "quick" job that gives fast local feedback.
         Schedule (Document, Ranges);

         if not Ranges.Is_Empty then
            --  Follow up with a full re-check of the changed document to catch
            --  cross-scope errors (e.g. return-type change that breaks callers
            --  in the same file).
            Schedule (Document);

            --  Also schedule a full re-check of every other open document so
            --  that call-sites in other files report errors too (e.g. changing
            --  a subprogram parameter type).
            Schedule_All_Open (Except => Document);
         end if;
      else
         --  No document is given: this is a global refresh, e.g. after a
         --  configuration change. Enqueue a full re-check for all open
         --  documents.
         Schedule_All_Open;
      end if;
   end Enqueue_Semantic_Diagnostics;

   ----------
   -- Free --
   ----------

   procedure Free (Self : in out Internal_Document_Access) is
      procedure Unchecked_Free is new Ada.Unchecked_Deallocation
        (LSP.Ada_Documents.Document,
         Internal_Document_Access);
   begin
      Self.Cleanup;
      Unchecked_Free (Self);
   end Free;

   --------------------
   -- From_LSP_Range --
   --------------------

   function From_LSP_Range
     (Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : LSP.Structures.A_Range)
      return Langkit_Support.Slocs.Source_Location_Range
   is
      use type Langkit_Support.Slocs.Column_Number;

      Result : Langkit_Support.Slocs.Source_Location_Range :=
        (Start_Line => Positive'Pos (Sloc.start.line + 1),
         End_Line   => Positive'Pos (Sloc.an_end.line + 1),
         others     => 0);
   begin
      declare
         Line : constant VSS.Strings.Virtual_String :=
           VSS.Strings.To_Virtual_String (Unit.Get_Line (Sloc.start.line + 1));

         Cursor : VSS.Strings.Character_Iterators.Character_Iterator :=
           Line.Before_First_Character;

      begin
         while Cursor.Forward
           and then Natural (Cursor.First_UTF16_Offset) <= Sloc.start.character
         loop
            Result.Start_Column := @ + 1;
         end loop;

         if Sloc.start.line = Sloc.an_end.line then

            Result.End_Column := Result.Start_Column;

            while Cursor.Forward
              and then
                Natural (Cursor.First_UTF16_Offset) <= Sloc.an_end.character
            loop
               Result.End_Column := @ + 1;
            end loop;

            return Result;
         end if;
      end;

      declare
         Line : constant VSS.Strings.Virtual_String :=
           VSS.Strings.To_Virtual_String
             (Unit.Get_Line (Sloc.an_end.line + 1));

         Cursor : VSS.Strings.Character_Iterators.Character_Iterator :=
           Line.Before_First_Character;

      begin
         while Cursor.Forward
           and then
             Natural (Cursor.First_UTF16_Offset) <= Sloc.an_end.character
         loop
            Result.End_Column := @ + 1;
         end loop;

         return Result;
      end;
   end From_LSP_Range;

   --------------------
   -- From_LSP_Range --
   --------------------

   overriding function From_LSP_Range
     (Self : in out Message_Handler;
      Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : LSP.Structures.A_Range)
      return Langkit_Support.Slocs.Source_Location_Range
   is
      use type LSP.Ada_Documents.Document_Access;

      URI : constant LSP.Structures.DocumentUri :=
        LSP.Utils.To_URI (Unit.Get_Filename);

      Doc : constant LSP.Ada_Documents.Document_Access :=
        Self.Get_Open_Document (URI);

   begin
      if Doc /= null then
         return Doc.To_Source_Location_Range (Sloc);

      else
         return From_LSP_Range (Unit, Sloc);
      end if;
   end From_LSP_Range;

   -----------------------
   -- Get_Open_Document --
   -----------------------

   overriding function Get_Open_Document
     (Self : in out Message_Handler;
      URI  : LSP.Structures.DocumentUri)
      return LSP.Ada_Documents.Document_Access
   is
      File : constant GNATCOLL.VFS.Virtual_File := Self.To_File (URI);
   begin
      Project_Loading.Ensure_Project_Loaded (Self);

      if Self.Open_Documents.Contains (File) then
         return LSP.Ada_Documents.Document_Access
                  (Self.Open_Documents.Element (File));
      else
         return null;
      end if;
   end Get_Open_Document;

   -----------------------
   -- Get_Project_Stamp --
   -----------------------

   function Get_Project_Stamp
     (Self : Message_Handler'Class) return Project_Stamp
   is (Self.Project_Stamp);

   -------------------------------
   -- Get_Open_Document_Version --
   -------------------------------

   function Get_Open_Document_Version
     (Self : in out Message_Handler;
      URI  : LSP.Structures.DocumentUri)
      return LSP.Structures.OptionalVersionedTextDocumentIdentifier
   is
      use type LSP.Ada_Documents.Document_Access;
      Document : constant LSP.Ada_Documents.Document_Access :=
        Self.Get_Open_Document (URI);

   begin
      --  If the target textDocument hasn't been opened in the editor
      --  then ALS hasn't received an open notification before. Therefore
      --  Target_Text_Document will be null.
      --  In that case, its VersionedTextDocumentIdentifier.version will
      --  be null.

      if Document = null then
         return (URI, LSP.Structures.Integer_Or_Null'(Is_Null => True));

      else
         return Document.Identifier;
      end if;
   end Get_Open_Document_Version;

   ------------------------
   -- Get_Project_Status --
   ------------------------

   function Get_Project_Status
     (Self : Message_Handler'Class)
      return LSP.Ada_Project_Loading.Project_Status_Type
   is (Self.Project_Status);

   ----------------------------
   -- Imprecise_Resolve_Name --
   ----------------------------

   overriding function Imprecise_Resolve_Name
     (Self      : in out Message_Handler;
      Name_Node : Libadalang.Analysis.Name)
      return Libadalang.Analysis.Defining_Name
   is
      Trace : constant GNATCOLL.Traces.Trace_Handle :=
        LSP.GNATCOLL_Tracers.Handle
          (Self.Tracer.all,
           Debug => True);

      Ref_Kind : Libadalang.Common.Ref_Result_Kind;
   begin
      if Name_Node.Is_Null then
         return Libadalang.Analysis.No_Defining_Name;
      end if;

      return Laltools.Common.Resolve_Name
               (Name_Node,
                Trace,
                Ref_Kind => Ref_Kind);
   end Imprecise_Resolve_Name;

   ---------------------------------
   -- Increment_Project_Timestamp --
   ---------------------------------

   overriding procedure Increment_Project_Timestamp
     (Self : in out Message_Handler) is
   begin
      Self.Project_Stamp := Self.Project_Stamp + 1;
   end Increment_Project_Timestamp;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self                     : in out Message_Handler;
      Incremental_Text_Changes : Boolean;
      CLI_Config_File          : GNATCOLL.VFS.Virtual_File :=
        GNATCOLL.VFS.No_File) is
   begin
      Self.Incremental_Text_Changes := Incremental_Text_Changes;
      Self.File_Monitor :=
        new LSP.Servers.FS_Watch.FS_Watch_Monitor (Self.Server);
      Self.Workspace_Diagnostic_Sources :=
        [new LSP.Ada_Handlers.Project_Diagnostics.Diagnostic_Source
               (Self'Unchecked_Access),

         new LSP.Ada_Handlers.Alire_Diagnostics.Diagnostic_Source
               (Self'Unchecked_Access)];

      Self.Load_Config_Files (CLI_Config_File);
   end Initialize;

   ----------------------
   -- Is_Open_Document --
   ----------------------

   function Is_Open_Document
     (Self : Message_Handler;
      File : GNATCOLL.VFS.Virtual_File) return Boolean is
   begin
      return Self.Open_Documents.Contains (File);
   end Is_Open_Document;

   -----------------
   -- Is_Shutdown --
   -----------------

   function Is_Shutdown (Self : Message_Handler'Class) return Boolean
   is (Self.Shutdown);

   -----------------------
   -- Load_Config_Files --
   -----------------------

   procedure Load_Config_Files
     (Self            : in out Message_Handler;
      CLI_Config_File : GNATCOLL.VFS.Virtual_File)
   is
      use LSP.Env;
      use LSP.Utils;

      procedure Logger
        (Messages : VSS.String_Vectors.Virtual_String_Vector;
         File     : GNATCOLL.VFS.Virtual_File);

      ------------
      -- Logger --
      ------------

      procedure Logger
        (Messages : VSS.String_Vectors.Virtual_String_Vector;
         File     : GNATCOLL.VFS.Virtual_File) is
      begin
         Self.Send_Messages
           (Show     => True,
            Messages => Messages,
            Severity => LSP.Enumerations.Warning,
            File     => File);
      end Logger;

      Candidates : constant GNATCOLL.VFS.File_Array :=
        [ALS_User_Config_File, ALS_Workspace_Config_File, CLI_Config_File];

      Config_File_Processed : Boolean;
      New_Configuration     : LSP.Ada_Configurations.Configuration;
   begin
      New_Configuration.Load_From_Files
        (Candidates => Candidates,
         Tracer     => Self.Tracer,
         Processed  => Config_File_Processed,
         Logger     => Logger'Access);

      --  Some old LSP clients fail to send the root directory in the LSP
      --  initialize request, so we set a default here that is later
      --  overwritten if a value is provided in the initialize request.
      --  Prioritize the config file given on the CLI.
      if CLI_Config_File.Is_Regular_File then
         Self.Client.Set_Root_If_Empty
           (To_Virtual_String (CLI_Config_File.Dir));
      elsif ALS_Workspace_Config_File.Is_Regular_File then
         Self.Client.Set_Root_If_Empty
           (To_Virtual_String (ALS_Workspace_Config_File.Get_Parent));
      end if;

      --  Set it as the current configuration.
      --  This will also save it as the initial configuration so that
      --  we can restore individual settings back to the initial state when
      --  'onDidChangeConfiguration' provides null values.
      if Config_File_Processed then
         Self.Set_Configuration (New_Configuration);
      end if;
   end Load_Config_Files;

   -------------------
   -- Log_Method_In --
   -------------------

   procedure Log_Method_In
     (Self : in out Message_Handler;
      Name : String) is
   begin
      Self.Tracer.Trace ("In Message_Handler " & Name);
   end Log_Method_In;

   --------------------
   -- Log_Method_Out --
   --------------------

   procedure Log_Method_Out
     (Self : in out Message_Handler;
      Name : String) is
   begin
      Self.Tracer.Trace ("Out Message_Handler " & Name);
   end Log_Method_Out;

   -------------------------------
   -- On_AlsCheckSyntax_Request --
   -------------------------------

   overriding procedure On_AlsCheckSyntax_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.AlsCheckSyntaxParams)
   is

      function "+"
        (Item : VSS.Strings.Virtual_String'Class)
         return Ada.Strings.UTF_Encoding.UTF_8_String
      renames VSS.Strings.Conversions.To_UTF_8_String;

      function "+"
        (Item : VSS.Strings.Virtual_String'Class)
         return Ada.Strings.Unbounded.Unbounded_String
      renames VSS.Strings.Conversions.To_Unbounded_UTF_8_String;

      Response : LSP.Structures.AlsCheckSyntaxResult;

      Invalid_Rule_Error_Message : constant VSS.Strings.Virtual_String :=
        "Error parsing the grammar rules for the syntax check";

      Rules : Laltools.Common.Grammar_Rule_Vector;

   begin
      --  The input cannot be empty and only needs to be valid against one of
      --  the rules.

      if Value.rules.Length = 0 then
         --  We need at least one rule in order to validate the input

         Self.Sender.On_Error_Response
           (Id, (LSP.Enumerations.InvalidParams, "Rule list is empty"));

         return;
      elsif Value.input.Is_Empty then

         Response.diagnostic := "Invalid Syntax";
         Self.Sender.On_AlsCheckSyntax_Response (Id, Response);

         return;
      end if;

      for Rule of Value.rules loop
         begin
            --  A Constraint_Error can be raised here is an invalid rule is
            --  received in the request parameters.
            Rules.Append (Libadalang.Common.Grammar_Rule'Value (+Rule));
         exception
            when Constraint_Error =>
               Self.Sender.On_Error_Response
                 (Id,
                  (LSP.Enumerations.InvalidParams,
                   Invalid_Rule_Error_Message));

               return;
         end;
      end loop;

      if not Laltools.Common.Validate_Syntax (+Value.input, Rules) then
         Response.diagnostic := "Invalid Syntax";
      end if;

      Self.Sender.On_AlsCheckSyntax_Response (Id, Response);
   end On_AlsCheckSyntax_Request;

   ---------------------------
   -- On_CodeAction_Request --
   ---------------------------

   overriding procedure On_CodeAction_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CodeActionParams)
   is

      use Libadalang.Common;

      procedure Analyse_In_Context
        (Context  : LSP.Ada_Context_Sets.Context_Access;
         Document : LSP.Ada_Documents.Document_Access;
         Result   : out LSP.Structures.Command_Or_CodeAction_Vector;
         Found    : in out Boolean);
      --  Perform refactoring ananlysis given Document in the Context.
      --  Return Found = True if some refactoring is possible. Populate
      --  Result with Code_Actions in this case.

      function Has_Assoc_Without_Designator
        (Node : Libadalang.Analysis.Basic_Assoc_List) return Boolean;
      --  Check if Node is Basic_Assoc_List that contains at least one
      --  ParamAssoc without a designator.

      procedure Analyse_Node
        (Context  : LSP.Ada_Context_Sets.Context_Access;
         Document : LSP.Ada_Documents.Document_Access;
         Node     : Libadalang.Analysis.Ada_Node;
         Result   : out LSP.Structures.Command_Or_CodeAction_Vector;
         Found    : in out Boolean);
      --  Look for a possible refactoring in given Node.
      --  Return Found = True if some refactoring is possible. Populate
      --  Result with Code_Actions in this case. Return Done = True if no
      --  further analysis is needed.

      ------------------------
      -- Analyse_In_Context --
      ------------------------

      procedure Analyse_In_Context
        (Context  : LSP.Ada_Context_Sets.Context_Access;
         Document : LSP.Ada_Documents.Document_Access;
         Result   : out LSP.Structures.Command_Or_CodeAction_Vector;
         Found    : in out Boolean)
      is
         Node : constant Libadalang.Analysis.Ada_Node :=
           Document.Get_Node_At (Context.all, Value.a_range.start);
      begin
         if Node.Is_Null then
            Found := False;
            return;
         end if;

         Analyse_Node (Context, Document, Node, Result, Found);
      end Analyse_In_Context;

      ------------------
      -- Analyse_Node --
      ------------------

      procedure Analyse_Node
        (Context  : LSP.Ada_Context_Sets.Context_Access;
         Document : LSP.Ada_Documents.Document_Access;
         Node     : Libadalang.Analysis.Ada_Node;
         Result   : out LSP.Structures.Command_Or_CodeAction_Vector;
         Found    : in out Boolean)
      is
         procedure Change_Parameters_Type_Code_Action;
         --  Checks if the Change Parameters Type refactoring tool is avaiable,
         --  and if so, appends a Code Action with its Command.

         procedure Change_Parameters_Default_Value_Code_Action;
         --  Checks if the Change Parameters Default Value refactoring tool is
         --  avaiable, and if so, appends a Code Action with its Command.

         procedure Delete_Entity_Code_Action;
         --  Checks if the Delete Entity refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Extract_Subprogram_Code_Action;
         --  Checks if the Extract Subprogram refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Extract_Variable_Code_Action;
         --  Checks if the Extract Variable refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Generate_Package_Code_Action;
         --  Checks if the Generate Package refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Generate_Subprogram_Code_Action;
         --  Checks if the Generate Subprogram refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Introduce_Parameter_Code_Action;
         --  Checks if the Introduce Parameter refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Import_Package_Code_Action;
         --  Checks if the Import Package code assist is available,
         --  and if so, appends a Code Aciton with its Command.

         procedure Named_Parameters_Code_Action;
         --  Checks if the Named Parameters refactoring is available, and if
         --  so, appends a Code Action with its Command.

         procedure Pull_Up_Declaration_Code_Action;
         --  Checks if the Pull Up Declaration refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Replace_Type_Code_Action;
         --  Checks if the Replace Type refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Sort_Case_Action;
         --  Checks if the Sort Case refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Sort_Dependencies_Code_Action;
         --  Checks if the Sort Dependencies refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Swap_If_Not_Code_Action;
         --  Checks if the Swap_If_Not refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         procedure Inline_Variable_Action;
         --  Checks if the Inline_Variable refactoring tool is available,
         --  and if so, appends a Code Action with its Command.

         -------------------------------------------------
         -- Change_Parameters_Default_Value_Code_Action --
         -------------------------------------------------

         procedure Change_Parameters_Default_Value_Code_Action is
            use Langkit_Support.Slocs;
            use LAL_Refactor
                  .Subprogram_Signature
                  .Change_Parameters_Default_Value;
            use LSP.Ada_Handlers.Refactor.Change_Parameters_Default_Value;

            Span : constant Source_Location_Range :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Langkit_Support.Slocs.Line_Number (Value.a_range.an_end.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1,
               Column_Number (Value.a_range.an_end.character) + 1);

            Change_Parameters_Default_Value_Command : Command;

         begin
            if Is_Change_Parameters_Default_Value_Available
                 (Unit                             => Node.Unit,
                  Parameters_Source_Location_Range => Span)
            then
               Change_Parameters_Default_Value_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)));

               Found := True;
            end if;
         end Change_Parameters_Default_Value_Code_Action;

         ----------------------------------------
         -- Change_Parameters_Type_Code_Action --
         ----------------------------------------

         procedure Change_Parameters_Type_Code_Action is
            use Langkit_Support.Slocs;
            use LAL_Refactor.Subprogram_Signature.Change_Parameters_Type;
            use LSP.Ada_Handlers.Refactor.Change_Parameters_Type;

            Span : constant Source_Location_Range :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Langkit_Support.Slocs.Line_Number (Value.a_range.an_end.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1,
               Column_Number (Value.a_range.an_end.character) + 1);

            Syntax_Rules : Laltools.Common.Grammar_Rule_Vector;

            Change_Parameters_Type_Command : Command;

         begin
            if Is_Change_Parameters_Type_Available
                 (Unit                             => Node.Unit,
                  Parameters_Source_Location_Range => Span,
                  New_Parameter_Syntax_Rules       => Syntax_Rules)
            then
               Change_Parameters_Type_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)),
                  Syntax_Rules    => Syntax_Rules);

               Found := True;
            end if;
         end Change_Parameters_Type_Code_Action;

         -------------------------------
         -- Delete_Entity_Code_Action --
         -------------------------------

         procedure Delete_Entity_Code_Action is
            use Langkit_Support.Slocs;
            use Libadalang.Analysis;
            use LAL_Refactor.Delete_Entity;
            use LSP.Ada_Handlers.Refactor.Delete_Entity;
            use LSP.Structures;

            --  This code action is not available when a range of text is
            --  selected.

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
            Location        : constant Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Delete_Entity_Command :
              LSP.Ada_Handlers.Refactor.Delete_Entity.Command;

         begin
            if Single_Location
              and then Is_Delete_Entity_Available (Node.Unit, Location)
            then
               Delete_Entity_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)));

               Found := True;
            end if;
         end Delete_Entity_Code_Action;

         ------------------------------------
         -- Extract_Subprogram_Code_Action --
         ------------------------------------

         procedure Extract_Subprogram_Code_Action is
            use LSP.Ada_Handlers.Refactor.Extract_Subprogram;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Extract_Subprogram;
            use type LSP.Structures.Position;

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;

            Section_To_Extract_SLOC : constant Source_Location_Range :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Langkit_Support.Slocs.Line_Number (Value.a_range.an_end.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1,
               Column_Number (Value.a_range.an_end.character) + 1);

            Available_Subprogram_Kinds : Available_Subprogram_Kinds_Type;

            Extract_Subprogram_Command : Command;

         begin
            if not Single_Location then
               if Is_Extract_Subprogram_Available
                    (Node.Unit,
                     Section_To_Extract_SLOC,
                     Available_Subprogram_Kinds)
               then
                  if Available_Subprogram_Kinds (Ada_Subp_Kind_Procedure) then
                     Extract_Subprogram_Command.Append_Code_Action
                       (Context         => Context,
                        Commands_Vector => Result,
                        Where           =>
                          (Value.textDocument.uri,
                           Value.a_range,
                           LSP.Constants.Empty,
                           (Is_Set => False)),
                        Subprogram_Kind => Ada_Subp_Kind_Procedure);
                  end if;

                  if Available_Subprogram_Kinds (Ada_Subp_Kind_Function) then
                     Extract_Subprogram_Command.Append_Code_Action
                       (Context         => Context,
                        Commands_Vector => Result,
                        Where           =>
                          (Value.textDocument.uri,
                           Value.a_range,
                           LSP.Constants.Empty,
                           (Is_Set => False)),
                        Subprogram_Kind => Ada_Subp_Kind_Function);
                  end if;

                  Found := True;
               end if;
            end if;
         end Extract_Subprogram_Code_Action;

         ------------------------------------
         -- Extract_Variable_Code_Action --
         ------------------------------------

         procedure Extract_Variable_Code_Action is
            use LSP.Ada_Handlers.Refactor.Extract_Variable;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Extract_Variable;
            use type LSP.Structures.Position;

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;

            SLOC : Source_Location_Range :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Langkit_Support.Slocs.Line_Number (Value.a_range.an_end.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1,
               Column_Number (Value.a_range.an_end.character) + 1);

            Extract_Variable_Command : Command;

         begin
            if not Single_Location
              and then Is_Extract_Variable_Available (Node.Unit, SLOC)
            then
               Extract_Variable_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (Value.textDocument.uri,
                     ((Natural (SLOC.Start_Line) - 1,
                       Natural (SLOC.Start_Column) - 1),
                      (Natural (SLOC.End_Line) - 1,
                       Natural (SLOC.End_Column) - 1)),
                     LSP.Constants.Empty,
                     (Is_Set => False)));

               Found := True;
            end if;
         end Extract_Variable_Code_Action;

         -----------------------------------
         -- Generate_Package_Code_Action --
         -----------------------------------

         procedure Generate_Package_Code_Action is
            use Libadalang.Analysis;
            use LAL_Refactor.Generate_Package;
            use LSP.Ada_Handlers.Refactor.Generate_Package;

            use type LSP.Structures.Position;

            Single_Location          : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
            Generate_Package_Command : Command;
            Spec                     : Base_Package_Decl :=
              No_Base_Package_Decl;
         begin
            if Single_Location
              and then Is_Generate_Package_Available (Node, Spec)
            then
               Generate_Package_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Spec_Loc        =>
                    Context.To_LSP_Location
                      (Spec.Unit.Get_Filename, Self.To_LSP_Range (Spec)),
                  New_File        => not Package_Body_Exists (Spec));
               Found := True;
            else
               return;
            end if;
         end Generate_Package_Code_Action;

         -------------------------------------
         -- Generate_Subprogram_Code_Action --
         -------------------------------------

         procedure Generate_Subprogram_Code_Action is
            use LSP.Ada_Handlers.Refactor.Generate_Subprogram;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Generate_Subprogram;
            use type LSP.Structures.Position;
            use Libadalang.Analysis;

            Generate_Subprogram_Command : Command;

            Decl  : Subp_Decl := No_Subp_Decl;
            Where : constant Source_Location :=
              Self.From_LSP_Range (Node.Unit, Value.a_range).Start_Sloc;

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
         begin
            if Single_Location
              and then
                Is_Generate_Subprogram_Available (Node.Unit, Where, Decl)
            then
               Generate_Subprogram_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Subp_Start      =>
                    Context.To_LSP_Location
                      (Decl.Unit.Get_Filename, Self.To_LSP_Range (Decl)),
                  Subp_Type       => Decl.F_Subp_Spec.F_Subp_Kind);
               Found := True;
            else
               return;
            end if;
         end Generate_Subprogram_Code_Action;

         --------------------------------
         -- Import_Package_Code_Action --
         --------------------------------

         procedure Import_Package_Code_Action is
            use Libadalang.Analysis;
            use LAL_Refactor.Auto_Import;
            use LSP.Structures;

            function Units_Provider return Analysis_Unit_Array
            is (Self.Project_Predefined_Units (Context.all)
                & Context.Analysis_Units);
            --  Concatenates user units with predefined units

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;

            Name               : Libadalang.Analysis.Name := No_Name;
            Import_Suggestions : Import_Type_Ordered_Set;
            Current            : Ada_Node :=
              (if Node.Kind in Ada_Dotted_Name_Range
               then Node
               else Node.Parent);

         begin
            if not Single_Location then
               return;
            end if;

            --  With the cursor on Types in "Pkg.Types.", the parent is
            --  "Pkg.Types". Walk up one more level to see the last dot.
            --  Skip auto-import because there is no name after that dot.
            while not Current.Is_Null
              and then Current.Kind in Ada_Dotted_Name_Range
            loop
               if not LSP.Utils.Is_Complete_Name (Current.As_Name) then
                  return;
               end if;

               Current := Current.Parent;
            end loop;

            if not Is_Auto_Import_Available
                     (Unit              => Node.Unit,
                      Location          =>
                        Document.To_Source_Location (Value.a_range.start),
                      Units             => Units_Provider'Access,
                      Name              => Name,
                      Available_Imports => Import_Suggestions)
            then
               return;
            end if;

            declare
               Name_Location : constant LSP.Structures.Location :=
                 LSP.Utils.Get_Node_Location (Name);
            begin
               for Suggestion of Import_Suggestions loop
                  declare
                     Command : LSP.Ada_Handlers.Refactor.Auto_Import.Command;

                  begin
                     Command.Append_Suggestion
                       (Context         => Context,
                        Where           => Name_Location,
                        Commands_Vector => Result,
                        Suggestion      => Suggestion);
                  end;
               end loop;
            end;

            if not Import_Suggestions.Is_Empty then
               Found := True;
            end if;
         end Import_Package_Code_Action;

         ----------------------------
         -- Inline_Variable_Action --
         ----------------------------

         procedure Inline_Variable_Action is
            use LSP.Ada_Handlers.Refactor.Inline_Variable;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Inline_Variable;
            use type LSP.Structures.Position;

            function Analysis_Units
               return Libadalang.Analysis.Analysis_Unit_Array
            is (Context.Analysis_Units);

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
            Location        : constant Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Inliner : Command;

         begin
            if Single_Location then
               if Is_Inline_Variable_Available
                    (Node.Unit, Location, Analysis_Units'Access)
               then
                  Inliner.Append_Code_Action
                    (Context         => Context,
                     Commands_Vector => Result,
                     Where           =>
                       (Value.textDocument.uri,
                        ((Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1),
                         (Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1)),
                        LSP.Constants.Empty,
                        (Is_Set => False)));
                  Found := True;
               end if;
            end if;
         end Inline_Variable_Action;

         -------------------------------------
         -- Introduce_Parameter_Code_Action --
         -------------------------------------

         procedure Introduce_Parameter_Code_Action is
            use Langkit_Support.Slocs;
            use LAL_Refactor.Introduce_Parameter;
            use LSP.Ada_Handlers.Refactor.Introduce_Parameter;

            Span : constant Source_Location_Range :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Langkit_Support.Slocs.Line_Number (Value.a_range.an_end.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1,
               Column_Number (Value.a_range.an_end.character) + 1);

            Introduce_Parameter_Command : Command;

         begin
            if Is_Introduce_Parameter_Available
                 (Unit       => Node.Unit,
                  SLOC_Range => Span)
            then
               Introduce_Parameter_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)));

               Found := True;
            end if;
         end Introduce_Parameter_Code_Action;

         ----------------------------------
         -- Named_Parameters_Code_Action --
         ----------------------------------

         procedure Named_Parameters_Code_Action is
            Aux_Node : Libadalang.Analysis.Ada_Node := Node;
            Done     : Boolean := False;
            --  We propose only one choice of Named_Parameters refactoring per
            --  request. So, if a user clicks on `1` in `A (B (1))` we propose
            --  the refactoring for B (1), but not for A (...) call. We
            --  consider this as better user experience.
            --
            --  This boolean filter to detect such refactoring duplication.

            procedure Append_Command (Node : Libadalang.Analysis.Ada_Node);
            --  Contruct a command and append it to Result

            --------------------
            -- Append_Command --
            --------------------

            procedure Append_Command (Node : Libadalang.Analysis.Ada_Node) is
               use LSP.Ada_Handlers.Named_Parameters_Commands;

               Named_Parameters_Command :
                 LSP.Ada_Handlers.Named_Parameters_Commands.Command;

            begin
               Named_Parameters_Command.Append_Suggestion
                 (Context             => Context,
                  Commands_Vector     => Result,
                  Where               => LSP.Utils.Get_Node_Location (Node),
                  Versioned_Documents => Self.Client.Versioned_Documents);

               Done := True;
               Found := True;
            end Append_Command;

         begin
            while not Done and then not Aux_Node.Is_Null loop
               case Aux_Node.Kind is
                  when Libadalang.Common.Ada_Stmt
                     | Libadalang.Common.Ada_Basic_Decl =>

                     Done := True;

                  when Libadalang.Common.Ada_Basic_Assoc_List =>
                     if Has_Assoc_Without_Designator
                          (Aux_Node.As_Basic_Assoc_List)
                     then
                        Append_Command (Aux_Node);
                     end if;

                  when Libadalang.Common.Ada_Call_Expr =>
                     declare
                        List : constant Libadalang.Analysis.Ada_Node :=
                          Aux_Node.As_Call_Expr.F_Suffix;

                     begin
                        if not List.Is_Null
                          and then
                            List.Kind in Libadalang.Common.Ada_Basic_Assoc_List
                          and then
                            Has_Assoc_Without_Designator
                              (List.As_Basic_Assoc_List)
                        then
                           Append_Command (List);
                        end if;
                     end;

                  when others =>
                     null;
               end case;

               Aux_Node := Aux_Node.Parent;
            end loop;
         end Named_Parameters_Code_Action;

         -------------------------------------
         -- Pull_Up_Declaration_Code_Action --
         -------------------------------------

         procedure Pull_Up_Declaration_Code_Action is
            use Langkit_Support.Slocs;
            use Libadalang.Analysis;
            use LAL_Refactor.Pull_Up_Declaration;
            use LSP.Ada_Handlers.Refactor.Pull_Up_Declaration;
            use LSP.Structures;

            --  This code action is not available when a range of text is
            --  selected.

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
            Location        : constant Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Pull_Up_Declaration_Command :
              LSP.Ada_Handlers.Refactor.Pull_Up_Declaration.Command;

         begin
            if Single_Location
              and then Is_Pull_Up_Declaration_Available (Node.Unit, Location)
            then
               Pull_Up_Declaration_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)));

               Found := True;
            end if;
         end Pull_Up_Declaration_Code_Action;

         ------------------------------
         -- Replace_Type_Code_Action --
         ------------------------------

         procedure Replace_Type_Code_Action is
            use LSP.Ada_Handlers.Refactor.Replace_Type;
            use LAL_Refactor.Replace_Type;

            use Langkit_Support.Slocs;

            Location : constant Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Replace_Type_Command :
              LSP.Ada_Handlers.Refactor.Replace_Type.Command;

         begin
            if Is_Replace_Type_Available (Node.Unit, Location) then
               Replace_Type_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (Value.textDocument.uri,
                     Value.a_range,
                     LSP.Constants.Empty,
                     (Is_Set => False)));

               Found := True;
            end if;
         end Replace_Type_Code_Action;

         ----------------------
         -- Sort_Case_Action --
         ----------------------

         procedure Sort_Case_Action is
            use LSP.Ada_Handlers.Refactor.Sort_Case;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Sort_Case;
            use type LSP.Structures.Position;

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;
            Location        : Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Alphabetical : Alphabetical_Command;
            Declaration  : Declaration_Command;

         begin
            if Single_Location then
               if Is_Sort_Alphabetically_Available (Node.Unit, Location) then
                  Alphabetical.Append_Code_Action
                    (Context         => Context,
                     Commands_Vector => Result,
                     Where           =>
                       (Value.textDocument.uri,
                        ((Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1),
                         (Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1)),
                        LSP.Constants.Empty,
                        (Is_Set => False)));
               end if;

               if Is_Sort_Declaration_Available (Node.Unit, Location) then
                  Declaration.Append_Code_Action
                    (Context         => Context,
                     Commands_Vector => Result,
                     Where           =>
                       (Value.textDocument.uri,
                        ((Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1),
                         (Natural (Location.Line) - 1,
                          Natural (Location.Column) - 1)),
                        LSP.Constants.Empty,
                        (Is_Set => False)));
               end if;

               Found := True;
            end if;
         end Sort_Case_Action;

         -----------------------------------
         -- Sort_Dependencies_Code_Action --
         -----------------------------------

         procedure Sort_Dependencies_Code_Action is
            use Langkit_Support.Slocs;
            use Libadalang.Analysis;
            use LAL_Refactor.Sort_Dependencies;
            use LSP.Ada_Handlers.Refactor.Sort_Dependencies;
            use LSP.Structures;

            Location : constant Langkit_Support.Slocs.Source_Location_Range :=
              Document.To_Source_Location_Range (Value.a_range);

            Sort_Dependencies_Command :
              LSP.Ada_Handlers.Refactor.Sort_Dependencies.Command;

         begin
            if Is_Sort_Dependencies_Available (Node.Unit, Location) then
               Sort_Dependencies_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (uri     => Value.textDocument.uri,
                     a_range => Value.a_range,
                     alsKind => LSP.Constants.Empty,
                     hidden  => (Is_Set => False)));

               Found := True;
            end if;
         end Sort_Dependencies_Code_Action;

         -----------------------------
         -- Swap_If_Not_Code_Action --
         -----------------------------

         procedure Swap_If_Not_Code_Action is
            use LSP.Ada_Handlers.Refactor.Swap_If_Else;
            use Langkit_Support.Slocs;
            use LAL_Refactor.Swap_If_Else;
            use type LSP.Structures.Position;

            Single_Location : constant Boolean :=
              Value.a_range.start = Value.a_range.an_end;

            Location : constant Source_Location :=
              (Langkit_Support.Slocs.Line_Number (Value.a_range.start.line)
               + 1,
               Column_Number (Value.a_range.start.character) + 1);

            Swap_Command : Command;

         begin
            if Single_Location and then Is_Swap_Available (Node.Unit, Location)
            then
               Swap_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Where           =>
                    (Value.textDocument.uri,
                     ((Natural (Location.Line) - 1,
                       Natural (Location.Column) - 1),
                      (Natural (Location.Line) - 1,
                       Natural (Location.Column) - 1)),
                     LSP.Constants.Empty,
                     (Is_Set => False)));

               Found := True;
            end if;
         end Swap_If_Not_Code_Action;

      begin
         Named_Parameters_Code_Action;

         Sort_Case_Action;

         Sort_Dependencies_Code_Action;

         Import_Package_Code_Action;

         Inline_Variable_Action;

         --  Refactoring Code Actions

         Delete_Entity_Code_Action;

         --  Extract Subprogram
         Extract_Subprogram_Code_Action;

         --  Extract Variable
         Extract_Variable_Code_Action;

         if Self.Client.Resource_Create_Supported
           and then Self.Client.Versioned_Documents
         then
            --  Generate Package
            Generate_Package_Code_Action;
         end if;

         --  Generate Subprogram
         Generate_Subprogram_Code_Action;

         --  Pull Up Declaration
         Pull_Up_Declaration_Code_Action;

         --  These refactorings are only available for clients that can
         --  provide user inputs:
         --  - Add Parameter
         --  - Change Parameters Type
         --  - Change Parameters Default Value

         --  Add Parameter
         if Self.Client.Refactoring_Add_Parameter then
            declare
               use LSP.Ada_Handlers.Refactor.Add_Parameter;
               use Libadalang.Analysis;
               use LAL_Refactor.Subprogram_Signature;
               use Langkit_Support.Slocs;
               use type LSP.Structures.Position;

               --  This code action is not available when a range of text is
               --  selected.

               Single_Location : constant Boolean :=
                 Value.a_range.start = Value.a_range.an_end;
               Location        : constant Source_Location :=
                 (if Single_Location
                  then
                    (Langkit_Support.Slocs.Line_Number
                       (Value.a_range.start.line)
                     + 1,
                     Column_Number (Value.a_range.start.character) + 1)
                  else No_Source_Location);

               Requires_Full_Specification : Boolean;

               Add_Parameter_Commad : Command;

            begin
               if Single_Location
                 and then
                   Is_Add_Parameter_Available
                     (Node.Unit, Location, Requires_Full_Specification)
               then
                  Add_Parameter_Commad.Append_Code_Action
                    (Context                     => Context,
                     Commands_Vector             => Result,
                     Where                       =>
                       (Value.textDocument.uri,
                        Value.a_range,
                        LSP.Constants.Empty,
                        (Is_Set => False)),
                     Requires_Full_Specification =>
                       Requires_Full_Specification);

                  Found := True;
               end if;
            end;
         end if;

         --  Change Parameters Type
         if Self.Client.Refactoring_Change_Parameters_Type then
            Change_Parameters_Type_Code_Action;
         end if;

         --  Change Parameters Default Value
         if Self.Client.Refactoring_Change_Parameters_Default_Value then
            Change_Parameters_Default_Value_Code_Action;
         end if;

         --  Remove Parameter
         declare
            use LSP.Ada_Handlers.Refactor.Remove_Parameter;
            use Libadalang.Analysis;
            use LAL_Refactor.Subprogram_Signature;
            use LAL_Refactor.Subprogram_Signature.Remove_Parameter;

            Target_Subp              : Basic_Decl := No_Basic_Decl;
            Parameter_Indices_Range  : Parameter_Indices_Range_Type;
            Remove_Parameter_Command : Command;

         begin
            if Is_Remove_Parameter_Available
                 (Node, Target_Subp, Parameter_Indices_Range)
            then
               Remove_Parameter_Command.Append_Code_Action
                 (Context            => Context,
                  Commands_Vector    => Result,
                  Target_Subp        => Target_Subp,
                  Parameters_Indices => Parameter_Indices_Range);

               Found := True;
            end if;
         end;

         --  Move Parameter
         declare
            use LSP.Ada_Handlers.Refactor.Move_Parameter;
            use Libadalang.Analysis;
            use LAL_Refactor.Subprogram_Signature;

            Target_Subp            : Basic_Decl := No_Basic_Decl;
            Parameter_Index        : Positive;
            Move_Directions        : Move_Direction_Availability_Type;
            Move_Parameter_Command : Command;

         begin
            if Is_Move_Parameter_Available
                 (Node, Target_Subp, Parameter_Index, Move_Directions)
            then
               for Direction in Move_Direction_Type loop
                  if Move_Directions (Direction) then
                     Move_Parameter_Command.Append_Code_Action
                       (Context         => Context,
                        Commands_Vector => Result,
                        Target_Subp     => Target_Subp,
                        Parameter_Index => Parameter_Index,
                        Move_Direction  => Direction);
                  end if;
               end loop;

               Found := True;
            end if;
         end;

         --  Change Parameter Mode
         declare
            use LSP.Ada_Handlers.Refactor.Change_Parameter_Mode;
            use Libadalang.Analysis;
            use LAL_Refactor.Subprogram_Signature;

            Target_Subp                   : Basic_Decl := No_Basic_Decl;
            Target_Parameters_Indices     : Parameter_Indices_Range_Type;
            Mode_Alternatives             : Mode_Alternatives_Type;
            Change_Parameter_Mode_Command : Command;

         begin
            if Is_Change_Mode_Available
                 (Node,
                  Target_Subp,
                  Target_Parameters_Indices,
                  Mode_Alternatives)
            then
               for Alternative of Mode_Alternatives loop
                  Change_Parameter_Mode_Command.Append_Code_Action
                    (Context            => Context,
                     Commands_Vector    => Result,
                     Target_Subp        => Target_Subp,
                     Parameters_Indices => Target_Parameters_Indices,
                     New_Mode           => Alternative);
               end loop;

               Found := True;
            end if;
         end;

         --  Introduce Parameter
         Introduce_Parameter_Code_Action;

         --  Suppress Subprogram
         declare
            use LSP.Ada_Handlers.Refactor.Suppress_Seperate;
            use Libadalang.Analysis;
            use LAL_Refactor.Suppress_Separate;

            Target_Separate           : Basic_Decl := No_Basic_Decl;
            Suppress_Separate_Command : Command;
         begin
            if Is_Suppress_Separate_Available (Node, Target_Separate) then
               Suppress_Separate_Command.Append_Code_Action
                 (Context         => Context,
                  Commands_Vector => Result,
                  Target_Separate => Target_Separate);

               Found := True;
            end if;
         end;

         --  Replace Type
         if Self.Client.Refactoring_Replace_Type then
            Replace_Type_Code_Action;
         end if;

         Swap_If_Not_Code_Action;
      end Analyse_Node;

      ----------------------------------
      -- Has_Assoc_Without_Designator --
      ----------------------------------

      function Has_Assoc_Without_Designator
        (Node : Libadalang.Analysis.Basic_Assoc_List) return Boolean
      is
         Found : Boolean := False;

         function Process_Type_Expr
           (TE : Libadalang.Analysis.Type_Expr) return Boolean;
         --  Returns True if TE is associated to an access of a subprogram

         -----------------------
         -- Process_Type_Expr --
         -----------------------

         function Process_Type_Expr
           (TE : Libadalang.Analysis.Type_Expr) return Boolean
         is
            TD : Libadalang.Analysis.Base_Type_Decl;
            --  If TE is not an anonymous type then we'll need to know its
            --  declaration.

         begin
            case TE.Kind is
               when Ada_Subtype_Indication_Range =>
                  TD := TE.As_Subtype_Indication.P_Designated_Type_Decl;

                  if TD.Is_Null or else not (TD.Kind in Ada_Type_Decl) then
                     return False;
                  end if;

                  case TD.As_Type_Decl.F_Type_Def.Kind is
                     when Ada_Access_To_Subp_Def_Range =>
                        --  Confirmation that TD is an access to a subprogram

                        return True;

                     when Ada_Array_Type_Def_Range =>
                        --  If TD is an array type, then it might be an array
                        --  of accesses to subprograms. Therefore, recursively
                        --  call Process_Type_Expr to check the type of the
                        --  components of the array.

                        return Process_Type_Expr
                                 (TD
                                    .As_Type_Decl
                                    .F_Type_Def
                                    .As_Array_Type_Def
                                    .F_Component_Type
                                    .F_Type_Expr);

                     when others =>
                        return False;
                  end case;

               when Ada_Anonymous_Type_Range =>
                  return TE.As_Anonymous_Type.F_Type_Decl.F_Type_Def.Kind
                    in Ada_Access_To_Subp_Def_Range;

               when others =>
                  return False;

            end case;
         end Process_Type_Expr;

      begin
         for J of Node loop
            if J.Kind in Libadalang.Common.Ada_Param_Assoc
              and then J.As_Param_Assoc.F_Designator.Is_Null
            then
               Found := True;
               exit;
            end if;
         end loop;

         if not Found then
            return False;
         end if;

         declare
            Expr : constant Libadalang.Analysis.Ada_Node := Node.Parent;
            Name : constant Libadalang.Analysis.Name :=
              (if Expr.Kind in Ada_Call_Expr_Range
               then Expr.As_Call_Expr.F_Name
               else Libadalang.Analysis.No_Name);
            Decl : Libadalang.Analysis.Basic_Decl;
         begin
            if not LSP.Utils.Is_Complete_Name (Name) then
               return False;
            end if;

            Decl := Name.P_Failsafe_Referenced_Decl.Decl.As_Basic_Decl;

            if Decl.Is_Null then
               return False;
            end if;

            --  For Ada_Param_Spec, Ada_Component_Decl or Object_Decl nodes,
            --  check the type definition of Decl. Named parameters can be
            --  added if Decl's type is a (possibly anonymous) access to a
            --  subprogram.

            case Decl.Kind is
               when Libadalang.Common.Ada_Base_Subp_Body
                  | Libadalang.Common.Ada_Basic_Subp_Decl =>
                  return True;

               when Libadalang.Common.Ada_Param_Spec_Range =>
                  return Process_Type_Expr (Decl.As_Param_Spec.F_Type_Expr);

               when Libadalang.Common.Ada_Component_Decl_Range =>
                  return Process_Type_Expr
                           (Decl
                              .As_Component_Decl
                              .F_Component_Def
                              .F_Type_Expr);

               when Libadalang.Common.Ada_Object_Decl_Range =>
                  --  This can either be an object which type is an access
                  --  to a subprogram or an array of accesses to
                  --  subprograms.
                  return Process_Type_Expr (Decl.As_Object_Decl.F_Type_Expr);

               when others =>
                  return False;
            end case;
         end;
      end Has_Assoc_Without_Designator;

      use type LSP.Ada_Documents.Document_Access;
      use type LSP.Structures.Position;

      Document : constant LSP.Ada_Documents.Document_Access :=
        Get_Open_Document (Self, Value.textDocument.uri);

      Response : LSP.Structures.Command_Or_CodeAction_Vector_Or_Null;

      Found : Boolean := False;
   begin
      if Document = null then
         Self.Tracer.Trace
           ("Unexpected null document in On_CodeAction_Request");
         Self.Sender.On_CodeAction_Response (Id, Response);
         return;
      end if;

      --  Find any context where we can do some refactoring
      for C of Self.Contexts_For_URI (Value.textDocument.uri) loop
         Analyse_In_Context (C, Document, Response, Found);

         exit when Self.Is_Canceled.all or else Found;
      end loop;

      if Value.a_range.start = LSP.Constants.Empty then
         declare
            use LSP.Ada_Handlers.Project_Diagnostics;

            Diagnostics : LSP.Structures.Diagnostic_Vector;
            use type VSS.Strings.Virtual_String;

            Default_URI : constant LSP.Structures.DocumentUri :=
              Self.To_URI
                (Self.Client.Root_Directory.Join ("default.gpr")
                   .Display_Full_Name);
         begin
            for Item of Value.context.diagnostics loop
               if Item.source = Project_Diagnostics_Source_ID then
                  Diagnostics.Append (Item);
               end if;
            end loop;
            LSP.Ada_Project_Loading.Project_Status_Code_Actions
              (Result      => Response,
               Project     => Self.Project_Status,
               Diagnostics => Diagnostics,
               Default_URI => Default_URI);
         end;
      end if;

      Self.Sender.On_CodeAction_Response (Id, Response);
   end On_CodeAction_Request;

   ---------------------------
   -- On_Completion_Request --
   ---------------------------

   overriding procedure On_Completion_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CompletionParams)
   is
      --  We're completing only based on one context, ie one project
      --  tree: this seems reasonable. One further refinement could
      --  be to return only results that are available for all
      --  project contexts.

      Context : constant LSP.Ada_Context_Sets.Context_Access :=
        Self.Contexts.Get_Best_Context (Value.textDocument.uri);

      Document : constant LSP.Ada_Documents.Document_Access :=
        Get_Open_Document (Self, Value.textDocument.uri);

      Names : LSP.Ada_Completions.Completion_Maps.Map;

      --  If lazy computation for the 'detail' and 'documentation' fields is
      --  supported by the client, set the Compute_Doc_And_Details flag to
      --  False.
      Compute_Doc_And_Details : constant Boolean :=
        not Self.Client.Resolve_Lazily;

      P1 : aliased LSP.Ada_Completions.Aspects.Aspect_Completion_Provider;
      P2 : aliased LSP.Ada_Completions.Pragmas.Pragma_Completion_Provider;
      P3 : aliased LSP.Ada_Completions.Keywords.Keyword_Completion_Provider;
      P4 :
        aliased LSP.Ada_Completions.Attributes.Attributes_Completion_Provider;

      P5 :
        aliased LSP.Ada_Completions.Names.Name_Completion_Provider
                  (Self.Configuration.Use_Completion_Snippets
                   and then Self.Client.Completion_SnippetSupport);

      P6 :
        aliased LSP.Ada_Handlers.Invisibles.Invisible_Completion_Provider
                  (Self'Access, Context);
      P7 :
        aliased LSP.Ada_Completions.Parameters.Parameter_Completion_Provider
                  (Handler => Self'Unchecked_Access,
                   Context => Context,
                   Document => Document,
                   Compute_Doc_And_Details => Compute_Doc_And_Details,
                   Named_Notation_Threshold =>
                     Self.Configuration.Named_Notation_Threshold);
      P8 : aliased LSP.Ada_Completions.End_Names.End_Name_Completion_Provider;
      P9 :
        aliased LSP.Ada_Completions.Use_Clauses.Use_Clause_Completion_Provider;

      PA :
        aliased LSP
                  .Ada_Completions
                  .Record_Representation
                  .Record_Repr_Completion_Provider;

      PB :
        aliased LSP.Ada_Completions.Aggregates.Aggregate_Completion_Provider
                  (Handler => Self'Unchecked_Access,
                   Use_Snippets =>
                     Self.Configuration.Use_Completion_Snippets
                     and then Self.Client.Completion_SnippetSupport);

      Providers : constant LSP.Ada_Completions.Completion_Provider_List :=
        [P1'Unchecked_Access,
         P2'Unchecked_Access,
         P3'Unchecked_Access,
         P4'Unchecked_Access,
         P5'Unchecked_Access,
         P6'Unchecked_Access,
         P7'Unchecked_Access,
         P8'Unchecked_Access,
         P9'Unchecked_Access,
         PA'Unchecked_Access,
         PB'Unchecked_Access];

      Sloc  : Langkit_Support.Slocs.Source_Location;
      Token : Libadalang.Common.Token_Reference;
      Node  : Libadalang.Analysis.Ada_Node;

      Response :
        LSP.Structures.Completion_Result (Kind => LSP.Structures.Variant_2);
   begin
      Response.Variant_2.isIncomplete := False;

      Document.Get_Completion_Node
        (Context  => Context.all,
         Position => Value.position,
         Sloc     => Sloc,
         Token    => Token,
         Node     => Node);

      Document.Get_Completions_At
        (Context   => Context.all,
         Providers => Providers,
         Sloc      => Sloc,
         Token     => Token,
         Node      => Node,
         Names     => Names,
         Result    => Response.Variant_2);

      LSP.Ada_Completions.Write_Completions
        (Handler                   => Self,
         Context                   => Context.all,
         Document                  => Document.all,
         Position                  => Value.position,
         Token                     => Token,
         Node                      => Node,
         Names                     => Names,
         Named_Notation_Threshold  =>
           Self.Configuration.Named_Notation_Threshold,
         Compute_Doc_And_Details   => Compute_Doc_And_Details,
         Has_Label_Details_Support => Self.Client.Has_Label_Details_Support,
         Result                    => Response.Variant_2.items);

      Self.Sender.On_Completion_Response (Id, Response);
   end On_Completion_Request;

   -----------------------------------
   -- On_Completion_Resolve_Request --
   -----------------------------------

   overriding procedure On_Completion_Resolve_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CompletionItem)
   is
      use VSS.Strings;

      Context    : LSP.Ada_Context_Sets.Context_Access;
      Node       : Libadalang.Analysis.Ada_Node;
      Definition : Libadalang.Analysis.Defining_Name;
      C          : LSP.Structures.JSON_Event_Vectors.Cursor;
      Location   : LSP.Structures.Location;
      Response   : LSP.Structures.CompletionItem := Value;

   begin
      --  Return immediately if we don't have data that allows us to compute
      --  additional information for the given item.
      --  This is the case when all the completion item's fields have already
      --  been computed.
      if Value.data.Is_Empty then
         Self.Sender.On_Completion_Resolve_Response (Id, Value);
         return;
      end if;

      --  Retrieve the node at the location stored in the completion item's data
      C := Value.data.First;
      Location := LSP.Structures.LSPAny_Vectors.From_Any (C);
      Context := Self.Contexts.Get_Best_Context (Location.uri);
      Node :=
        Get_Node_At
          (Self,
           Context.all,
           LSP.Structures.TextDocumentPositionParams'
             (textDocument => (uri => Location.uri),
              position     => Location.a_range.start));

      --  Return immediately if the retrieved node is not a name node
      if Node.Is_Null or else Node.Kind not in Libadalang.Common.Ada_Name then
         Self.Sender.On_Error_Response
           (Id,
            (code    => LSP.Enumerations.InvalidParams,
             message =>
               "Could not resolve completion item: no name "
               & "node found at given location"));
         return;
      end if;

      --  Get the node's enclosing defining name: in some cases, the node
      --  can be a simple name that is part of a larger defining name
      --  (e.g: dotted names in the case of child packages).
      Definition := Node.As_Name.P_Enclosing_Defining_Name;

      --  Compute the completion item's details
      if not Definition.Is_Null then
         declare
            Qual_Text            : VSS.Strings.Virtual_String;
            Loc_Text             : VSS.Strings.Virtual_String;
            Doc_Text             : VSS.Strings.Virtual_String;
            Decl_Text            : VSS.Strings.Virtual_String;
            Aspects_Text         : VSS.Strings.Virtual_String;
            Fully_Qualified_Name : constant VSS.Strings.Virtual_String :=
              VSS.Strings.To_Virtual_String
                (Definition.P_Fully_Qualified_Name);
         begin
            LSP.Ada_Documentation.Get_Tooltip_Text
              (Name               => Definition,
               Origin             => Libadalang.Analysis.No_Ada_Node,
               Style              => Self.Configuration.Documentation_Style,
               Qualifier_Text     => Qual_Text,
               Location_Text      => Loc_Text,
               Documentation_Text => Doc_Text,
               Declaration_Text   => Decl_Text,
               Aspects_Text       => Aspects_Text);

            Response.detail :=
              Fully_Qualified_Name
              & VSS.Characters.Latin.Line_Feed
              & VSS.Characters.Latin.Line_Feed
              & Decl_Text;

            if not Doc_Text.Is_Empty then
               Loc_Text.Append (2 * VSS.Characters.Latin.Line_Feed);
               Loc_Text.Append (Doc_Text);
            end if;

            Response.documentation :=
              (Is_Set => True,
               Value  =>
                 LSP.Utils.To_Documentation
                   (Loc_Text, Self.Client.Completion_Doc_Kind));
         end;
      end if;

      Self.Sender.On_Completion_Resolve_Response (Id, Response);
   end On_Completion_Resolve_Request;

   -------------------------------------------
   -- On_DidChangeWatchedFiles_Notification --
   -------------------------------------------

   overriding procedure On_DidChangeWatchedFiles_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.DidChangeWatchedFilesParams)
   is
      use type LSP.Ada_Documents.Document_Access;

      URI  : LSP.Structures.DocumentUri;
      File : GNATCOLL.VFS.Virtual_File;

      procedure Process_Created_File;
      --  Processes a created file

      procedure Process_Deleted_File;
      --  Processes a deleted file

      procedure Process_Changed_File;
      --  Processes a changed file

      --------------------------
      -- Process_Changed_File --
      --------------------------

      procedure Process_Changed_File is
      begin
         if Self.Get_Open_Document (URI) = null then
            --  If there is no document, reindex the file for each
            --  context where it is relevant.
            File := Self.To_File (URI);

            for C of Self.Contexts_For_File (File) loop
               C.Index_File (File);
            end loop;
         end if;
      end Process_Changed_File;

      --------------------------
      -- Process_Created_File --
      --------------------------

      procedure Process_Created_File is
         use VSS.Strings.Conversions;

         function Is_A_Source (Self : LSP.Ada_Contexts.Context) return Boolean
         is (Self.Is_Part_Of_Project (File));
         --  Return True if File is a source of the project held by Context

         function Has_Dir (Context : LSP.Ada_Contexts.Context) return Boolean
         is (Context.List_Source_Directories.Contains (File.Dir));
         --  Return True if File is in a source directory of the project held
         --  by Context.

         Contexts : constant LSP.Ada_Context_Sets.Context_Lists.List :=
           Self.Contexts.Each_Context (Is_A_Source'Unrestricted_Access);
         --  Get the list of contexts that know this newly created file.
      begin
         --  If the file was created by the client, then the DidCreateFiles
         --  notification might have been received from it. In that case,
         --  Contexts wont be empty, and all we need to do is check if
         --  there's an open document. If there is, it takes precedence over
         --  the filesystem.
         --  If Contexts is empty, then we need to check if it's a new source
         --  that needs to be added. For instance, a source that was moved
         --  to the project source directories.

         if Contexts.Is_Empty then
            for Context of
              Self.Contexts.Each_Context (Has_Dir'Unrestricted_Access)
            loop
               Context.Include_File (File);
               Context.Index_File (File);

               Self.Tracer.Trace_Debug
                 ("Included "
                  & File.Display_Base_Name
                  & " in context "
                  & To_UTF_8_String (Context.Id));
            end loop;

         else
            if Self.Get_Open_Document (URI) = null then
               for Context of Contexts loop
                  Context.Index_File (File);
               end loop;
            end if;
         end if;
      end Process_Created_File;

      ---------------------------
      -- Process_Deleted_Files --
      ---------------------------

      procedure Process_Deleted_File is
      begin
         if Self.Get_Open_Document (URI) = null then
            --  If there is no document, remove from the sources list
            --  and reindex the file for each context where it is
            --  relevant.
            File := Self.To_File (URI);

            for C of Self.Contexts_For_File (File) loop
               C.Exclude_File (File);
               C.Index_File (File);
            end loop;
         end if;
      end Process_Deleted_File;

   begin
      --  Look through each change, filtering non Ada source files
      for Change of Value.changes loop
         URI := Change.uri;
         File := Self.To_File (URI);

         case Change.a_type is
            when LSP.Enumerations.Created =>
               Process_Created_File;

            when LSP.Enumerations.Deleted =>
               Process_Deleted_File;

            when LSP.Enumerations.Changed =>
               Process_Changed_File;
         end case;
      end loop;
   end On_DidChangeWatchedFiles_Notification;

   -----------------------------------------------
   -- On_DidChangeWorkspaceFolders_Notification --
   -----------------------------------------------

   overriding procedure On_DidChangeWorkspaceFolders_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.DidChangeWorkspaceFoldersParams)
   is
      use type LSP.Ada_Documents.Document_Access;

      URI  : LSP.Structures.DocumentUri;
      File : GNATCOLL.VFS.Virtual_File;

      procedure Process_Created_File;
      --  Processes a created file

      procedure Process_Deleted_File;
      --  Processes a deleted file

      --------------------------
      -- Process_Created_File --
      --------------------------

      procedure Process_Created_File is
         use VSS.Strings.Conversions;

         Contexts : constant LSP.Ada_Context_Sets.Context_Lists.List :=
           Self.Contexts_For_URI (URI);

         function Has_Dir (Context : LSP.Ada_Contexts.Context) return Boolean
         is (Context.List_Source_Directories.Contains (File.Dir));
         --  Return True if File is in a source directory of the project held
         --  by Context.

      begin
         --  If the file was created by the client, then the DidCreateFiles
         --  notification might have been received from it. In that case,
         --  Contexts wont be empty, and all we need to do is check if
         --  there's an open document. If there is, it takes precedence over
         --  the filesystem.
         --  If Contexts is empty, then we need to check if is a new source
         --  that needs to be added. For instance, a source that was moved
         --  to the the project source directories.

         if Contexts.Is_Empty then
            for Context of
              Self.Contexts.Each_Context (Has_Dir'Unrestricted_Access)
            loop
               Context.Include_File (File);
               Context.Index_File (File);

               Self.Tracer.Trace_Debug
                 ("Included "
                  & File.Display_Base_Name
                  & " in context "
                  & To_UTF_8_String (Context.Id));
            end loop;

         else
            if Self.Get_Open_Document (URI) = null then
               for Context of Contexts loop
                  Context.Index_File (File);
               end loop;
            end if;
         end if;
      end Process_Created_File;

      ---------------------------
      -- Process_Deleted_Files --
      ---------------------------

      procedure Process_Deleted_File is
      begin
         if Self.Get_Open_Document (URI) = null then
            --  If there is no document, remove from the sources list
            --  and reindex the file for each context where it is
            --  relevant.
            for C of Self.Contexts_For_URI (URI) loop
               C.Exclude_File (File);
               C.Index_File (File);
            end loop;
         end if;
      end Process_Deleted_File;

   begin
      --  Look through each change, filtering non Ada source files
      for Change of Value.event.added loop
         URI := To_DocumentUri (Change.uri);
         File := Self.To_File (URI);
         Process_Created_File;
      end loop;

      for Change of Value.event.removed loop
         URI := To_DocumentUri (Change.uri);
         File := Self.To_File (URI);
         Process_Deleted_File;
      end loop;
   end On_DidChangeWorkspaceFolders_Notification;

   ------------------------------
   -- On_DidClose_Notification --
   ------------------------------

   overriding procedure On_DidClose_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.DidCloseTextDocumentParams)
   is
      URI      : LSP.Structures.DocumentUri renames Value.textDocument.uri;
      File     : constant GNATCOLL.VFS.Virtual_File := Self.To_File (URI);
      Document : Internal_Document_Access;
   begin
      if Self.Open_Documents.Contains (File) then
         Document := Self.Open_Documents.Element (File);

         --  Remove the URI from the set of open documents now: this way,
         --  the call to Flush_Document below will not attempt to reindex
         --  from an open document, but from the file on disk.
         Self.Open_Documents.Delete (File);

         for Context of Self.Contexts_For_URI (URI) loop
            Context.Flush_Document (File);
         end loop;

         --  Clean diagnostics up on closing document
         Self.Clean_Diagnostics (LSP.Ada_Documents.Document_Access (Document));

         Free (Document);

      else
         --  We have received a didCloseTextDocument but the document was
         --  not open: this is not supposed to happen, log it.

         Self.Tracer.Trace
           ("received a On_DidClose_Notification for non-open document");
      end if;
   end On_DidClose_Notification;

   ------------------------------------
   -- On_DidCreateFiles_Notification --
   ------------------------------------

   overriding procedure On_DidCreateFiles_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.CreateFilesParams) is
   begin
      Self.Log_Method_In ("On_DidCreateFiles_Notification");

      --  LAL Contexts are not handling source updates so we need a full reload
      --  to avoid caching issues.
      Self.Reload_Project;

      Self.Log_Method_Out ("On_DidCreateFiles_Notification");
   end On_DidCreateFiles_Notification;

   ------------------------------------
   -- On_DidDeleteFiles_Notification --
   ------------------------------------

   overriding procedure On_DidDeleteFiles_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.DeleteFilesParams) is
   begin
      Self.Log_Method_In ("On_DidDeleteFiles_Notification");

      --  LAL Contexts are not handling source updates so we need a full reload
      --  to avoid caching issues.
      Self.Reload_Project;

      Self.Log_Method_Out ("On_DidDeleteFiles_Notification");
   end On_DidDeleteFiles_Notification;

   -----------------------------
   -- On_DidOpen_Notification --
   -----------------------------

   overriding procedure On_DidOpen_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.DidOpenTextDocumentParams)
   is
      URI    : LSP.Structures.DocumentUri renames Value.textDocument.uri;
      File   : constant GNATCOLL.VFS.Virtual_File := Self.To_File (URI);
      Object : constant Internal_Document_Access :=
        new LSP.Ada_Documents.Document (Self.Tracer);
   begin
      Self.Log_Method_In ("Text_Document_Did_Open");

      --  Some clients don't properly call initialize, or don't pass the
      --  project to didChangeConfiguration: fallback here on loading a
      --  project in this directory, if needed.
      Self.Client.Set_Root_If_Empty
        (VSS.Strings.Conversions.To_Virtual_String
           (File.Dir.Display_Full_Name));

      Project_Loading.Ensure_Project_Loaded (Self);

      --  We have received a document: add it to the documents container
      Object.Initialize
        (Self, URI, Value.textDocument.text, Value.textDocument.version);
      Self.Open_Documents.Include (File, Object);

      --  Handle the case where we're loading the implicit project: do
      --  we need to add the directory in which the document is open?

      if Self.Project_Status.Is_Implicit_Fallback then
         declare
            Dir : constant GNATCOLL.VFS.Virtual_File := Self.To_File (URI).Dir;
         begin
            if not Self.Project_Dirs_Loaded.Contains (Dir) then
               --  We do need to add this directory
               Self.Project_Dirs_Loaded.Insert (Dir);

               --  Reload the implicit project, to take into account the new dir
               Project_Loading.Reload_Implicit_Project (Self);
            end if;
         end;
      end if;

      --  Index the document in all the contexts where it is relevant
      for Context of Self.Contexts_For_URI (URI) loop
         Context.Index_Document (Object.all);
      end loop;

      --  Emit diagnostics
      Self.Publish_Diagnostics (LSP.Ada_Documents.Document_Access (Object));

      --  Schedule a full-document semantic diagnostics low priority job.
      Self.Enqueue_Semantic_Diagnostics
        (Document => LSP.Ada_Documents.Document_Access (Object),
         Ranges   =>
           LSP.Structures.Range_Vector'
             (LSP.Structures.Range_Vectors.Empty_Vector with null record));

      Self.Log_Method_Out ("Text_Document_Did_Open");
   end On_DidOpen_Notification;

   ------------------------------------
   -- On_DidRenameFiles_Notification --
   ------------------------------------

   overriding procedure On_DidRenameFiles_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.RenameFilesParams) is
   begin
      Self.Log_Method_In ("On_DidRenameFiles_Notification");

      --  LAL Contexts are not handling source updates so we need a full reload
      --  to avoid caching issues.
      Self.Reload_Project;

      Self.Log_Method_Out ("On_DidRenameFiles_Notification");
   end On_DidRenameFiles_Notification;

   ----------------------------------
   -- On_DocumentHighlight_Request --
   ----------------------------------

   overriding procedure On_DocumentHighlight_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.DocumentHighlightParams)
   is
      Response : LSP.Structures.DocumentHighlight_Vector_Or_Null;

      procedure Compute_Response;

      function Get_Highlight_Kind
        (Node : Libadalang.Analysis.Ada_Node)
         return LSP.Structures.DocumentHighlightKind_Optional;
      --  Fetch highlight kind for given node

      procedure Append_Location
        (Document : not null access LSP.Ada_Documents.Document'Class;
         Node     : Libadalang.Analysis.Ada_Node'Class;
         Kind     : LSP.Structures.DocumentHighlightKind_Optional);

      ---------------------
      -- Append_Location --
      ---------------------

      procedure Append_Location
        (Document : not null access LSP.Ada_Documents.Document'Class;
         Node     : Libadalang.Analysis.Ada_Node'Class;
         Kind     : LSP.Structures.DocumentHighlightKind_Optional) is
      begin
         Response.Append
           (LSP.Structures.DocumentHighlight'
              (a_range => Document.To_A_Range (Node.Sloc_Range),
               kind    => Kind));
      end Append_Location;

      ----------------------
      -- Compute_Response --
      ----------------------

      procedure Compute_Response is

         use type LSP.Ada_Documents.Document_Access;
         use type GNATCOLL.VFS.Virtual_File;

         Context       : constant LSP.Ada_Context_Sets.Context_Access :=
           Self.Contexts.Get_Best_Context (Value.textDocument.uri);
         Document      : constant LSP.Ada_Documents.Document_Access :=
           Get_Open_Document (Self, Value.textDocument.uri);
         File          : constant GNATCOLL.VFS.Virtual_File :=
           Self.To_File (Value.textDocument.uri);
         Defining_Name : constant Libadalang.Analysis.Defining_Name :=
           Self.Imprecise_Resolve_Name (Context.all, Value);

         procedure Append_To_Response
           (Node   : Libadalang.Analysis.Name;
            Kind   : Libadalang.Common.Ref_Result_Kind;
            Cancel : in out Boolean);
         --  Called on each found reference. Used to append the reference to
         --  the final result.

         ------------------------
         -- Append_To_Response --
         ------------------------

         procedure Append_To_Response
           (Node   : Libadalang.Analysis.Name;
            Kind   : Libadalang.Common.Ref_Result_Kind;
            Cancel : in out Boolean)
         is
            pragma Unreferenced (Kind);
            pragma Unreferenced (Cancel);

            Node_File : constant GNATCOLL.VFS.Virtual_File :=
              GNATCOLL.VFS.Create_From_UTF8 (Node.Unit.Get_Filename);

         begin
            if File = Node_File
              and then not Laltools.Common.Is_End_Label (Node.As_Ada_Node)
            then
               Append_Location
                 (Document => Document,
                  Node     => Node,
                  Kind     => Get_Highlight_Kind (Node.As_Ada_Node));
            end if;
         end Append_To_Response;

      begin
         if Document = null or Defining_Name.Is_Null or Self.Is_Canceled.all
         then
            return;
         end if;

         --  Find all references will return all the references except the
         --  declaration ...

         Document.Find_All_References
           (Context    => Context.all,
            Definition => Defining_Name,
            Callback   => Append_To_Response'Access);

         --  ... add it manually, but only if it belongs to the open document.

         if File
           = GNATCOLL.VFS.Create_From_UTF8 (Defining_Name.Unit.Get_Filename)
         then
            Append_Location
              (Document => Document,
               Node     => Defining_Name,
               Kind     => Get_Highlight_Kind (Defining_Name.As_Ada_Node));
         end if;
      end Compute_Response;

      ------------------------
      -- Get_Highlight_Kind --
      ------------------------

      function Get_Highlight_Kind
        (Node : Libadalang.Analysis.Ada_Node)
         return LSP.Structures.DocumentHighlightKind_Optional
      is
         Id : constant Libadalang.Analysis.Name :=
           Laltools.Common.Get_Node_As_Name (Node);

      begin
         if Id.P_Is_Write_Reference then
            return
              (Is_Set => True,
               Value  => LSP.Enumerations.Write);

         else
            return
              (Is_Set => True,
               Value  => LSP.Enumerations.Read);
         end if;
      end Get_Highlight_Kind;

   begin
      Compute_Response;
      Self.Sender.On_DocumentHighlight_Response (Id, Response);
   end On_DocumentHighlight_Request;

   ---------------------------
   -- On_Exits_Notification --
   ---------------------------

   overriding procedure On_Exits_Notification (Self : in out Message_Handler)
   is
   begin
      LSP.Servers.Server'Class (Self.Sender.all).Stop;
   end On_Exits_Notification;

   ---------------------------
   -- On_Formatting_Request --
   ---------------------------

   overriding procedure On_Formatting_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.DocumentFormattingParams)
   is
      Context  : constant LSP.Ada_Context_Sets.Context_Access :=
        Self.Contexts.Get_Best_Context (Value.textDocument.uri);
      Document : constant LSP.Ada_Documents.Document_Access :=
        Self.Get_Open_Document (Value.textDocument.uri);

      Response : LSP.Structures.TextEdit_Vector_Or_Null;
      Error    : LSP.Errors.ResponseError;
      Success  : Boolean;

   begin
      LSP.Ada_Handlers.Formatting.Format
        (Context  => Context.all,
         Document => Document,
         Options  =>
           LSP.Ada_Handlers.Formatting.Get_Formatting_Options
             (Context.all, Value.options),
         Success  => Success,
         Response => Response,
         Error    => Error);

      if Success then
         Self.Sender.On_Formatting_Response (Id, Response);
      else
         Self.Sender.On_Error_Response (Id, Error);
      end if;
   end On_Formatting_Request;

   -------------------------------
   -- On_Implementation_Request --
   -------------------------------

   overriding procedure On_Implementation_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.ImplementationParams)
   is

      Trace : constant GNATCOLL.Traces.Trace_Handle :=
        LSP.GNATCOLL_Tracers.Handle
          (Self.Tracer.all,
           Debug => True);

      Response : LSP.Structures.Definition_Result (LSP.Structures.Variant_1);

      Vector : LSP.Structures.Location_Vector renames Response.Variant_1;
      Filter : LSP.File_Source_Locations.File_Source_Location_Sets.Set;

      Display_Method_Policy :
        constant LSP.Enumerations.AlsDisplayMethodAncestryOnNavigationPolicy :=
          (if Value.alsDisplayMethodAncestryOnNavigation.Is_Set
           then Value.alsDisplayMethodAncestryOnNavigation.Value
           else Self.Configuration.Display_Method_Ancestry_Policy);

      procedure Resolve_In_Context (Context : in out LSP.Ada_Contexts.Context);
      --  Utility function to gather results on one context

      ------------------------
      -- Resolve_In_Context --
      ------------------------

      procedure Resolve_In_Context (Context : in out LSP.Ada_Contexts.Context)
      is

         use all type LSP
                        .Enumerations
                        .AlsDisplayMethodAncestryOnNavigationPolicy;

         use Libadalang.Common;

         Name_Node : constant Libadalang.Analysis.Name :=
           Laltools.Common.Get_Node_As_Name
             (Self.Get_Node_At (Context, Value));

         procedure Update_Response
           (Bodies : Laltools.Common.Bodies_List.List;
            Kinds  : AlsReferenceKind_Array);
         --  Utility function to update response with the bodies

         ---------------------
         -- Update_Response --
         ---------------------

         procedure Update_Response
           (Bodies : Laltools.Common.Bodies_List.List;
            Kinds  : AlsReferenceKind_Array) is
         begin
            for E of Bodies loop
               Self.Append_Location (Context, Vector, Filter, E, Kinds);
            end loop;
         end Update_Response;

         Definition : Libadalang.Analysis.Defining_Name;
         Imprecise  : Boolean := False;
         Decl       : Libadalang.Analysis.Basic_Decl;
         Ignore     : Libadalang.Common.Ref_Result_Kind :=
           Libadalang.Common.No_Ref;

      begin
         if Name_Node.Is_Null then
            return;
         end if;

         Definition :=
           Resolve_Name
             (Self      => Self,
              Id        => Id,
              Context   => Context,
              Name_Node => Name_Node,
              Imprecise => Imprecise);

         --  If we didn't find a definition, give up for this context
         if Definition.Is_Null then
            return;
         end if;

         --  First list the bodies of this definition
         Update_Response
           (Laltools.Common.List_Bodies_Of (Definition, Trace, Ignore),
            LSP.Constants.Empty);

         --  Then list the bodies of the parent implementations
         Decl := Definition.P_Basic_Decl;

         --  Display overriding/overridden subprograms depending on the
         --  displayMethodAncestryOnNavigation flag.
         if Display_Method_Policy in Definition_Only | Always
           or else
             (Display_Method_Policy = Usage_And_Abstract_Only
              and then Decl.Kind in Ada_Abstract_Subp_Decl_Range)
         then
            for Subp of Context.Find_All_Base_Declarations (Decl, Imprecise)
            loop
               Update_Response
                 (Laltools.Common.List_Bodies_Of
                    (Subp.P_Defining_Name, Trace, Ignore),
                  Is_Parent);
            end loop;

            --  And finally the bodies of child implementations
            for Subp of Context.Find_All_Overrides (Decl, Imprecise) loop
               Update_Response
                 (Laltools.Common.List_Bodies_Of
                    (Subp.P_Defining_Name, Trace, Ignore),
                  Is_Child);
            end loop;
         end if;
      end Resolve_In_Context;

   begin
      --  Override the displayMethodAncestryOnNavigation global configuration
      --  flag if there is on embedded in the request.
      --  if Value.alsDisplayMethodAncestryOnNavigation.Is_Set then
      --     Display_Method_Ancestry_Policy :=
      --       Value.alsDisplayMethodAncestryOnNavigation.Value;
      --  end if;

      for Context of Self.Contexts_For_URI (Value.textDocument.uri) loop
         Resolve_In_Context (Context.all);

         exit when Self.Is_Canceled.all;
      end loop;

      Locations.Sort (Vector);

      Self.Sender.On_Implementation_Response (Id, Response);
   end On_Implementation_Request;

   ------------------------------
   -- On_IncomingCalls_Request --
   ------------------------------

   overriding procedure On_IncomingCalls_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CallHierarchyIncomingCallsParams)
   is
      use Libadalang.Analysis;

      procedure Process_Context (C : LSP.Ada_Contexts.Context);
      --  Process the subprogram found in one context and append corresponding
      --  calls to Response.

      Response : LSP.Structures.CallHierarchyIncomingCall_Vector;

      Item : LSP.Structures.CallHierarchyItem renames Value.item;

      Position : constant LSP.Structures.TextDocumentPositionParams :=
        (textDocument => (uri => Item.uri),
         position     => Item.selectionRange.start);

      Filter : LSP.File_Source_Locations.File_Source_Location_Sets.Set;

      ---------------------
      -- Process_Context --
      ---------------------

      procedure Process_Context (C : LSP.Ada_Contexts.Context) is
         Definition : Defining_Name;
      begin
         Definition := Self.Imprecise_Resolve_Name (C, Position);

         --  Attempt to resolve the name, return no results if we can't or if
         --  the name does not resolve to a callable object, like a subprogram
         --  or an entry.

         if not Definition.Is_Null
           and then Definition.P_Basic_Decl.P_Is_Subprogram
           and then not Self.Is_Canceled.all
         then
            Call_Hierarchy.Find_Incoming_Calls
              (Self, Response, Filter, C, Definition);
         end if;
      end Process_Context;

   begin
      --  Find the references in all contexts
      for C of Self.Contexts_For_Position (Position) loop
         Process_Context (C.all);

         exit when Self.Is_Canceled.all;
      end loop;

      Self.Sender.On_IncomingCalls_Response (Id, Response);
   end On_IncomingCalls_Request;

   ---------------------------
   -- On_Initialize_Request --
   ---------------------------

   overriding procedure On_Initialize_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.InitializeParams)
   is
      procedure Free is new Ada.Unchecked_Deallocation
        (LSP.File_Monitors.File_Monitor'Class,
         LSP.File_Monitors.File_Monitor_Access);

      Response        : LSP.Structures.InitializeResult;
      Log_Info        : LSP.Structures.LogMessageParams;
      Token_Types     : LSP.Structures.Virtual_String_Vector;
      Token_Motifiers : LSP.Structures.Virtual_String_Vector;
   begin
      if Value.workDoneToken.Is_Set then
         Self.Sender.On_ProgressBegin_Work_Done
           (Value.workDoneToken.Value,
            (title       => "Initializing Ada Language Server",
             cancellable =>
               (Is_Set => True,
                Value  => False),
             message     => VSS.Strings.Empty_Virtual_String,
             percentage  => (Is_Set => False)));
      end if;

      Self.Client.Initialize (Value);

      Self.Highlighter.Initialize (Self.Client, Token_Types, Token_Motifiers);

      Response.capabilities :=
        Self.Client.To_Server_Capabilities
          (Self.Incremental_Text_Changes,
           LSP.Ada_Commands.All_Commands,
           Token_Types,
           Token_Motifiers);

      if Self.Client.didChangeWatchedFiles_dynamicRegistration then
         Free (Self.File_Monitor);

         Self.File_Monitor :=
           new LSP.Client_Side_File_Monitors.File_Monitor
                 (Self'Unchecked_Access);
      end if;

      --  If settings were given in initializationOptions, parse and apply them.
      if not Value.initializationOptions.Is_Empty then
         Self.Tracer.Trace
           ("Processing initializationOptions from initialize request");
         Tracer_Config.Trace
           ("initializationOptions = " & Value.initializationOptions'Image);
         --  The expected structure is this:
         --     "initializationOptions": {
         --        "ada": {
         --           "projectFile": "...",
         --           "scenarioVariables": ...,
         --           ...
         --        }
         --     }
         declare
            New_Configuration : LSP.Ada_Configurations.Configuration :=
              Self.Configuration;
            --  Start from the existing configuration so that settings parsed
            --  from configuration files are preserved, and the settings from
            --  initialize request are applied on top.

            Messages : VSS.String_Vectors.Virtual_String_Vector;
         begin
            --  Parse the configuration.
            New_Configuration.Read_JSON
              (Value.initializationOptions, Messages);

            Self.Send_Messages
              (Show     => True,
               Messages => Messages,
               Severity => LSP.Enumerations.Warning,
               File     => GNATCOLL.VFS.No_File);

            --  Set it as the current configuration.
            --  This will also save it as the initial configuration (if not done
            --  yet through config files) so that we can restore individual
            --  settings back to the initial state when
            --  'onDidChangeConfiguration' provides null values.
            Self.Set_Configuration (New_Configuration);
         end;

      --  We don't load the project here because we can't send progress
      --  notifications to the client before receiving the 'initialized'
      --  notification. See On_Initialized_Notification.

      end if;

      if Value.workDoneToken.Is_Set then
         Self.Sender.On_ProgressEnd_Work_Done
           (Value.workDoneToken.Value,
            (message => VSS.Strings.Empty_Virtual_String));
      end if;

      Self.Sender.On_Initialize_Response (Id, Response);

      Log_Info.a_type := LSP.Enumerations.Log;
      Log_Info.message.Append ("Log file is: ");
      Log_Info.message.Append (Self.Tracer.Location);
      Self.Sender.On_LogMessage_Notification (Log_Info);
   end On_Initialize_Request;

   ---------------------------------
   -- On_Initialized_Notification --
   ---------------------------------

   overriding procedure On_Initialized_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Structures.InitializedParams) is
   begin
      --  The client is notifying us that it has initialized. It is good at
      --  this stage to load a project so that subsequent requests, e.g.
      --  project attribute requests to support VS Code integration, work on a
      --  valid project.
      --
      --  However, there is an impact on legacy tests. The prior project
      --  loading policy was to wait for the first onDidChangeConfiguration
      --  notification to obtain settings and load a project. Many existing
      --  tests do not set the project in the initialize request and don't
      --  expect messages pertaining to project loading after the initialize
      --  request. If we were to always load the project here, tests would
      --  receive different messages and potentially fail.
      --
      --  To mitigate that, we perform project loading conditionally to
      --  Base_Configuration_Received. If Base_Configuration_Received is True,
      --  it means that we received non-empty initializationOptions which is
      --  the typical case in IDEs like GNAT Studio and VS Code.
      --
      --  This conditional load allows us to load a project early while
      --  remaining backwards compatible with legacy tests.
      if Self.Base_Configuration_Received then
         LSP.Ada_Handlers.Project_Loading.Ensure_Project_Loaded (Self);
      end if;
   end On_Initialized_Notification;

   ------------------------------
   -- On_OutgoingCalls_Request --
   ------------------------------

   overriding procedure On_OutgoingCalls_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CallHierarchyOutgoingCallsParams)
   is
      use Libadalang.Analysis;

      procedure Process_Context (C : LSP.Ada_Contexts.Context);
      --  Process the subprogram found in one context and append corresponding
      --  calls to Response.

      Response : LSP.Structures.CallHierarchyOutgoingCall_Vector;

      Item : LSP.Structures.CallHierarchyItem renames Value.item;

      Position : constant LSP.Structures.TextDocumentPositionParams :=
        (textDocument => (uri => Item.uri),
         position     => Item.selectionRange.start);

      Filter : LSP.File_Source_Locations.File_Source_Location_Sets.Set;

      ---------------------
      -- Process_Context --
      ---------------------

      procedure Process_Context (C : LSP.Ada_Contexts.Context) is
         Definition : Defining_Name;
      begin
         Definition := Self.Imprecise_Resolve_Name (C, Position);

         --  Attempt to resolve the name, return no results if we can't or if
         --  the name does not resolve to a callable object, like a subprogram
         --  or an entry.

         if not Definition.Is_Null
           and then Definition.P_Basic_Decl.P_Is_Subprogram
           and then not Self.Is_Canceled.all
         then
            Call_Hierarchy.Find_Outgoing_Calls
              (Self, Response, Filter, Definition);
         end if;
      end Process_Context;

   begin
      --  Find the references in all contexts
      for C of Self.Contexts_For_Position (Position) loop
         Process_Context (C.all);

         exit when Self.Is_Canceled.all;
      end loop;

      Self.Sender.On_OutgoingCalls_Response (Id, Response);
   end On_OutgoingCalls_Request;

   -------------------------------------
   -- On_PrepareCallHierarchy_Request --
   -------------------------------------

   overriding procedure On_PrepareCallHierarchy_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.CallHierarchyPrepareParams)
   is
      Response : LSP.Structures.CallHierarchyItem_Vector;

      C : constant LSP.Ada_Context_Sets.Context_Access :=
        Self.Contexts.Get_Best_Context (Value.textDocument.uri);
      --  For the PrepareCallHierarchy request, we're only interested in the
      --  "best" response value, not in the list of values for all contexts

      Name : constant Libadalang.Analysis.Defining_Name :=
        Self.Imprecise_Resolve_Name (C.all, Value);

      Decl : Libadalang.Analysis.Basic_Decl;
      Next : Libadalang.Analysis.Basic_Decl;
   begin
      if not Name.Is_Null then
         Decl := Name.P_Basic_Decl;

         if not Decl.Is_Null and then Decl.P_Is_Subprogram then

            Next := Decl.P_Next_Part_For_Decl;
            Decl := (if Next.Is_Null then Decl else Next);

            declare
               Span : constant LSP.Structures.A_Range :=
                 Self.To_LSP_Range (Decl);

               Node : constant Libadalang.Analysis.Defining_Name :=
                 Decl.P_Defining_Name;

               --  In case the Defining_Name is a Dotted_Name then we need
               --  to point to the func which is the last.
               URI : constant LSP.Structures.DocumentUri :=
                 LSP.Utils.To_URI
                   (if Node.First_Child.Kind
                       in Libadalang.Common.Ada_Dotted_Name_Range
                    then Node.First_Child.As_Dotted_Name.F_Suffix
                    else Node);

               A_Range : constant LSP.Structures.A_Range :=
                 Self.To_LSP_Range
                   (if Node.First_Child.Kind
                       in Libadalang.Common.Ada_Dotted_Name_Range
                    then Node.First_Child.As_Dotted_Name.F_Suffix
                    else Node);

               Item : constant LSP.Structures.CallHierarchyItem :=
                 (name           => VSS.Strings.To_Virtual_String (Node.Text),
                  kind           => Utils.Get_Decl_Kind (Decl),
                  tags           => <>,
                  detail         => Utils.Node_Location_Image (Node),
                  uri            => URI,
                  a_range        => Span,
                  selectionRange => A_Range,
                  data           => <>);
            begin

               Response.Append (Item);
            end;
         end if;
      end if;

      Self.Sender.On_PrepareCallHierarchy_Response (Id, Response);
   end On_PrepareCallHierarchy_Request;

   ------------------------------
   -- On_PrepareRename_Request --
   ------------------------------

   overriding procedure On_PrepareRename_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.PrepareRenameParams)
   is
      Response : LSP.Structures.PrepareRenameResult_Or_Null;

      Context : constant LSP.Ada_Context_Sets.Context_Access :=
        Self.Contexts.Get_Best_Context (Value.textDocument.uri);
      --  For the prepareRename request, we're only interested in the "best"
      --  context to check that we are able to rename the name.

      Name_Node : constant Libadalang.Analysis.Name :=
        Laltools.Common.Get_Node_As_Name
          (Self.Get_Node_At (Context.all, Value));

      Defining_Name : Libadalang.Analysis.Defining_Name;

      Imprecise : Boolean := False;
   begin
      if not Name_Node.Is_Null then
         Defining_Name :=
           Resolve_Name
             (Self      => Self,
              Id        => Id,
              Context   => Context.all,
              Name_Node => Name_Node,
              Imprecise => Imprecise);
      end if;

      if not Name_Node.Is_Null
        and then not Defining_Name.Is_Null
        and then not Imprecise
      then
         --  Success only if the node is a name and can be resolved precisely
         Response :=
           (Is_Null => False,
            Value   =>
              (Kind      => LSP.Structures.Variant_1,
               Variant_1 => Self.To_LSP_Range (Name_Node)));
      end if;

      Self.Sender.On_PrepareRename_Response (Id, Response);
   end On_PrepareRename_Request;

   -----------------------
   -- On_Rename_Request --
   -----------------------

   overriding procedure On_Rename_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.RenameParams)
   is
      Response : LSP.Structures.WorkspaceEdit_Or_Null (Is_Null => False);

      Position : constant LSP.Structures.TextDocumentPositionParams :=
        (textDocument => Value.textDocument,
         position     => Value.position);

      Filter : LSP.Ada_Handlers.Renaming.Edit_Sets.Set;
      --  When iterating over all contexts (and therefore all projects), it's
      --  possible to encounter the same Text_Edit more than once, so this
      --  stores all the unique edits

      Errors : LAL_Refactor.Refactoring_Diagnostic_Vector;

   begin
      for C of Self.Contexts_For_Position (Position) loop
         declare
            Name_Node : constant Libadalang.Analysis.Name :=
              Laltools.Common.Get_Node_As_Name
                (Self.Get_Node_At (C.all, Position));
         begin
            LSP.Ada_Handlers.Renaming.Process_Context
              (Self,
               C,
               Name_Node,
               New_Name => Value.newName,
               Filter   => Filter,
               Result   => Response.Value,
               Errors   => Errors);

            if not Errors.Is_Empty then
               declare
                  use type LSP.Ada_Documents.Document_Access;
                  Template :
                    constant VSS.Strings.Templates.Virtual_String_Template :=
                      "Can't rename identifier '{}'";
                  Message  : constant VSS.Strings.Virtual_String :=
                    Template.Format
                      (LSP.Formatters.Texts.Image (Name_Node.Text));

                  Diagnostic : LSP.Structures.Diagnostic;
                  A_Range    : constant LSP.Structures.A_Range :=
                    Self.To_LSP_Range (Name_Node);
                  Document   : constant LSP.Ada_Documents.Document_Access :=
                    Get_Open_Document (Self, LSP.Utils.To_URI (Name_Node));
               begin
                  if Document /= null then
                     Diagnostic.a_range := A_Range;
                     Diagnostic.severity := LSP.Constants.Error;
                     Diagnostic.source := "Ada";

                     if Self.Client.Supports_Related_Diagnostics then

                        Diagnostic.message := Message;

                        for Problem of Errors loop
                           Diagnostic.relatedInformation.Append
                             (LSP.Structures.DiagnosticRelatedInformation'
                                (location =>
                                   C.To_LSP_Location
                                     (Problem.Filename,
                                      Self.To_LSP_Range
                                        (C.all,
                                         Problem.Filename,
                                         Problem.Location)),
                                 message  =>
                                   VSS.Strings.Conversions.To_Virtual_String
                                     (Problem.Info)));
                        end loop;
                     else
                        Diagnostic.message :=
                          VSS.Strings.Conversions.To_Virtual_String
                            (Errors.First_Element.Info);

                     end if;
                     Self.Publish_Diagnostics
                       (Document          => Document,
                        Other_Diagnostics =>
                          (LSP.Structures.Diagnostic_Vectors.Vector'
                             ([Diagnostic])
                           with null record));
                  end if;
                  exit;
               end;
            end if;
         end;
      end loop;

      if Errors.Is_Empty then
         Self.Sender.On_Rename_Response (Id, Response);
      else
         Self.Sender.On_Error_Response
           (Id,
            (code    => LSP.Constants.RequestFailed,
             message => <>));
      end if;
   end On_Rename_Request;

   ----------------------------
   -- On_Server_Notification --
   ----------------------------

   overriding procedure On_Server_Notification
     (Self  : in out Message_Handler;
      Value : LSP.Server_Notifications.Server_Notification'Class) is
   begin
      Value.Visit_Server_Receiver (Self);
   exception
      when E : Libadalang.Common.Property_Error =>
         --  Many LAL queries can raise Property_Error because sources can be
         --  inconsistent while they're being edited. We don't want those
         --  errors to be visible because they would create a lot of noise in
         --  the UX. But we still want to get a chance to investigate them when
         --  they indicate real problems, so we log them to the trace file.
         Self.Tracer.Trace_Exception
           (E,
            VSS.Strings.Conversions.To_Virtual_String
              ("Exception while handling "
               & Ada.Tags.Expanded_Name (Value'Tag)));

         if LSP.Env.Testing then
            Self.Sender.On_LogMessage_Notification
              ((LSP.Enumerations.Error,
                VSS.Strings.Conversions.To_Virtual_String
                  ("Exception while handling "
                   & Ada.Tags.Expanded_Name (Value'Tag))));
         end if;

      when E : others =>
         --  Errors other than Property_Error indicate real problems to
         --  investigate. But in the current state of the project these occur
         --  often and can create a lot of noise to the User.
         --
         --  So we choose not to report them to the User and only log them in
         --  the trace file for investigation when the problem is visible to
         --  the User by other means.
         --
         --  TODO consider sending errors to the client in testing campaigns to
         --  capture more issues
         --  TODO when the ALS is more stable and fewer errors occur, consider
         --  sending these errors through the LSP window/logMessage
         --  notification
         Self.Tracer.Trace_Exception
           (E,
            VSS.Strings.Conversions.To_Virtual_String
              ("Exception while handling "
               & Ada.Tags.Expanded_Name (Value'Tag)));

         if LSP.Env.Testing then
            Self.Sender.On_LogMessage_Notification
              ((LSP.Enumerations.Error,
                VSS.Strings.Conversions.To_Virtual_String
                  ("Exception while handling "
                   & Ada.Tags.Expanded_Name (Value'Tag))));
         end if;

   end On_Server_Notification;

   -----------------------
   -- On_Server_Request --
   -----------------------

   overriding procedure On_Server_Request
     (Self  : in out Message_Handler;
      Value : LSP.Server_Requests.Server_Request'Class)
   is
      package Canceled is new LSP.Generic_Cancel_Check (Value'Access, 127);
   begin
      if Value.Canceled then
         Self.Sender.On_Error_Response
           (Value.Id,
            (code    => LSP.Constants.RequestCancelled,
             message => "Request was canceled"));

         return;
      end if;

      Self.Implemented := True;
      Self.Is_Canceled := Canceled.Has_Been_Canceled'Unrestricted_Access;

      Value.Visit_Server_Receiver (Self);

      if not Self.Implemented then
         Self.Sender.On_Error_Response
           (Value.Id,
            (code    => LSP.Enumerations.MethodNotFound,
             message => "Not implemented"));
      end if;

   exception
      when E : Libadalang.Common.Property_Error =>
         --  Many LAL queries can raise Property_Error because sources can be
         --  inconsistent while they're being edited. We don't want those
         --  errors to be visible because they would create a lot of noise in
         --  the UX. But we still want to get a chance to investigate them when
         --  they indicate real problems, so we log them to the trace file.
         Self.Tracer.Trace_Exception
           (E,
            VSS.Strings.Conversions.To_Virtual_String
              ("Exception while handling "
               & Ada.Tags.Expanded_Name (Value'Tag)));

         --  Send an empty response to the client to mask the error.
         declare
            R : LSP.Ada_Empty_Handlers.Empty_Message_Handler (Self.Sender);
         begin
            Value.Visit_Server_Receiver (R);
         end;

         if LSP.Env.Testing then
            Self.Sender.On_LogMessage_Notification
              ((LSP.Enumerations.Error,
                VSS.Strings.Conversions.To_Virtual_String
                  ("Exception while handling "
                   & Ada.Tags.Expanded_Name (Value'Tag))));
         end if;

      when E : others =>
         declare
            Msg_Prefix : constant String :=
              "Exception while handling " & Ada.Tags.Expanded_Name (Value'Tag);
            Message    : constant VSS.Strings.Virtual_String :=
              VSS.Strings.Conversions.To_Virtual_String
                (Msg_Prefix
                 & Ada.Characters.Latin_1.LF
                 & Ada.Exceptions.Exception_Information (E));

         begin
            Self.Tracer.Trace_Exception
              (E, VSS.Strings.Conversions.To_Virtual_String (Msg_Prefix));

            --  Send an error response to the client.
            Self.Sender.On_Error_Response
              (Value.Id,
               (code    => LSP.Enumerations.InternalError,
                message => Message));

         end;

         if LSP.Env.Testing then
            Self.Sender.On_LogMessage_Notification
              ((LSP.Enumerations.Error,
                VSS.Strings.Conversions.To_Virtual_String
                  ("Exception while handling "
                   & Ada.Tags.Expanded_Name (Value'Tag))));
         end if;
   end On_Server_Request;

   -------------------------
   -- On_Shutdown_Request --
   -------------------------

   overriding procedure On_Shutdown_Request
     (Self : in out Message_Handler;
      Id   : LSP.Structures.Integer_Or_Virtual_String)
   is
      Result : LSP.Structures.Null_Record;

   begin
      Self.Shutdown := True;
      Self.Sender.On_Shutdown_Response (Id, Result);
   end On_Shutdown_Request;

   ------------------------------
   -- On_SignatureHelp_Request --
   ------------------------------

   overriding procedure On_SignatureHelp_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.SignatureHelpParams)
   is
      procedure Compute_Response;

      Response : LSP.Structures.SignatureHelp_Or_Null (Is_Null => False);

      ----------------------
      -- Compute_Response --
      ----------------------

      procedure Compute_Response is
         use Libadalang.Common;

         Context  : constant LSP.Ada_Context_Sets.Context_Access :=
           Self.Contexts.Get_Best_Context (Value.textDocument.uri);
         Document : constant LSP.Ada_Documents.Document_Access :=
           Self.Get_Open_Document (Value.textDocument.uri);
         Location : constant Langkit_Support.Slocs.Source_Location :=
           Document.To_Source_Location (Value.position);

         Position : LSP.Structures.Position := Value.position;
         Node     : Libadalang.Analysis.Ada_Node;
         Token    : Libadalang.Common.Token_Reference :=
           Document.Get_Token_At (Context.all, Position);
      begin
         Node := Document.Get_Node_At (Context.all, Position);

         if Value.context.Is_Set
           and then Value.context.Value.activeSignatureHelp.Is_Set
           and then
             LSP.Utils.Is_Type_Name (Laltools.Common.Get_Node_As_Name (Node))
         then
            --  Keep showing the previous signatures while the user writes
            --  a type conversion inside a call.
            Response.Value := Value.context.Value.activeSignatureHelp.Value;
            return;
         end if;

         --  Try to get signatures at the the cursor location
         --  i.e "Foo (1,|"

         LSP.Ada_Completions.Parameters.Propose_Signatures
           (Context         => Context,
            Node            => Node,
            Cursor          => Location,
            Prev_Signatures => Value.context,
            Res             => Response.Value);

         if Response.Value.signatures.Is_Empty then

            --  Retry to get matching signatures from the previous non whitespace/non comma
            --  token.
            --  This is more resilient on invalid code, since we'll have more chances to
            --  retrieve a valid CallExpr node, rather than an ErrorStmt one.
            --  i.e. "Foo (1, 2 + |" => "Foo (1, 2 +|" or "Foo (1, 2,|" => "Foo (1, 2|,"

            if Token /= No_Token
              and then Position.character > 0
              and then
                (Token.Data.Is_Trivia or else Token.Data.Kind = Ada_Comma)
            then
               declare
                  Prev_Token : constant Token_Reference :=
                    Libadalang.Common.Previous
                      (Token,
                       Exclude_Trivia => True);
               begin
                  Token :=
                    (if Prev_Token /= No_Token then Prev_Token else Token);

                  --  Recompute the position from the new token and retrieve
                  --  the corresponding node.
                  Position :=
                    LSP.Ada_Handlers.Locations.Start_Position (Token);
                  Node := Document.Get_Node_At (Context.all, Position);

                  --  Get the matching signatures
                  LSP.Ada_Completions.Parameters.Propose_Signatures
                    (Context         => Context,
                     Node            => Node,
                     Cursor          => Location,
                     Prev_Signatures => Value.context,
                     Res             => Response.Value);
               end;
            end if;
         end if;

         --  Retry to get signatures in the cursor position.
         --  It handles the edge case of nested function closing
         --  i.e. "Foo (Bar (1)|"

         if Response.Value.signatures.Is_Empty then
            Node := Document.Get_Node_At (Context.all, Value.position);
            LSP.Ada_Completions.Parameters.Propose_Signatures
              (Context         => Context,
               Node            => Node,
               Cursor          => Location,
               Prev_Signatures => Value.context,
               Res             => Response.Value);
         end if;
      end Compute_Response;

   begin
      Compute_Response;
      Self.Sender.On_SignatureHelp_Response (Id, Response);
   end On_SignatureHelp_Request;

   -----------------------
   -- On_Symbol_Request --
   -----------------------

   overriding procedure On_Symbol_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.WorkspaceSymbolParams)
   is
      use type Ada.Containers.Count_Type;

      procedure Send_Partial_Response;

      procedure On_Inaccessible_Name
        (File : GNATCOLL.VFS.Virtual_File;
         Name : Libadalang.Analysis.Defining_Name;
         Stop : in out Boolean);

      Names : LSP.Ada_Completions.Completion_Maps.Map;

      --------------------------
      -- On_Inaccessible_Name --
      --------------------------

      procedure On_Inaccessible_Name
        (File : GNATCOLL.VFS.Virtual_File;
         Name : Libadalang.Analysis.Defining_Name;
         Stop : in out Boolean) is
      begin
         --  Skip all names in open documents, because they could have
         --  stale references. Then skip already provided results.
         if not Self.Open_Documents.Contains (File)
           and then not Names.Contains (Name)
         then
            Names.Insert
              (Name,
               (Is_Dot_Call  => False,
                Is_Visible   => False,
                Use_Snippets => False,
                Pos          => <>,
                Weight       => <>));
         end if;

         Stop := Self.Is_Canceled.all;
      end On_Inaccessible_Name;

      Partial_Response_Sended : Boolean := False;

      ---------------------------
      -- Send_Partial_Response --
      ---------------------------

      procedure Send_Partial_Response is
         P : LSP.Structures.Symbol_Progress_Report (LSP.Structures.Variant_1);
         V : LSP.Structures.SymbolInformation_Vector renames P.Variant_1;
      begin
         if Self.Is_Canceled.all then
            return;
         end if;

         LSP.Ada_Handlers.Symbols.Write_Symbols (Self, Names, V);
         Names.Clear;

         Self.Sender.On_Symbol_Partial_Result
           (Token => Value.partialResultToken.Value,
            Value => P);

         Partial_Response_Sended := True;
      end Send_Partial_Response;

      use type LSP.Structures.Boolean_Optional;

      Pattern : constant LSP.Search.Search_Pattern'Class :=
        LSP.Search.Build
          (Pattern        => Value.query,
           Case_Sensitive => Value.case_sensitive = LSP.Constants.True,
           Whole_Word     => Value.whole_word = LSP.Constants.True,
           Negate         => Value.negate = LSP.Constants.True,
           Kind           =>
             (if Value.kind.Is_Set
              then Value.kind.Value
              else Self.Configuration.Workspace_Search));

      Response : LSP.Structures.Symbol_Result (LSP.Structures.Variant_1);

   begin
      for Context of Self.Contexts.Each_Context loop
         Context.Get_Any_Symbol
           (Pattern     => Pattern,
            Only_Public => False,
            Callback    => On_Inaccessible_Name'Access);

         exit when Self.Is_Canceled.all;

         if Value.partialResultToken.Is_Set and then Names.Length > 100 then
            Send_Partial_Response;
         end if;
      end loop;

      for Doc of Self.Open_Documents loop
         declare
            Context : constant LSP.Ada_Context_Sets.Context_Access :=
              Self.Contexts.Get_Best_Context (Doc.URI);
         begin
            Doc.Get_Any_Symbol
              (Context,
               Pattern,
               Ada.Containers.Count_Type'Last,
               False,
               Self.Is_Canceled,
               Names);

            exit when Self.Is_Canceled.all;

            if Value.partialResultToken.Is_Set and then Names.Length > 100 then
               Send_Partial_Response;
            end if;
         end;
      end loop;

      if Partial_Response_Sended then
         Send_Partial_Response;
      else
         LSP.Ada_Handlers.Symbols.Write_Symbols
           (Self, Names, Response.Variant_1);
      end if;

      Self.Sender.On_Symbol_Response (Id, Response);
   end On_Symbol_Request;

   -------------------------------
   -- On_TypeDefinition_Request --
   -------------------------------

   overriding procedure On_TypeDefinition_Request
     (Self  : in out Message_Handler;
      Id    : LSP.Structures.Integer_Or_Virtual_String;
      Value : LSP.Structures.TypeDefinitionParams)
   is

      Response  : LSP.Structures.Definition_Result (LSP.Structures.Variant_1);
      Vector    : LSP.Structures.Location_Vector renames Response.Variant_1;
      Filter    : LSP.File_Source_Locations.File_Source_Location_Sets.Set;
      Imprecise : Boolean := False;

      procedure Resolve_In_Context (Context : in out LSP.Ada_Contexts.Context);
      --  Utility function to gather results on one context

      ------------------------
      -- Resolve_In_Context --
      ------------------------

      procedure Resolve_In_Context (Context : in out LSP.Ada_Contexts.Context)
      is
         Name_Node : constant Libadalang.Analysis.Name :=
           Laltools.Common.Get_Node_As_Name
             (Self.Get_Node_At (Context, Value));

         Definition : Libadalang.Analysis.Defining_Name;
         Type_Decl  : Libadalang.Analysis.Base_Type_Decl;
      begin
         if Name_Node.Is_Null then
            return;
         end if;

         if Name_Node.P_Is_Defining then
            --  Special case if Name_Node is defining, for instance on the X in
            --      X : My_Type;
            declare
               Def_Name : constant Libadalang.Analysis.Defining_Name :=
                 Name_Node.P_Enclosing_Defining_Name;

               Type_Expr : constant Libadalang.Analysis.Type_Expr :=
                 Def_Name.P_Basic_Decl.P_Type_Expression;
            begin
               if not Type_Expr.Is_Null then
                  Definition :=
                    Resolve_Name
                      (Self      => Self,
                       Id        => Id,
                       Context   => Context,
                       Name_Node => Type_Expr.P_Type_Name,
                       Imprecise => Imprecise);
               end if;
            end;
         else
            --  Name_Node is not defining. In this case we can rely on
            --  P_Expression_Type.
            Type_Decl := Name_Node.P_Expression_Type;

            --  P_Expression_Type returns the entire expression: narrow the
            --  result down to the type declaration. Here we assume that the
            --  first defining name in this expression is the name of the type.
            if not Type_Decl.Is_Null then
               Definition := Type_Decl.P_Defining_Name;
            end if;
         end if;

         if not Definition.Is_Null then
            Self.Append_Location (Context, Vector, Filter, Definition);
         end if;
      end Resolve_In_Context;

   begin
      for Context of Self.Contexts_For_URI (Value.textDocument.uri) loop
         Resolve_In_Context (Context.all);

         exit when Self.Is_Canceled.all;
      end loop;

      Self.Sender.On_Definition_Response (Id, Response);
   end On_TypeDefinition_Request;

   ------------------------------
   -- Project_Predefined_Units --
   ------------------------------

   function Project_Predefined_Units
     (Self    : in out Message_Handler;
      Context : LSP.Ada_Contexts.Context)
      return Libadalang.Analysis.Analysis_Unit_Array
   is
      use Libadalang.Analysis;

      Units_Count      : constant Natural :=
        Self.Project_Predefined_Sources.Length;
      Predefined_Units : Analysis_Unit_Array (1 .. Units_Count);
      Index            : Natural := Predefined_Units'First;

   begin
      for Source in Self.Project_Predefined_Sources.Iterate loop
         Predefined_Units (Index) :=
           Context.Get_AU (LSP.Ada_File_Sets.File_Sets.Element (Source));
         Index := @ + 1;
      end loop;
      return Predefined_Units;
   end Project_Predefined_Units;

   -------------------------
   -- Publish_Diagnostics --
   -------------------------

   overriding procedure Publish_Diagnostics
     (Self              : in out Message_Handler;
      Document          : not null LSP.Ada_Documents.Document_Access;
      Other_Diagnostics : LSP.Structures.Diagnostic_Vector :=
        LSP.Structures.Empty;
      Force             : Boolean := False)
   is
      Changed : Boolean := False;
      Diag    : LSP.Structures.PublishDiagnosticsParams;
   begin
      Document.Get_Errors
        (Context => Self.Contexts.Get_Best_Context (Document.URI).all,
         Changed => Changed,
         Errors  => Diag.diagnostics,
         Force   => Force);

      if Force or else Changed or else not Other_Diagnostics.Is_Empty then
         Diag.uri := Document.URI;
         Diag.diagnostics.Append_Vector (Other_Diagnostics);
         Self.Sender.On_PublishDiagnostics_Notification (Diag);
      end if;
   end Publish_Diagnostics;

   -------------------------
   -- Publish_Diagnostics --
   -------------------------

   procedure Publish_Diagnostics
     (Self  : in out Message_Handler;
      Force : Boolean := False)
   is
      use GNATCOLL.VFS;

      Diag        : LSP.Structures.PublishDiagnosticsParams;
      Changed     : Boolean;
      Target_File : Virtual_File;
   begin
      --  Retrieve all the workspace diagnostics and publish them.
      Changed :=
        (for some Source of Self.Workspace_Diagnostic_Sources =>
           Source.Has_New_Diagnostic);

      if Changed or else Force then
         --  First clear any currently published workspace diagnostics
         for File of Self.Workspace_Diagnostic_Files loop
            Self.Sender.On_PublishDiagnostics_Notification
              (LSP.Structures.PublishDiagnosticsParams'
                 (uri    =>
                    (VSS.Strings.Conversions.To_Virtual_String
                       (URIs.Conversions.From_File (File.Display_Full_Name))
                     with null record),
                  others => <>));
         end loop;

         Self.Workspace_Diagnostic_Files.Clear;

         --  Query all the workspace diagnostic sources, and publish
         --  diagnostics on their target file, if any
         for Source of Self.Workspace_Diagnostic_Sources loop
            Source.Get_Diagnostics
              (Diagnostics => Diag.diagnostics,
               Target_File => Target_File);

            --  We have some diagnostics: publish them
            if not Diag.diagnostics.Is_Empty then
               Self.Workspace_Diagnostic_Files.Include (Target_File);

               Diag.uri :=
                 (VSS.Strings.Conversions.To_Virtual_String
                    (URIs.Conversions.From_File
                       (Target_File.Display_Full_Name))
                  with null record);
               Self.Sender.On_PublishDiagnostics_Notification (Diag);

               Diag.diagnostics.Clear;
            end if;
         end loop;
      end if;
   end Publish_Diagnostics;

   -------------------------
   -- Refresh_Diagnostics --
   -------------------------

   overriding procedure Refresh_Diagnostics (Self : in out Message_Handler) is
   begin
      --  Refresh diagnostics for all open documents
      for Document of Self.Open_Documents loop
         Self.Publish_Diagnostics
           (Document => LSP.Ada_Documents.Document_Access (Document),
            Force    => True);
      end loop;

      --  Refresh diagnostics for the workspace itself
      Self.Publish_Diagnostics (Force => True);

      --  Enqueue semantic diagnostics after all the document and
      --  workspace diagnostics have been refreshed.
      Self.Enqueue_Semantic_Diagnostics;
   end Refresh_Diagnostics;

   --------------------
   -- Reload_Project --
   --------------------

   overriding procedure Reload_Project (Self : in out Message_Handler) is
   begin
      LSP.Ada_Handlers.Project_Loading.Reload_Project (Self);
   end Reload_Project;

   ------------------
   -- Resolve_Name --
   ------------------

   function Resolve_Name
     (Self      : in out Message_Handler;
      Id        : LSP.Structures.Integer_Or_Virtual_String;
      Context   : in out LSP.Ada_Contexts.Context;
      Name_Node : Libadalang.Analysis.Name;
      Imprecise : out Boolean) return Libadalang.Analysis.Defining_Name
   is
      Definition  : Libadalang.Analysis.Defining_Name;
      Result_Kind : Libadalang.Common.Ref_Result_Kind;
      Trace       : constant GNATCOLL.Traces.Trace_Handle :=
        LSP.GNATCOLL_Tracers.Handle
          (Self.Tracer.all,
           Debug => True);
      Id_Image    : constant String :=
        (if Id.Is_Integer then Id.Integer'Image else "<string>");
   begin
      Imprecise := False;

      if Name_Node.Is_Null then
         --  Internal tracing of resolve on null node
         Self.Tracer.Trace ("Can't resolve null node for request " & Id_Image);
         return Libadalang.Analysis.No_Defining_Name;
      end if;

      --  Find the definition
      Definition :=
        Laltools.Common.Resolve_Name (Name_Node, Trace, Result_Kind);

      if Result_Kind in Libadalang.Common.Error then
         declare
            use type LSP.Ada_Documents.Document_Access;
            Err_Msg    : constant String :=
              "Failed to resolve " & Name_Node.Image;
            Diagnostic : LSP.Structures.Diagnostic;
            URI        : constant LSP.Structures.DocumentUri :=
              LSP.Utils.To_URI (Name_Node);
            A_Range    : constant LSP.Structures.A_Range :=
              Self.To_LSP_Range (Name_Node);
            Document   : constant LSP.Ada_Documents.Document_Access :=
              Get_Open_Document (Self, URI);
         begin
            if Document /= null then
               --  Internal tracing of failed resolution with context info
               Self.Tracer.Trace_Debug
                 (Err_Msg
                  & " in context "
                  & VSS.Strings.Conversions.To_UTF_8_String (Context.Id)
                  & " for request "
                  & Id_Image);

               --  Send a diagnostic for the user
               Diagnostic.a_range := A_Range;
               Diagnostic.severity := LSP.Constants.Error;
               Diagnostic.source := "Ada";
               --  Diagnostics are shown to the user so show a simple
               --  representation of Namer_Node
               Diagnostic.message :=
                 VSS.Strings.Conversions.To_Virtual_String
                   ("Failed to resolve "
                    & Langkit_Support.Text.To_UTF8 (Name_Node.Text)
                    & Ada.Characters.Latin_1.LF
                    & "Please check the output of the following command:"
                    & Ada.Characters.Latin_1.LF
                    & "   lal_nameres -P "
                    & String
                        (Self
                           .Project_Tree
                           .Root_Project
                           .Path_Name
                           .Filesystem_String)
                    & " --all --only-show-failures "
                    & VSS.Strings.Conversions.To_UTF_8_String (URI));

               Self.Publish_Diagnostics
                 (Document          => Document,
                  Other_Diagnostics =>
                    (LSP.Structures.Diagnostic_Vectors.Vector'([Diagnostic])
                     with null record));
            end if;
            --  Inform the client that the request failed
            Self.Sender.On_Error_Response
              (Id,
               (code    =>
                  LSP.Enumerations.ErrorCodes (LSP.Enumerations.RequestFailed),
                message =>
                  VSS.Strings.Conversions.To_Virtual_String (Err_Msg)));

            return Libadalang.Analysis.No_Defining_Name;
         end;

      elsif Result_Kind in Libadalang.Common.Imprecise then
         --  Internal tracing of imprecise resolving
         Self.Tracer.Trace_Debug
           ("Imprecise result when resolving "
            & Name_Node.Image
            & " in context "
            & VSS.Strings.Conversions.To_UTF_8_String (Context.Id)
            & " for request "
            & Id_Image);
         Imprecise := True;
      end if;

      return Definition;
   end Resolve_Name;

   ----------------------------------
   -- Semantic_Diagnostics_Enabled --
   ----------------------------------

   function Semantic_Diagnostics_Enabled
     (Self : Message_Handler'Class) return Boolean is
   begin
      return Self.Configuration.Semantic_Diagnostics_Enabled;
   end Semantic_Diagnostics_Enabled;

   -------------------
   -- Send_Messages --
   -------------------

   overriding procedure Send_Messages
     (Self     : Message_Handler;
      Show     : Boolean;
      Messages : VSS.String_Vectors.Virtual_String_Vector;
      Severity : LSP.Enumerations.MessageType;
      File     : GNATCOLL.VFS.Virtual_File)
   is
      use GNATCOLL.VFS;
      use VSS.Strings;
      Prefix : constant VSS.Strings.Virtual_String :=
        (if File /= No_File
         then
           VSS.Strings.Virtual_String (Self.To_URI (File.Display_Full_Name))
           & ": "
         else "");
   begin
      for Message of Messages loop
         if Show then
            Self.Sender.On_ShowMessage_Notification
              ((Severity, Prefix & Message));
         end if;

         Self.Sender.On_LogMessage_Notification ((Severity, Prefix & Message));
         Self.Tracer.Trace_Debug_Text (Message);
      end loop;
   end Send_Messages;

   -----------------------
   -- Set_Configuration --
   -----------------------

   overriding procedure Set_Configuration
     (Self  : in out Message_Handler;
      Value : LSP.Ada_Configurations.Configuration'Class) is
   begin
      Tracer_Config.Trace ("Setting configuration: " & Value'Image);

      Self.Configuration := LSP.Ada_Configurations.Configuration (Value);

      --  The base configuration is still the default one, meaning that
      --  we did not receive any user configuration previously: use
      --  the new configuration as the base one.
      if not Self.Base_Configuration_Received then
         Self.Base_Configuration := Self.Configuration;
         Self.Base_Configuration_Received := True;
      end if;
   end Set_Configuration;

   -------------------------------------
   -- Source_Info_Diagnostics_Enabled --
   -------------------------------------

   function Source_Info_Diagnostics_Enabled
     (Self : Message_Handler'Class) return Boolean is
   begin
      return Self.Configuration.Source_Info_Diagnostics_Enabled;
   end Source_Info_Diagnostics_Enabled;

   ------------------
   -- To_LSP_Range --
   ------------------

   function To_LSP_Range
     (Self    : in out Message_Handler'Class;
      Context : LSP.Ada_Contexts.Context;
      File    : String;
      Sloc    : Langkit_Support.Slocs.Source_Location_Range)
      return LSP.Structures.A_Range
   is
      use type LSP.Ada_Documents.Document_Access;

      URI : constant LSP.Structures.DocumentUri := LSP.Utils.To_URI (File);

      Doc : constant LSP.Ada_Documents.Document_Access :=
        Self.Get_Open_Document (URI);
   begin
      if Doc /= null then
         return Doc.To_A_Range (Sloc);

      else
         return To_LSP_Range
                  (Context.Get_AU (GNATCOLL.VFS.Create_From_UTF8 (File)),
                   Sloc);
      end if;
   end To_LSP_Range;

   ------------------
   -- To_LSP_Range --
   ------------------

   function To_LSP_Range
     (Self : in out Message_Handler'Class;
      Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : Langkit_Support.Slocs.Source_Location_Range)
      return LSP.Structures.A_Range
   is
      use type LSP.Ada_Documents.Document_Access;

      URI : constant LSP.Structures.DocumentUri :=
        LSP.Utils.To_URI (Unit.Get_Filename);

      Doc : constant LSP.Ada_Documents.Document_Access :=
        Self.Get_Open_Document (URI);
   begin
      return
        (if Doc /= null
         then Doc.To_A_Range (Sloc)
         else To_LSP_Range (Unit, Sloc));
   end To_LSP_Range;

   ------------------
   -- To_LSP_Range --
   ------------------

   overriding function To_LSP_Range
     (Self  : in out Message_Handler;
      Unit  : Libadalang.Analysis.Analysis_Unit;
      Token : Libadalang.Common.Token_Reference) return LSP.Structures.A_Range
   is (Self.To_LSP_Range
         (Unit,
          Libadalang.Common.Sloc_Range (Libadalang.Common.Data (Token))));

   ------------------
   -- To_LSP_Range --
   ------------------

   function To_LSP_Range
     (Unit : Libadalang.Analysis.Analysis_Unit;
      Sloc : Langkit_Support.Slocs.Source_Location_Range)
      return LSP.Structures.A_Range
   is
      Result : LSP.Structures.A_Range :=
        (start  =>
           (line      => Positive (Sloc.Start_Line) - 1,
            character => 0),
         an_end =>
           (line      => Positive (Sloc.End_Line) - 1,
            character => 0));
   begin
      declare
         use type Langkit_Support.Slocs.Column_Number;

         Line : constant VSS.Strings.Virtual_String :=
           VSS.Strings.To_Virtual_String
             (Unit.Get_Line (Positive (Sloc.Start_Line)));

         Cursor : VSS.Strings.Character_Iterators.Character_Iterator :=
           Line.Before_First_Character;

      begin
         for J in 1 .. Sloc.Start_Column loop
            exit when not Cursor.Forward;
         end loop;

         Result.start.character := Natural (Cursor.First_UTF16_Offset);

         if Result.start.line = Result.an_end.line then
            for J in Sloc.Start_Column .. Sloc.End_Column - 1 loop
               exit when not Cursor.Forward;
            end loop;

            Result.an_end.character := Natural (Cursor.First_UTF16_Offset);

            return Result;
         end if;
      end;

      declare
         Line : constant VSS.Strings.Virtual_String :=
           VSS.Strings.To_Virtual_String
             (Unit.Get_Line (Positive (Sloc.End_Line)));

         Cursor : VSS.Strings.Character_Iterators.Character_Iterator :=
           Line.Before_First_Character;

      begin
         for J in 1 .. Sloc.End_Column loop
            exit when not Cursor.Forward;
         end loop;

         Result.an_end.character := Natural (Cursor.First_UTF16_Offset);

         return Result;
      end;
   end To_LSP_Range;

   -----------------------
   -- To_Workspace_Edit --
   -----------------------

   function To_Workspace_Edit
     (Self   : in out Message_Handler'Class;
      Edits  : LAL_Refactor.Refactoring_Edits;
      Rename : Boolean := False) return LSP.Structures.WorkspaceEdit
   is
      use LAL_Refactor;
      use LSP.Structures;
      use Ada.Strings.Unbounded;

      File_URI          : LSP.Structures.DocumentUri;
      Text_Edits        : LSP.Structures.TextEdit_Vector;
      Text_Edits_Cursor : Text_Edit_Ordered_Maps.Cursor :=
        Edits.Text_Edits.First;

      function To_TextEdit
        (E : LAL_Refactor.Text_Edit) return LSP.Structures.TextEdit
      is (LSP.Structures.TextEdit'
            (LSP.Utils.To_Range (E.Location),
             VSS.Strings.Conversions.To_Virtual_String (E.Text)));

      function To_VersionedTextDocId
        (Filepath : Unbounded_String;
         Version  : Integer := 0)
         return OptionalVersionedTextDocumentIdentifier
      is ((uri     => Self.To_URI (To_String (Filepath)),
           version =>
             (Is_Null => False,
              Value   => Version)));
      --  Create a URI and initialise a version number
   begin
      return WE : LSP.Structures.WorkspaceEdit do
         --  Resource operations are only supported if
         --  `workspace.workspaceEdit.documentChanges` is True since they
         --  must be sent in the `documentChanges` field.
         --  `workspace.workspaceEdit.resourceOperations` client capability
         --  must be checked in order to know which kind of operations are
         --  supported.

         --  Resource operations must be included before text edits
         --  While textEdits are applied in a bottom-up order,
         --  documentChanges (a list of resource or text edits)
         --  must include resource operations first.
         --  TODO : check for clashes between different resource operations
         --  e.g. if a file must be deleted first

         --  File creations

         if Self.Client.Versioned_Documents
           and then Self.Client.Resource_Create_Supported
         then
            for New_File of Edits.File_Creations loop
               --  Add CreateFile edit first, then any content
               WE.documentChanges.Append
                 (documentChanges_OfWorkspaceEdit_Item'
                    ((Kind   => create,
                      create =>
                        CreateFile'
                          (uri    =>
                             Self.To_URI (To_String (New_File.Filepath)),
                           kind   => "create",
                           others => <>))));

               --  Now file content can be added
               --  as a separate textEdit
               --  This must be added AFTER CreateFile
               --  so the newly created URI points to something
               if New_File.Content not in Null_Unbounded_String then
                  declare
                     Annotated_Edits : TextEdit_Or_AnnotatedTextEdit_Vector;
                     Content         : constant TextEdit :=
                       TextEdit'
                         (a_range => ((0, 0), (0, 0)),
                          newText =>
                            VSS.Strings.Conversions.To_Virtual_String
                              (New_File.Content));
                     --  Insert edit at top of empty file
                  begin
                     Annotated_Edits.Append
                       (TextEdit_Or_AnnotatedTextEdit'
                          (Is_TextEdit => True,
                           TextEdit    => Content));
                     --  As we just created file,
                     --  bump version number when editing it
                     WE.documentChanges.Append
                       (documentChanges_OfWorkspaceEdit_Item'
                          ((Kind      => Variant_1,
                            Variant_1 =>
                              TextDocumentEdit'
                                (edits        => Annotated_Edits,
                                 textDocument =>
                                   To_VersionedTextDocId
                                     (New_File.Filepath, 1)))));
                  end;
               end if;
            end loop;
         end if;

         --  File deletions

         if Self.Client.Versioned_Documents then
            for Item of Edits.File_Deletions loop
               File_URI := Self.To_URI (To_String (Item));

               if Rename and then Self.Client.Resource_Rename_Supported then

                  WE.documentChanges.Append
                    (documentChanges_OfWorkspaceEdit_Item'
                       ((Kind   => LSP.Structures.rename,
                         rename =>
                           LSP.Structures.RenameFile'
                             (oldUri => File_URI,
                              newUri => File_URI & ".bak",
                              kind   => "rename",
                              others => <>))));

               elsif not Rename and then Self.Client.Resource_Delete_Supported
               then

                  WE.documentChanges.Append
                    (documentChanges_OfWorkspaceEdit_Item'
                       ((Kind   => LSP.Structures.delete,
                         delete =>
                           LSP.Structures.DeleteFile'
                             (uri    => File_URI,
                              kind   => "delete",
                              others => <>))));

               end if;
            end loop;
         end if;

         --  File renames

         if Self.Client.Versioned_Documents
           and then Self.Client.Resource_Rename_Supported
         then
            for File_Rename of Edits.File_Renames loop
               WE.documentChanges.Append
                 (documentChanges_OfWorkspaceEdit_Item'
                    ((Kind   => LSP.Structures.rename,
                      rename =>
                        LSP.Structures.RenameFile'
                          (oldUri =>
                             Self.To_URI (To_String (File_Rename.Filepath)),
                           newUri =>
                             Self.To_URI (To_String (File_Rename.New_Name)),
                           kind   => "rename",
                           others => <>))));
            end loop;
         end if;
         --  Text edits

         while Text_Edit_Ordered_Maps.Has_Element (Text_Edits_Cursor) loop
            Text_Edits.Clear;

            for Edit of Text_Edit_Ordered_Maps.Element (Text_Edits_Cursor) loop
               Text_Edits.Append (To_TextEdit (Edit));
            end loop;

            File_URI :=
              Self.To_URI (Text_Edit_Ordered_Maps.Key (Text_Edits_Cursor));

            Self.Append_Text_Edits
              (Edit       => WE,
               URI        => File_URI,
               Text_Edits => Text_Edits,
               Annotation =>
                 (Is_Set => True,
                  Value  => <>));

            Text_Edit_Ordered_Maps.Next (Text_Edits_Cursor);
         end loop;

      end return;
   end To_Workspace_Edit;

   ---------------------
   -- Trace_Exception --
   ---------------------

   overriding procedure Trace_Exception
     (Self    : Message_Handler;
      Error   : Ada.Exceptions.Exception_Occurrence;
      Message : VSS.Strings.Virtual_String := VSS.Strings.Empty_Virtual_String)
   is
   begin
      Self.Tracer.Trace_Exception (Error, Message);
   end Trace_Exception;

   ----------------------
   -- Get_Trace_Handle --
   ----------------------

   overriding function Get_Trace_Handle
     (Self  : Message_Handler;
      Debug : Boolean := False) return GNATCOLL.Traces.Trace_Handle
   is (LSP.GNATCOLL_Tracers.Handle (Self.Tracer.all, Debug));

end LSP.Ada_Handlers;
