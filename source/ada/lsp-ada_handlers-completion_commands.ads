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
--
--  Format an inserted completion and apply its optional auto-import edits.

with LSP.Ada_Commands;
with LSP.Errors;
with LSP.Server_Jobs;
with VSS.Strings;

package LSP.Ada_Handlers.Completion_Commands is

   type Command is new LSP.Ada_Commands.Command with private;

   function To_LSP_Command
     (Where       : LSP.Structures.TextDocumentPositionParams;
      Text        : VSS.Strings.Virtual_String;
      Offset      : Natural;
      Is_Snippet  : Boolean;
      Auto_Import : LSP.Structures.Command_Optional)
      return LSP.Structures.Command;

private

   type Command is new LSP.Ada_Commands.Command with record
      Where            : LSP.Structures.TextDocumentPositionParams;
      --  Start of the text inserted by the completion item.
      Text             : VSS.Strings.Virtual_String;
      --  Original completion text, including placeholders for snippets.
      Offset           : Natural := 0;
      --  Zero-based character column for continuation-line indentation.
      Is_Snippet       : Boolean := True;
      Import_Arguments : LSP.Structures.LSPAny_Vector;
      --  Arguments of the existing auto-import command, when present.
   end record;

   overriding function Create
     (Any : not null access LSP.Structures.LSPAny_Vector) return Command;

   overriding procedure Execute
     (Self     : Command;
      Handler  : not null access LSP.Ada_Handlers.Message_Handler'Class;
      Response : in out LSP.Structures.LSPAny_Or_Null;
      Error    : in out LSP.Errors.ResponseError_Optional);

   overriding function Priority
     (Self : Command) return LSP.Server_Jobs.Job_Priority
   is (LSP.Server_Jobs.Fence);

   for Command'External_Tag use "als-format-completion";

end LSP.Ada_Handlers.Completion_Commands;
