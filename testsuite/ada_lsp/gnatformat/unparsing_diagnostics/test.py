"""Report layout loading failures instead of formatting with a default layout."""

import os
from pathlib import Path

from drivers.lsp_ada_requests import apply_text_edits
from drivers.pylsp import (
    ALSClientServerConfig,
    ALSLanguageClient,
    ALSSettings,
    URI,
    assertEqual,
    test,
)
from lsprotocol.types import (
    ApplyWorkspaceEditParams,
    ApplyWorkspaceEditResult,
    ClientCapabilities,
    CompletionClientCapabilities,
    CompletionClientCapabilitiesCompletionItemType,
    CompletionList,
    CompletionParams,
    DidChangeTextDocumentParams,
    DocumentFormattingParams,
    DocumentRangeFormattingParams,
    ExecuteCommandParams,
    FormattingOptions,
    InitializeParams,
    InsertTextFormat,
    InsertTextMode,
    Position,
    Range,
    TextDocumentClientCapabilities,
    TextDocumentContentChangeEvent_Type2,
    TextDocumentIdentifier,
    TextEdit,
    VersionedTextDocumentIdentifier,
    WorkspaceClientCapabilities,
)
from pygls.exceptions import JsonRpcException


SEMANTIC_LAYOUT = (
    "semantic_layout_with_a_long_name_to_check_that_the_complete_configuration_"
    "diagnostic_is_returned_to_the_client_without_truncation.json"
)


class RangeFormattingSettings(ALSSettings):
    rangeFormatting: dict[str, str]


@test(als_settings={"projectFile": "default.gpr"})
async def formatting_errors(lsp: ALSLanguageClient):
    await check_formatting_errors(lsp)


@test(
    als_settings=RangeFormattingSettings(
        projectFile="default.gpr",
        rangeFormatting={"formatChoice": "narrow"},
    )
)
async def narrow_formatting_errors(lsp: ALSLanguageClient):
    await check_formatting_errors(lsp)


async def check_formatting_errors(lsp: ALSLanguageClient):
    options = FormattingOptions(tab_size=3, insert_spaces=True)
    span = Range(Position(1, 0), Position(3, 0))

    for name, override, diagnostic in (
        ("syntax", "syntax.json", "3:1:"),
        ("syntax_again", "syntax.json", "3:1:"),
        ("semantic", SEMANTIC_LAYOUT, "invalid node name: NoSuchNode"),
        ("missing", "missing.json", "missing.json"),
        (
            "non_object",
            "non_object.json",
            "unparsing configuration must be a JSON object",
        ),
    ):
        filename = name + ".adb"
        document = TextDocumentIdentifier(lsp.didOpenFile(filename))
        previous = None

        # Ask twice with each formatting mode. The cached error must keep
        # the file path and the details of the layout error.
        for _ in range(2):
            for range_formatting in (False, True):
                try:
                    if range_formatting:
                        await lsp.text_document_range_formatting_async(
                            DocumentRangeFormattingParams(document, span, options)
                        )

                    else:
                        await lsp.text_document_formatting_async(
                            DocumentFormattingParams(document, options)
                        )

                except JsonRpcException as error:
                    assertEqual(error.code, -32803)  # RequestFailed
                    assert error.message.startswith(
                        "GNATformat: could not load unparsing configuration for "
                        + filename
                    ), error.message
                    assert (
                        "Layout override: " + str(Path(override).resolve())
                        in error.message
                    ), error.message
                    assert diagnostic in error.message, error.message

                    if name == "semantic":
                        assert len(error.message) > 200

                    if previous is not None:
                        assertEqual(error.message, previous)

                    previous = error.message

                else:
                    raise AssertionError("Expected a layout loading error")

    # A bad layout for one file must not stop formatting other files.
    document = TextDocumentIdentifier(lsp.didOpenFile("valid.adb"))
    expected = "procedure Valid is\nbegin\n   null;\nend Valid;\n"

    for edits in (
        await lsp.text_document_formatting_async(
            DocumentFormattingParams(document, options)
        ),
        await lsp.text_document_range_formatting_async(
            DocumentRangeFormattingParams(document, span, options)
        ),
    ):
        assert edits, "expected edits for a valid configuration"
        assertEqual(apply_text_edits(Path("valid.adb").read_text(), edits), expected)


@test(
    config=ALSClientServerConfig(
        [os.environ.get("ALS", "ada_language_server"), "--tracefile=traces.cfg"]
    ),
    initialize=False,
)
async def preserve_completion(lsp: ALSLanguageClient):
    await lsp.initialize_session(
        InitializeParams(
            capabilities=ClientCapabilities(
                workspace=WorkspaceClientCapabilities(apply_edit=True),
                text_document=TextDocumentClientCapabilities(
                    completion=CompletionClientCapabilities(
                        completion_item=CompletionClientCapabilitiesCompletionItemType(
                            snippet_support=True
                        )
                    )
                ),
            ),
            root_uri=URI("."),
            initialization_options={
                "ada": {"projectFile": "default.gpr", "useCompletionSnippets": True}
            },
        )
    )

    uri = lsp.didOpenFile("snippet.adb")

    result = await lsp.text_document_completion_async(
        CompletionParams(TextDocumentIdentifier(uri), Position(3, 9))
    )

    assert isinstance(result, CompletionList)
    item = next(item for item in result.items if item.label == "Call_Me")
    expected = "Call_Me (${1:A : out Integer}, ${2:B : in out Integer})$0"

    # The bad layout must not prevent ALS from returning the raw snippet.
    assertEqual(item.insert_text, expected)
    assertEqual(
        item.text_edit,
        TextEdit(Range(Position(3, 3), Position(3, 9)), expected),
    )
    assert item.insert_text_format == InsertTextFormat.Snippet
    assert item.insert_text_mode == InsertTextMode.AsIs
    assert item.command is not None
    assert item.command.command == "als-format-completion"

    unexpected_edits: list[ApplyWorkspaceEditParams] = []

    @lsp.feature("workspace/applyEdit")
    def record_edits(params: ApplyWorkspaceEditParams) -> ApplyWorkspaceEditResult:
        # Save any edits so the test can report them after ALS replies.
        unexpected_edits.append(params)
        return ApplyWorkspaceEditResult(applied=False)

    # Send the accepted text. For example, ${1:A : out Integer} inserts
    # A : out Integer. The final $0 tab stop inserts no text.
    lsp.text_document_did_change(
        DidChangeTextDocumentParams(
            VersionedTextDocumentIdentifier(uri=uri, version=1),
            [
                TextDocumentContentChangeEvent_Type2(
                    "procedure Snippet is\n"
                    "   procedure Call_Me "
                    "(A : out Integer; B : in out Integer) is null;\n"
                    "begin\n"
                    "   Call_Me (A : out Integer, B : in out Integer);\n"
                    "end Snippet;\n"
                )
            ],
        )
    )

    # Run the real command twice. The second call uses the cached layout error.
    # ALS sends edits before the command reply, so this check needs no delay.
    for _ in range(2):
        await lsp.workspace_execute_command_async(
            ExecuteCommandParams(item.command.command, item.command.arguments)
        )

        assert not unexpected_edits, unexpected_edits
