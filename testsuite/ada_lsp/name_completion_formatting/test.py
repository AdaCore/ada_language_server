"""Check name completions before their formatting command runs."""

import os
from pathlib import Path

from drivers import pylsp
from lsprotocol.types import (
    ClientCapabilities,
    CompletionClientCapabilities,
    CompletionClientCapabilitiesCompletionItemType,
    CompletionList,
    CompletionParams,
    InitializeParams,
    InsertTextFormat,
    InsertTextMode,
    Position,
    Range,
    TextDocumentClientCapabilities,
    TextDocumentIdentifier,
    TextEdit,
)

CONFIG = pylsp.ALSClientServerConfig(
    [os.environ.get("ALS", "ada_language_server"), "--tracefile=traces.cfg"]
)


async def check_completions(
    lsp: pylsp.ALSLanguageClient,
    snippet_support: bool = True,
    use_snippets: bool = True,
    threshold: int = 3,
) -> None:
    await lsp.initialize_session(
        InitializeParams(
            capabilities=ClientCapabilities(
                text_document=TextDocumentClientCapabilities(
                    completion=CompletionClientCapabilities(
                        completion_item=CompletionClientCapabilitiesCompletionItemType(
                            snippet_support=snippet_support
                        )
                    )
                )
            ),
            root_uri=pylsp.URI("."),
            initialization_options={
                "ada": {
                    "useCompletionSnippets": use_snippets,
                    "namedNotationThreshold": threshold,
                    "enableIndexing": False,
                }
            },
        )
    )

    uri = lsp.didOpenFile("main.adb")
    lines = Path("main.adb").read_text().splitlines()

    # Named arguments show the type and mode, for example ${2:out Integer}.
    # Positional arguments also show the name, for example ${1:A : out Integer}.
    named_arguments = (
        "First_Long_Parameter => ${1:Integer}, "
        "Second_Long_Parameter => ${2:out Integer}, "
        "Third_Long_Parameter => ${3:in out Integer}, "
        "Fourth_Long_Parameter => ${4:Integer}, "
        "Fifth_Long_Parameter => ${5:Integer}, "
        "Sixth_Long_Parameter => ${6:Integer}, "
        "Seventh_Long_Parameter => ${7:Integer}, "
        "Eighth_Long_Parameter => ${8:Integer}"
    )
    positional_arguments = (
        "${1:First_Long_Parameter : Integer}, "
        "${2:Second_Long_Parameter : out Integer}, "
        "${3:Third_Long_Parameter : in out Integer}, "
        "${4:Fourth_Long_Parameter : Integer}, "
        "${5:Fifth_Long_Parameter : Integer}, "
        "${6:Sixth_Long_Parameter : Integer}, "
        "${7:Seventh_Long_Parameter : Integer}, "
        "${8:Eighth_Long_Parameter : Integer}"
    )
    long_arguments = named_arguments if threshold else positional_arguments
    short_arguments = "${1:A : out Integer}, ${2:B : in out Integer}"

    # Source line, completion label, replacement column, and snippet arguments.
    # Methods must omit Self: Obj.Long_Method already supplies that argument.
    cases = [
        ("   Long_N;", "Long_Name", 3, long_arguments),
        ("   Small_N;", "Small_Name", 3, short_arguments),
        ("   Foob;", "Foobar_1", 3, short_arguments),
        ("   No_Ar;", "No_Args", 3, None),
        ("   Val;", "Value", 3, None),
        ("   Ops.Long_N;", "Long_Name", 7, long_arguments),
        ("   Ops.;", "Long_Name", 7, long_arguments),
        ("   Obj.Long_M;", "Long_Method", 7, long_arguments),
        ("   Obj.;", "Long_Method", 7, long_arguments),
    ]

    for source, label, column, arguments in cases:
        line = lines.index(source)
        end = len(source) - 1  # Leave the final semicolon in place.
        result = await lsp.text_document_completion_async(
            CompletionParams(TextDocumentIdentifier(uri), Position(line, end))
        )

        assert isinstance(result, CompletionList)
        item = next(item for item in result.items if item.label == label)

        if not (snippet_support and use_snippets and arguments):
            assert item.text_edit is None
            assert item.insert_text_format != InsertTextFormat.Snippet
            assert item.command is None
            continue

        expected = f"{label} ({arguments})$0"

        lsp.assertEqual(item.insert_text, expected)
        lsp.assertEqual(
            item.text_edit,
            TextEdit(Range(Position(line, column), Position(line, end)), expected),
        )
        assert item.insert_text_format == InsertTextFormat.Snippet
        assert item.insert_text_mode == InsertTextMode.AsIs
        assert item.command is not None
        assert item.command.command == "als-format-completion"


@pylsp.test(config=CONFIG, initialize=False)
async def named(lsp: pylsp.ALSLanguageClient) -> None:
    await check_completions(lsp)


@pylsp.test(config=CONFIG, initialize=False)
async def positional(lsp: pylsp.ALSLanguageClient) -> None:
    await check_completions(lsp, threshold=0)


@pylsp.test(config=CONFIG, initialize=False)
async def snippets_disabled(lsp: pylsp.ALSLanguageClient) -> None:
    await check_completions(lsp, use_snippets=False)


@pylsp.test(config=CONFIG, initialize=False)
async def snippets_unsupported(lsp: pylsp.ALSLanguageClient) -> None:
    await check_completions(lsp, snippet_support=False)
