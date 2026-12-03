# Ada & SPARK VS Code Extension User's Guide

This extension provides support for the Ada and SPARK programming languages in VS Code via the [Ada Language Server](https://github.com/AdaCore/ada_language_server) based on the [Libadalang library](https://github.com/AdaCore/libadalang).

## Features

Ada and SPARK are compiled languages which means that a compiler (GNAT) is needed to translate the source code into a program that can be executed.
Other tools are also needed to perform tasks such as testing, static analysis and formal proof of SPARK code.

This extension **does not include a compiler nor additional tools**. Nonetheless it offers a number of features out of the box and more capabilities can be accessed by installing additional tools.

<!-- markdownlint-disable MD033 -->
| Tool                                         | Feature | Support |
|----------------------------------------------|---|:-:|
| **Ada & SPARK Extension**                    |   | |
| | Syntax Highlighting                          | ✅ |
| | Navigation<br>(except standard runtime)      | ✅ |
| | Auto-completion<br>(except standard runtime) | ✅ |
| | Refactoring                                  | ✅ |
| **GNAT Compiler** | | |
| | Full Navigation      | ✅ |
| | Full Auto-completion | ✅ |
| | Build                | ✅ |
| | Debug                | ✅ |
| **GNAT DAS** | | |
| | Test                | ✅ |
| | Code Coverage       | ✅ |
| **GNAT SAS** | | |
| | Static Analysis     |       ✅            |
| | Metrics             |       ✅            |
| **SPARK** | | |
| | Formal Proof        |       ✅          |

## Getting Started

Here are some links that will help you get familiar with the VS Code extension for Ada & SPARK:

* [Tutorial: Using Ada in VS Code](./Getting-Started.md).


## Environment Setup

The following environment variables influence the operation of the Ada extension:

* `PATH` should include the path to the GNAT compiler installation in order to benefit from auto-completion and navigation into the standard runtime.
Without it, auto-completion and navigation will work only on the sources visible in the project closure, but not on the packages of the standard library `Ada.*`.

* `GPR_PROJECT_PATH` provides paths to other `.gpr` Ada projects that your project depends on.

When running VS Code locally, you can provide these environment variables by exporting them in a terminal, and starting VS Code from that same terminal with the `code` command.

If you are running VS Code to develop on a remote machine, please refer to the [dedicated section](#vs-code-remote) to setup your environment properly.

## Configuration

[ALS settings](./settings.md) can be specified in various ways. For example:

- A `.als.json` file at the root of the workspace.
- A global user configuration file `$HOME/.config/als/config.json`
- The `.vscode/settings.json` VS Code workspace settings file.
- A [multi-root VS Code workspace file](https://code.visualstudio.com/docs/editor/multi-root-workspaces)
- The User or Remote or other VS Code [scopes of of settings](https://code.visualstudio.com/docs/configure/settings#_settings-precedence)

The `.als.json` file is the preferred method of defining workspace-specific settings because it applies in any IDE or editor that uses ALS. More information about configuration files can be found [here](./settings.md).

Here is an example config file that sets the project file to use and the scenario variables, as well as other useful settings (charset, whether we should show file diagnostics etc.):

```json
{
   "projectFile": "gnatcov.gpr",
   "scenarioVariables": {
      "BINUTILS_BUILD_DIR": "/null",
      "BINUTILS_SRC_DIR": "/null"
   },
   "defaultCharset": "utf-8",
   "adaFileDiagnostics": false,
   "renameInComments": false
}
```

Alternatively, the ALS can be configured in the VS Code settings UI or in the JSON settings files. For example:

```json
{
   "ada.projectFile": "gnatcov.gpr",
   "ada.scenarioVariables": {
      "BINUTILS_BUILD_DIR": "/null",
      "BINUTILS_SRC_DIR": "/null"
   },
   "ada.defaultCharset": "utf-8",
   "ada.adaFileDiagnostics": false,
   "ada.renameInComments": false
}
```

## VS Code Remote

The Ada extension can be used on a remote workspace over SSH thanks to the [Visual Studio Code Remote - SSH](https://marketplace.visualstudio.com/items?itemName=ms-vscode-remote.remote-ssh) extension, however there are known pitfalls regarding the environment setup.

The recommended method for environment setup in a remote configuration is to set the `terminal.integrated.env.*` settings. You can set environment variables through the VS Code Workspace or User setting `terminal.integrated.env.[linux|windows|osx]` depending on your platform.
For example:

```json
{
  "terminal.integrated.env.linux": {
    "PATH": "/path/to/my/gnat/installation/bin:${env:PATH}",
    "GPR_PROJECT_PATH": "/path/to/some-lib-1:/path/to/some-lib-2"
  }
}
```

Note that after changing this VS Code setting, the extension will display a popup asking you to reload the current window to take the environment changes into account. You can still run the `Developer: Reload Window` command manually to apply the changes later on.

In addition to Workspace and User settings, the Remote settings file can also be used to set the `terminal.integrated.env.*` settings, with standard precedence rules applying between the different setting scopes.
With this method, changes to the environment can be applied simply with the `Developer: Reload Window` command.

Another method for environment setup is possible.
According to [VS Code documentation](https://code.visualstudio.com/docs/remote/troubleshooting#_configure-the-environment-for-the-remote-extension-host) the environment of the remote extension host is based on the default shell configuration scripts such as `~/.bashrc` so it is possible to provide your toolchain and project environment setup in your default shell configuration script.
However to make changes to that environment the typical `Developer: Reload Window` command is not enough and it is necessary to fully restart the VS Code server.
To do that you must close all VS Code Remote windows, and kill all VS Code server processes on the server (e.g. `killall node` if no other `node` processes are used on the server).

## Tasks

The extension provides a number of auto-detected tasks under the `/Terminal/Run Task...` menu. These
predefined tasks are all prefixed by `ada:` and belong to the `ada` group.
They can be used to build and run your program (`ada: Build current project` task) or launch external tools such as GNAT SAS, GNATprove and a few others. Most of these tools are integrated using [SARIF](https://sarifweb.azurewebsites.net/), a standard interchange format that can be easily parsed and displayed using the third-party [SARIF Viewer extension](https://marketplace.visualstudio.com/items?itemName=MS-SarifVSCode.sarif-viewer). The SARIF Viewer extension also supports SARIF fixes as [VS Code Actions](https://code.visualstudio.com/docs/editing/refactoring#_code-actions-quick-fixes-and-refactorings), so tools that emit them will have their fixes available as quick fixes directly in the editor and the **Problems View**.

![Ada Tasks](media/run-task-ada-tasks.png)

You can bind keyboard shortcuts to them by adding to the `keybindings.json` file:

```json
{
  "key": "alt+v",
  "command": "workbench.action.tasks.runTask",
  "args": "ada: Check current file",
  "when": "editorLangId == ada"
}
```

### Task Customization

Tasks of type `ada` and `spark` run executables directly, without a shell. Each
entry in `args` is a separate argument: do not add shell quotes around paths or
switches, including `-cargs:ada`. VS Code variables such as `${workspaceFolder}`
and `${env:NAME}` are supported, but shell expressions, wildcard expansion, pipes
and redirections are not evaluated. To run a script that needs a shell, specify
its interpreter as `command` and pass the script in `args`.

These tasks do not use `terminal.integrated.automationProfile.*`, including its
environment settings. Set task environment variables through `options.env` or
`terminal.integrated.env.*` instead.

You can [customize auto-detected tasks](https://code.visualstudio.com/docs/editor/tasks#_customizing-autodetected-tasks)
by providing extra tool command line options via the `args` property of the object in the `tasks.json`:

```json
{
   "version": "2.0.0",
   "tasks": [
      {
         "type": "ada",
         "command": "gprbuild",
         "args": [
            "${command:ada.gprProjectArgs}",
            "-cargs:ada",
            "-gnatef",
            "-gargs",
            "-vh"
         ],
         "problemMatcher": ["$ada-error", "$ada-warning", "$ada-info"],
         "group": "build",
         "label": "ada: Build current project"
      }
   ]
}
```

You can also customize the working directory of the task or the environment variables via the `options` property:

```json
{
   "version": "2.0.0",
   "tasks": [
      {
         "type": "ada",
         "command": "gprbuild",
         "args": [
            "${command:ada.gprProjectArgs}",
            "-cargs:ada",
            "-gnatef"
         ],
         "options": {
            "cwd": "${workspaceFolder}/my/subdir",
            "env": {
               "MY_ENV_VAR": "value"
            }
         },
         "problemMatcher": ["$ada-error", "$ada-warning", "$ada-info"],
         "group": "build",
         "label": "ada: Build current project"
      }
   ]
}
```

### Tasks for Project Mains

If your GPR project defines main programs via the project attribute `Main`, additional tasks are automatically provided for each defined main.
For example, if the project defines a `main1.adb` and `main2.adb` located under the `src/` source directory, two different tasks will be available to build a given main:

* `ada: Build main - src/main1.adb`
* `ada: Run main - src/main1.adb`

Same thing for all the predefined tasks that can have a main specified in their command line.

## Status Bar

A status bar item displaying the project-loading status and various useful commands provided by the Ada & SPARK extension (e.g `Ada: Reload Project` to reload a project after modifying it) is displayed on the left-side of the VS Code Status Bar.

  ![Ada & SPARK Status Bar](media/status_bar.gif)

## Ada & SPARK Sidebar

Click the Ada logo in the Activity Bar to open the **Ada & SPARK** sidebar.
It contains the **Project**, **Scenario**, and **GNATcoverage Annotations**
views, in that order by default. Scenario becomes available after the extension
starts. GNATcoverage Annotations appears only when there are annotations to show.

You can drag any view's title to Explorer, the Secondary Side Bar, or
another view container. You can also use **View: Move View** from the Command
Palette. VS Code remembers your layout, so views you moved before upgrading
may appear outside the Ada & SPARK sidebar.

To restore a view to the Ada & SPARK sidebar, right-click its title and select
**Reset Location**. **View: Reset View Locations** restores all views to their
default locations, including views from other extensions.

## Project View

The **Project** view in the [Ada & SPARK sidebar](#ada--spark-sidebar)
shows the loaded GPR project in one of two layouts:
[Files](#files-layout), the default, or [Unit Hierarchy](#unit-hierarchy-layout).
Use [View As](#view-as) to switch layouts. The view description shows the
project name and active layout.

The **Project** view also exposes a toolbar with the following buttons:

* **Filter** — narrows the tree by name or path (see [Filtering](#filtering)).
* **Go to File in Project** — searches project source files (see [Navigation](#navigation)).
* **Open Project...** — opens a dialog to select a new GPR project file to load.
* **Refresh** — [reloads the project](#ada-reload-project) and updates the tree.
* **Collapse All** — collapses the expanded tree nodes.

The **⋯** menu contains [View As](#view-as) for choosing a layout,
[View Options](#display-options) for adjusting its display settings, and
[Sort By...](#sorting) for choosing the order of names within each group.

### Tree Structure

#### Files Layout

The **Files** layout groups source files by GPR project and source directory:

* **Root project** — the top-level `.gpr` project file.
* **Sub-projects** — projects imported, aggregated, or extended by the root project, shown as children.
* **Source directories** — each project's source directories are shown as folder nodes. Directories declared in the project file are always shown, even when empty.
* **Source files** — source files are listed under their containing directory. Clicking a file opens it in the editor.
* **Object directory** — optionally displayed under each project (see [Display Options](#display-options)).
* **Runtime project** — optionally shown at the bottom of the tree, listing the GNAT runtime source files (see [Display Options](#display-options)).

![Project view in Files layout](media/project-view.png)

Source files can be moved between directories in this layout (see
[File Management](#file-management)).

#### Unit Hierarchy Layout

The **Unit Hierarchy** layout groups Ada library units by their qualified
names across projects. Expand a unit to see its specification, body, separates,
and child units. Source parts open at their declaration, including when several
units share a file. Generic units, instantiations, and renamings are identified
beside the unit name. Nested declarations are not listed.

![Project view in Unit Hierarchy layout](media/project-view-unit-hierarchy.png)

An aggregate project's compilation namespaces are shown separately so units
with the same name remain distinct. Sources without a library unit, including
other languages, remain accessible under **Other Sources**, grouped by directory.
The [runtime display option](#display-options), [filtering](#filtering), and
[navigation commands](#navigation) also apply in this layout.

The hierarchy and its navigation ranges are captured when the layout is first
shown. Use [Refresh](#ada-reload-project) after source changes to reload the
project and update this snapshot.

### Navigation

These commands work in both [layouts](#tree-structure):

* **Reveal Active File** (`Ada: Reveal in Project View`) — selects the currently open editor file in the tree. This command is also available in the editor context menu. In Unit Hierarchy, the cursor position identifies the unit part in a multi-unit source file.
* **Go to File in Project** (`Ada: Go to File in Project...`, `Ctrl+Alt+P` / `Cmd+Alt+P` on macOS) — searches the loaded project's source files and opens the selected file. The command is available from the Command Palette and the Project view toolbar. Each search result also has a button to reveal the file in the tree.
* **Reveal in Explorer** — available via right-click on a source file or a project file node; opens the VS Code Explorer and selects the item there.

Go to File in Project includes project sources outside the workspace folders
and excludes files that do not belong to the project. Type part of a file name,
directory, or project name to narrow the list. Runtime sources are included
only when [Show Runtime Files](#display-options) is enabled.

`Ctrl+Alt+P` coincides with `AltGr+P` on some keyboard layouts. Change the
shortcut through **Preferences: Open Keyboard Shortcuts** if needed.

### File Management

In the [Files layout](#files-layout), source files can be **moved between source
directories** by dragging them from one directory node onto another. A
confirmation dialog is shown before any move, and name collisions are detected
and reported. To move a file while browsing Unit Hierarchy, first switch to
Files through [View As](#view-as).

### Filtering

Use the **Filter** button (funnel icon) in the Project view toolbar to narrow
the tree. Matching ignores case, and the filter is kept when
[switching layouts](#view-as):

* In [Files](#files-layout), the filter matches project names, directory paths, and source file names.
* In [Unit Hierarchy](#unit-hierarchy-layout), it also matches qualified unit names, such as `Ada.Text_IO`. A matching unit keeps its source parts and child units visible.

Ancestors of matching items remain visible so that you can reach them. Clear
the filter by clicking the filled funnel icon that replaces the filter button.

### Sorting

Choose **⋯ → Sort By...** in the Project view, or run **Ada Project View:
Sort By...** from the Command Palette. The picker marks the current choice:

* **Name (A–Z)** — the default; sorts names in ascending order.
* **Name (Z–A)** — sorts names in descending order.
* **Project Order** — uses the order supplied by the project model.

Name sorting ignores case and compares numbers naturally, so `file2` precedes
`file10` in ascending order. All modes preserve the hierarchy and existing
groups. In Files, the root project stays first and the runtime project stays
last. In Unit Hierarchy, specifications precede bodies and separates, and
**Other Sources** stays last.

The choice applies to both layouts and is saved in User Settings through
[`ada.projectView.sortOrder`](./settings.md#projectviewsortorder). If the
workspace already overrides this setting, the picker updates that override
instead. Cancelling the picker keeps the current order.

### View Options

The Project view's **⋯** menu offers **View As** to choose the tree layout and
**View Options** to adjust the display settings for that layout.

#### View As

Open **⋯ → View As**, then choose [Files](#files-layout) or
[Unit Hierarchy](#unit-hierarchy-layout). The same choices are available in the
Command Palette as **Ada Project View: Files** and **Ada Project View: Unit
Hierarchy**.

The selection is saved for the current workspace through
[`ada.projectView.mode`](./settings.md#projectviewmode). Other workspaces keep
their own choices. Set this in **User Settings** for a default across
workspaces; workspace settings take precedence. Switching layouts keeps the
current [filter](#filtering) and [display settings](#display-options).

#### Display Options

Choose **⋯ → View Options** to toggle the settings available in the current
layout:

| Option | Layout | Setting | Description |
| --- | --- | --- | --- |
| Flat Mode | Files | [`ada.projectView.flatMode`](./settings.md#projectviewflatmode) | Show all projects as a flat list rather than a hierarchy |
| Hierarchical Directories | Files | [`ada.projectView.hierarchicalDirectories`](./settings.md#projectviewhierarchicaldirectories) | Nest source directories within each project, including in Flat Mode |
| Show Object Directories | Files | [`ada.projectView.showObjectDirectories`](./settings.md#projectviewshowobjectdirectories) | Show each project's object directory |
| Show Runtime Files | Both | [`ada.projectView.showRuntimeFiles`](./settings.md#projectviewshowruntimefiles) | Show GNAT runtime source files |

**Hierarchical Directories** changes only how the project's source directories
are displayed. The active project and scenario variables still determine which
sources appear; folders are not scanned for extra files.

Unit Hierarchy offers only **Show Runtime Files**. Files-only options are
preserved when switching layouts.
These options can also be changed through the corresponding
[VS Code settings](./settings.md).

### Context Menu Commands

Right-clicking a node in the Project view exposes additional commands:

* **Show File Dependencies Graph** — opens an interactive graph of Ada file dependencies for the selected file. Available for source files in both layouts.
* **Show GPR Dependencies Graph** — opens an interactive graph of GPR project dependencies. Available for GPR project files in the Files layout.

See [Code Visualizer](#code-visualizer) for details about these graphs. Project
file items in the [Files layout](#files-layout) also offer commands to build,
analyze, and clean the project (see [Tasks](#tasks)).

## Scenario View

The **Scenario** view in the [Ada & SPARK sidebar](#ada--spark-sidebar)
lists the scenario (external) variables declared in the loaded project tree,
along with each variable's
currently resolved value.

![Scenario View](media/scenario_view.gif)

### Resolved Values

A variable's resolved value comes from whichever of the `ada.scenarioVariables`
setting, the [`.als.json`](./settings.md#configuration-sources) file, or the OS
environment sets it; a variable with no resolved value is shown as `(default)`,
and its value is what is defined in the project file.

If the same variable is declared with conflicting types across the project
tree, it is shown with a warning icon and an explanatory tooltip.

### Editing Values

Clicking a variable, or using its **Edit Value…** action, opens a picker
showing to possible values for typed variables, or a free-text input box
otherwise. Picking a value writes it, together with every other variable's
currently resolved value, to the `ada.scenarioVariables` setting (see the
[settings list](./settings.md)). This automatically reloads the
project and updates the predefined [Tasks](#tasks) to take the new scenario
values into account, exactly as if the setting had been selected manually.

A **Reset to Default** action is available for any variable that currently
has a resolved value. Calling it clears the variable from the
`ada.scenarioVariables` setting associated with the Workspace; if the variable
is still resolved afterwards, for example because it is also set at the
User or Remote scope, that value takes effect instead of falling back to
`.als.json`, the environment, or the project's default value.

## Alire Support

When the workspace is an Alire crate (i.e. it contains an `alire.toml` file), the extension uses Alire to determine the GPR project that should be loaded and to obtain an environment where the crate's dependencies have been provisioned.

Moreover when working with an Alire crate, VS Code tasks automatically use standard Alire commands. For example, the `ada: Build current project` task uses the command `alr build` and the `ada: Clean current project` task uses the command `alr clean`.
The `Debug` command searches the crate's environment PATH variable for GDB.
The native GNAT toolchain downloaded by Alire includes GDB, so no separate GDB installation is needed when using that toolchain.

All other tasks use `alr exec -- ...` to execute the command in the environment provided by Alire.

When opening an `alire.toml` file in VS Code, basic hover and completion support
will be offered for Alire properties
(see the [Alire specification](https://alire.ada.dev/docs/#catalog-format-specification)).

## Code Visualizer

The Ada & SPARK VS Code extension can display your code structure as interactive graphs. These graphs help you understand relationships in your codebase by using Language Server Protocol (LSP) requests.

### Available Graph Types

The extension provides four types of interactive graphs:

**For all languages with Language Server support:**

* `Calls: Show Call Hierarchy Graph` - Shows how functions call each other in your project
* `Types: Show Type Hierarchy Graph` - Shows relationships between different data types

**Specific to Ada and GPR files:**

* `Ada: Show File Dependencies Graph` - Shows how Ada source files depend on each other
* `Ada: Show GPR Dependencies Graph` - Shows relationships between GPR project files

### How to Use

To create a graph:

1. Right-click on a function, type, or anywhere in an Ada/GPR file
2. Select the appropriate "Show ... Graph" command from the context menu
3. An interactive graph opens in a new tab where you can:
   - Move nodes around by dragging
   - Zoom in and out
   - Expand or collapse parts of the graph
   - Navigate directly to your code

For detailed instructions and advanced features, see the [complete documentation](ShowGraphDoc.md).

## GNATtest Support

If you install GNATtest, the Ada & SPARK extension for VS Code will provide the following functionalities:

* The task `ada: Create or update GNATtest test framework` will call `gnattest` to create a test harness and test skeletons for your project automatically. You can use standard VS Code task customization to configure command line arguments to your liking in a `tasks.json` file.

* Once the test harness project is created, the task `ada: Build GNATtest test harness project` is provided automatically for building it. Command line arguments can be customized by configuring the task in a `tasks.json` file.

* Tests created with GNATtest will be loaded in the VS Code **Testing** view as follows.

  ![GNATtest Test Tree](media/gnattest-test-tree.png)

* Tests can be executed individually or in batch through the available buttons in the interface, or through the `Test: Run All Tests` command or related commands.

* Test execution always starts by executing the `ada: Build GNATtest test harness project` task to make sure that test executables are up to date.

* Test execution results are reflected in the test tree.

  ![GNATtest Test Results](media/gnattest-results.png)

### Using multi-root workspaces for test development

When developing tests, it is recommended to use the test harness project auto-generated by GNATtest.
You can do so by editing the `ada.projectFile` setting to point to the test harness project.
However to avoid switching back and forth between the main application project and the test harness project,
see [Working with Multiple Projects in the Same VS Code Workspace](#working-with-multiple-projects-in-the-same-vs-code-workspace) for instructions on opening the test harness project in a separate VS Code window.

### Limitations

* If you use a separate window to load the test harness project and edit tests, you have to go back to the main application project to benefit from the integration with the Test Explorer view (e.g. listing and searching for tests, running tests, etc...).
  This limitation is planned to be lifted.

* Sections of test sources delimited by `begin read only` and `end read only` comments are not really protected from inadvertant edits.
  To ensure proper interactions with GNATtest, you must refrain from making edits in those sections.

## GNATcoverage Support

GNATcoverage coverage reports can be imported in VS Code as follows:

1. Instruct GNATcoverage to produce an [XML report](https://docs.adacore.com/live/wave/gnatdas/html/gnatdas_ug/gnatcov/cov_source.html#xml-report-xml-xml) or a [Cobertura report](https://docs.adacore.com/live/wave/gnatdas/html/gnatdas_ug/gnatcov/cov_source.html#cobertura-report-cobertura)
2. Invoke the VS Code command `ada: GNATcoverage - Load an existing coverage report`
3. Browse to and select the report file:
   - For the GNATcoverage XML format: select the `index.xml` file
   - For the Cobertura format: select the Cobertura XML file

The format is detected automatically from the file contents.

![GNATcoverage report in VS Code](media/gnatcov-report.png)

Note that importing coverage reports does not require GNATcoverage to be installed. In particular, this enables a workflow where the coverage report is produced in CI and downloaded and imported into VS Code for visualization and analysis.

Since VS Code does not support reporting MC/DC level coverage natively, that information is imported as branch coverage.

The GNATtest integration in VS Code also supports running tests in coverage mode, if GNATcoverage is installed on the development machine.

1. Run the task `ada: GNATcoverage - Setup runtime library` once to set up the GNATcoverage runtime library
2. If you don't already have a test harness project created, use the task `ada: Create or update GNATtest test framework` to create one
3. Switch to the _Test Explorer_ view or use the `Testing: Focus on Test Explorer View` command to do that
4. Run the tests in coverage mode using the command `Test: Run All Tests with Coverage`, or use the "play" icon next to a single test or group of tests with the label _Run Test with Coverage_.
5. In one go, VS Code will:
   1. Invoke [GNATcoverage source instrumentation](https://docs.adacore.com/live/wave/gnatdas/html/gnatdas_ug/gnatcov/src_traces.html)
   1. Build the test harness project
   1. Run the tests
   1. Invoke [GNATcoverage source coverage analysis](https://docs.adacore.com/live/wave/gnatdas/html/gnatdas_ug/gnatcov/cov_source.html)
   1. Load the GNATcoverage report into VS Code

![GNATtest with GNATcoverage in VS Code](media/gnattest-gnatcov.png)

Integrating the steps of source instrumentation and test harness build into the test execution workflow allows for a quick feedback loop: run a test, observe results and coverage, edit the test or the tested code, repeat... In this context invoking the VS Code commands `Test: Rerun Last Run` and `Test: Rerun Last Run with Coverage` with their respective keyboard shortcuts can be valuable.

### Running GNATcoverage Analysis on a Main

As an alternative to running tests in coverage mode via the Test Explorer, the `Ada: Run GNATcoverage analysis...` command (also available from the editor toolbar, via the run-coverage icon) runs the full instrumentation-based coverage workflow directly on a Main you pick from the list of Mains defined in the project:

1. Instrument the project
2. Build the instrumented project
3. Run the Main
4. Generate the coverage report, in the project's object directory
5. Automatically load the report into VS Code after all steps succeed

As with the GNATtest integration, run the task `ada: GNATcoverage - Setup runtime library` once beforehand to set up the GNATcoverage runtime library. If the instrumented project fails to build, VS Code prompts to run that setup task, since a missing or outdated runtime library is a common cause of failure.

The command launches the compound task `ada: GNATcoverage - Run all actions - <main>`. You can also select this task directly through `Tasks: Run Task` to run the same workflow, including automatic report loading. If a step fails, the workflow stops and an error notification identifies the failed step; select `Show Terminal` to inspect its output. Cancelled tasks do not show a failure notification. No report is loaded after failure or cancellation.

Each step is also available as an individual task (`ada: GNATcoverage - Instrument project`, `ada: GNATcoverage - Build instrumented project`, `ada: GNATcoverage - Generate report - <main>`), so the workflow can be customized or run step by step if needed. See [Task Customization](#task-customization).

The individual report-generation task does not automatically load its report. Use `ada: GNATcoverage - Load an existing coverage report` to import it manually. Automatic loading uses the project's object directory; if you customize the report task to write elsewhere, import that report manually as well.

## GNAT Metrics Support

The extension provides a predefined task called `Compute metrics for current file`, which runs `gnatmetric` and displays file metrics directly in the editor using CodeLenses.

![GNAT Metrics CodeLenses](media/gnatmetric-vscode.gif)

By default, the displayed metrics include code complexity and lines of code. You can customize which metrics are shown by adjusting the command-line options for `gnatmetric` in the task configuration.

You can configure thresholds for specific metrics to highlight when they are exceeded via the `ada.metricThresholds` [VS Code setting](./settings.md#metricthresholds). The extension will display warning or error diagnostics for each violation, and the corresponding CodeLenses will show warning or error icons as appropriate.

![GNAT Metrics Thresholds](media/gnatmetric-thresholds.png)

While VS Code doesn’t natively support running a task on file save, external extensions can enable this behavior. This is a convenient way to keep the metrics up to date, ensuring they are recomputed each time the code is modified.

## Cross and Embedded Support

This section provides some guidance to work on cross or embedded projects. It assumes
that your `.gpr` project files are already properly configured to work on a cross environments/embedded platforms.

### GNATemulator Support

If you have loaded an embedded project, the extension will automatically provide predefined tasks and commands
to run and debug your application through GNATemulator, if available for your target.

For instance if you have loaded a project with an `arm-eabi` target configured to run on a STM32F4
board, the extension will provide predefined tasks, commands and CodeLenses to run and debug your
program using GNATemulator.

![Debug with GNATemulator CodeLens](media/gnatemu-debug-codelens.gif)

The port used by the debugger launched by VS Code to connect to the running GNATemulator instance
is the one specified via the `Emulator'Debug_Port` project attribute: when not set, the extension
will fallback on `localhost:1234` (GNATemulator's default debug port).

Note that GNATemulator is not available for all GNAT embedded toolchains. For more information about GNATemulator itself and its availabilty please refer to the [GNATemulator User's Guide](https://docs.adacore.com/gnatemulator-docs/gnatemulator.html).

### Remote Debugging

If your project can be debugged remotely via GDB using the `target remote <ip-of-target:port>` command, you will just need to set the `IDE'Program_Host` project attribute in your `.gpr` file to specify the address that should be used
to connect to your machine or board.

You will also need to run the debugging utility that spawns the remote `gdbserver` before launching the debugger in VS Code ( e.g: `st-util` or `openocd` for STM32F4 boards). This can be done directly through a VS Code `Terminal` or by configuring a custom [VS Code task](https://code.visualstudio.com/docs/editor/tasks) for that purpose.

Once your project is set up, just open the VS Code
`Run and Debug` panel and then click on the `Run and Debug` button.

For more advanced use cases or if your program cannot be debugged remotely via GDB, you can try creating your custom VS Code debug launch configuration following [VS Code User's Guide for Launch Configurations](https://code.visualstudio.com/docs/editor/debugging#_launch-configurations).

## GNAT SAS

To learn more about using GNAT SAS with VS Code, consult the [GNAT SAS User's Guide](https://docs.adacore.com/live/wave/gnatsas/html/user_guide/using_gnatsas_in_vscode.html#using-gnat-sas-in-vscode), which contains a comprehensive section on this topic.

## SPARK Support

When working on a project with SPARK code, it is possible to call GNATprove through the following commands:

- `SPARK: Examine project`
- `SPARK: Examine file`
- `SPARK: Examine subprogram`
- `SPARK: Prove project`
- `SPARK: Prove file`
- `SPARK: Prove subprogram`
- `SPARK: Prove selected region`
- `SPARK: Prove line`

These commands open an interactive picker to choose options before calling GNATprove.

It is also possible to call the options picker directly with the command `SPARK: Select GNATprove options...`.

![Option picker for GNATprove](media/gnatprove-option-picker.png)

If you prefer to invoke GNATprove without choosing options interactively, the `Tasks: Run Task` command offer non-interactive task counterparts of the above commands.

Starting GNATprove 26, a SARIF report is generated and opened automatically in VS Code after execution.
The SARIF Viewer displays the diagnostics, including in the **Problems View**.
Predefined SPARK tasks do not use text problem matchers when the SARIF Viewer is available,
to avoid displaying each diagnostic twice. If the viewer is missing, disabled, or cannot be
activated, these tasks use SPARK text problem matchers instead.

The `Prove` CodeLens uses the `Prove subprogram` task's arguments, but always displays diagnostics
through the SPARK text problem matchers with `spark` as their source. It does not open the SARIF Viewer.

For custom tasks that parse GNATprove's text output (for example, with older GNATprove versions),
use the `$spark-info`, `$spark-warning`, and `$spark-error` problem matchers to label these diagnostics with `spark` as their source.
SPARK tasks with text problem matchers do not automatically open the SARIF Viewer.

![GNATprove SARIF report](media/gnatprove-sarif.png)

### Using GNATprove versions before 26

GNATprove versions before 26 do not produce SARIF reports. To display their diagnostics
in the **Problems View**, customize each predefined SPARK task you use:

1. Run `Tasks: Configure Task` and select the SPARK task.
2. Keep its generated `command` and `args`, and add
   `"problemMatcher": ["$spark-info", "$spark-warning", "$spark-error"]`.

For example, the following workspace `tasks.json` configures the predefined
`spark: Prove project` task to use text diagnostics:

```json
{
   "version": "2.0.0",
   "tasks": [
      {
         "type": "spark",
         "label": "spark: Prove project",
         "command": "gnatprove",
         "args": [
            "--output=oneline",
            "${command:ada.gprProjectArgs}",
            "${command:ada.spark.gnatproveOptions}",
            "-cargs",
            "-gnatef"
         ],
         "problemMatcher": ["$spark-info", "$spark-warning", "$spark-error"]
      }
   ]
}
```

The corresponding `SPARK: Prove project` command also uses this customized task.
Repeat the customization for the other Examine and Prove tasks you use.
The `Prove` CodeLens already uses text matchers and needs no customization.

## Working with Multiple Projects in the Same VS Code Workspace

It is a possible for a workspace to contain multiple GPR projects.
For example, this is a typical scenario when working with GNATtest which generates (potentially multiple) test harness projects that contain test and stub sources that interface with the application code.
However, only one project can be loaded at a time with the `ada.projectFile` setting.
So you may find yourself switching back and forth between projects which can quickly become cumbersome.

This situation can be improved with [VS Code multi-root workspaces](https://code.visualstudio.com/docs/editing/workspaces/multi-root-workspaces). For example, in a workspace containing `prj1.gpr` and `prj2.gpr` it is possible to define the following two multi-root workspace files:

* `prj1.code-workspace`

  ```json
  {
    "folders": [
      {
        "path": "."
      }
    ],
    "settings": {
      "ada.projectFile": "prj1.gpr"
    }
  }
  ```

* `prj2.code-workspace`

  ```json
  {
    "folders": [
      {
        "path": "."
      }
    ],
    "settings": {
      "ada.projectFile": "prj2.gpr"
    }
  }
  ```

(while the name indicates _multi-root_, we are using a single root folder in each workspace)

Each of these workspaces can be opened in a different VS Code window, allowing to work on both projects side by side.
Alternatively, the root workspace materialized by `.vscode/settings.json` can be kept as the main workspace with `prj1.gpr`, and the other multi-root workspace is created as `prj2.code-workspace` for working with `prj2.gpr`.

In the use case of GNATtest, this allows us to load the main application project in a window and the test harness project in another window, and work on both simultaneously.

Note that a separate Ada Language Server instance is used for each VS Code window, so you might observe high memory consumption in this situation.

### Important: Path Resolution in Multi-Root Workspaces

When using a single multi-root workspace definition with multiple folders (without separate `.code-workspace` files for each folder), be aware that:

- Relative paths in `ada.projectFile` are resolved from the **first workspace folder** listed in the workspace definition
- To reference projects in other folders, use one of these approaches:
  1. Use **absolute paths** in `ada.projectFile`
  2. Use **per-folder `.als.json` files** in each project directory (recommended for version control)
  3. Use the pattern described above with **separate `.code-workspace` files** for each project

## Commands and Shortcuts

The extension contributes commands and a few default key bindings.
Below are a few examples, and other commands can be found by searching for `Ada:` in the command list.

### Ada: Go to other file

This command switches between specification and implementation Ada files.
The default shortcut is `Alt+O`.

### Ada: Add subprogram box

This command inserts a comment box before the current subprogram body.
The default shortcut is `Alt+Shift+B`.

### Ada: Reload project

This command reloads the current project.
The default shortcut is `None`.

### Tasks with keyboard shortcuts

The following default shortcuts are provided for tasks:

| Task                           | Shortcut        |
|--------------------------------|-----------------|
| `spark: Prove file`            | `Meta+Y Meta+F` |
| `spark: Prove subprogram`      | `Meta+Y Meta+S` |
| `spark: Prove selected region` | `Meta+Y Meta+R` |
| `spark: Prove line`            | `Meta+Y Meta+L` |

`Meta` = ⌘ on macOS, `Win` on Windows, `Meta` on Linux

These shortcuts can be customized and new shortcuts can be added for other tasks by using the command `Preferences: Open Keyboard Shortcuts (JSON)` and adding entries like the following example:

```json
{
    "command": "workbench.action.tasks.runTask",
    "args": "ada: Check current file",
    "key": "meta+y meta+c",
    "when": "editorLangId == ada && editorTextFocus"
}
```

### Navigating references

In an Ada editor, press `Shift+F12` or run **Ada: Find All References** from the
Command Palette to find uses of the entity under the cursor. Results appear in
VS Code's `References` view, grouped by file and labelled by kind, such as
`read`, `write`, and `call`. The search excludes the entity's declaration.
Ordinary ALS `reference` occurrences are displayed as `read`, following the
document highlight convention.

The view sits in the Activity Bar and appears as soon as a search is run. Its
navigation and history controls are provided by the `Reference Search View`
extension built into VS Code; the Ada extension adds the kind labels and
filtering described below.

![References Kinds](media/references-kinds.png)

Reference lookup and the call and type hierarchies are **not available in GPR
files**: the GPR language server does not implement them, so VS Code
disables these commands in a `.gpr` editor. `Go to Definition` and
`Go to Declaration` are supported there and remain the way to navigate a project
file.

| Command                           | Shortcut                                      | Description                                                                    |
|-----------------------------------|-----------------------------------------------|--------------------------------------------------------------------------------|
| `Ada: Find All References`        | `Shift+F12` in Ada files                       | Lists references with kind labels and filtering in the `References` view        |
| `References: Find All References` | `Shift+Alt+F12`                                | Lists references using VS Code's standard presentation, without Ada kind labels or filtering |
| `Go to References`                | `Shift+F12` in other languages (see below)    | Shows the references to the entity under the cursor in the editor's peek widget |
| `Go to Next Reference`            | `F4`                                          | Moves to the next result of the current search                                  |
| `Go to Previous Reference`        | `Shift+F4`                                    | Moves to the previous result of the current search                              |
| `References: Show History`        | `None` (see below)                            | Runs one of the reference searches previously made in the same window again     |
| `Calls: Show Call Hierarchy`      | `Shift+Alt+H`                                 | Displays the callers of the entity under the cursor in the same view            |
| `Types: Show Type Hierarchy`      | `None`                                        | Displays the type hierarchy of the entity under the cursor in the same view     |
| `Go Back`                         | `Ctrl+Alt+-` (`Ctrl+-` on macOS)              | Returns to the previous location in the editor navigation history               |
| `Go Forward`                      | `Ctrl+Shift+-`                                | Moves forward again in the editor navigation history                            |

A word of warning about the Command Palette, which hides some of these commands
on purpose: `Go to Next Reference` and `Go to Previous Reference` are never
listed there and are reachable only through `F4` / `Shift+F4`, and
`References: Show History` is listed only once a search has been run — see
[Going back to a previous search](#going-back-to-a-previous-search) below.

#### Filtering references

For an Ada search, click the outline funnel button, **Filter by Reference
Kind...**, in the `References` view's toolbar to show only writes, reads, or
another kind. The picker shows the count for each kind in the full results.
Above the results, the view shows the selected kind and the visible and total
reference counts, for example `Writes only — 1 of 3 references in 1 file`.
Files with no matching references are omitted. Navigation with `F4` and
`Shift+F4`, and source highlights, follow the filtered results.

When a filter is active, the outline funnel changes to a filled funnel: click on it and select **All references** in the picker to clear the filter. Changing or clearing a filter uses the results
already loaded, without requesting references again.

Refreshing the view or rerunning a search from history requests fresh results
and retains that search's filter. A new **Ada: Find All References** search
starts with all references visible.

#### Going back to a previous search

The `References` view holds **one search at a time**: running a new search
replaces its contents, just as VS Code's `Search` view does. It does however
remember the searches made in the current window, and there are two ways back to
them.

The first needs nothing but the view itself, and is the one to prefer because it
is always available: press the `Clear` button in the view's title bar. The
results are then replaced by the history — under the message `No results. Try
running a previous search again:` — and any entry can be clicked, or its `Rerun`
button pressed, to return to it.

The second is the `References: Show History` command, which opens a quick pick
titled `Select previous reference search`. Note that VS Code lists this command
in the Command Palette **only once a reference search has been run in the
current window**.

The command has no default key binding, but the
`Preferences: Open Keyboard Shortcuts (JSON)` editor lists it regardless of the
condition above, so those who would rather not go through the Command Palette
can give it one — for instance:

```json
{
    "command": "references-view.pickFromHistory",
    "key": "meta+y meta+h"
}
```

In both cases the search is *run again* rather than restored from a cache, so its
results reflect the current state of the sources. And the history is kept in
memory only: it is lost when the window is closed or reloaded, and
`References: Clear History` — offered in the view's title bar once the results
have been cleared — discards it explicitly.

#### Peek widget or view?

VS Code has two presentations for reference searches: the transient `peek`
widget displayed in the editor, whose contents are discarded as soon as it is
closed, and the persistent `References` view described above, which is the only
one of the two to keep a history. Which of the two you get depends on the
command invoked, and on nothing else:

- `Ada: Find All References` fills the view with kind labels and filtering. In
  Ada files the extension binds it to `Shift+F12`; elsewhere `Shift+F12` keeps
  its standard meaning of `Go to References`.
- `References: Find All References` also fills the view, using VS Code's standard
  presentation without Ada kind labels or filtering.
- `Go to References`, and `Peek > Peek References` — also reachable by holding
  `Ctrl` and clicking an entity — always open the peek widget, and leave the
  `References` view and its history untouched.

To restore the stock VS Code behaviour, remove the key binding with the command
`Preferences: Open Keyboard Shortcuts (JSON)` and an entry like the following:

```json
{
    "command": "-ada.findReferences",
    "key": "shift+f12",
    "when": "editorHasReferenceProvider && editorTextFocus && editorLangId == ada"
}
```

## macOS and Apple Silicon

On macOS with Apple silicon it is possible to use either the native `aarch64` version of the GNAT compiler or the `x86_64` version running seamlessly with [Rosetta](https://support.apple.com/en-us/HT211861).
If you are using the `aarch64` version, as this is still a relatively new platform for Ada tools, it is necessary to set the following attribute in your main project file to obtain navigation and auto-completion functionalities on the standard runtime:

```ada
for Target use "aarch64-darwin";
```

If you encounter issues with the compiler on macOS, it is recommended to consult known issues at Simon Wright's [GitHub project](https://github.com/simonjwright/distributing-gcc/issues) and discussions on the [comp.lang.ada](https://groups.google.com/g/comp.lang.ada) group.

## Bug Reporting

You can use the VS Code `Issue Reporter` to report issues. Just click on the `Help -> Report Issue` menu, select `An extension` for the `File on` entry and `Language Support for Ada` for the extension name. Put as many information you can in the description, like steps to reproduce, stacktraces or system information (VS Code automatically includes it by default). This will create a GitHub issue in the [Ada Language Server](https://github.com/AdaCore/ada_language_server/) repository.

ALS log files can be found under the `~/.als` directory (`%USERPROFILE%/.als` on Windows). Feel free to attach them on the issues, it helps a lot for further investigation, specially when the `ALS.IN` and `ALS.OUT` traces are enabled (more info about traces configuration can be found [here](./traces.md).)

## Limitations and Differences with GNAT Studio

The VS Code extension has a few limitations and some differences compared to [GNAT Studio](https://github.com/AdaCore/gnatstudio):

* **Indentation/formatting**: it does not support automatic indentation when adding a newline and range/document
formatting might no succeed on incomplete/illegal code.

* **References and call trees**: GNAT Studio's _Find All References_ and _Call
  Trees_ views are replaced by VS Code's single `References` view, which also
  hosts the call and type hierarchies, described in
  [Navigating references](#navigating-references), and by the graphs of the
  [Code Visualizer](#code-visualizer). Two differences are worth noting. First,
  the `References` view displays a single search at a time: where GNAT Studio
  accumulates searches side by side, VS Code replaces the results on every new
  search and merely keeps a list of the previous ones, which have to be
  [run again](#going-back-to-a-previous-search) to be consulted; that list is
  moreover only kept for the lifetime of the window. Second, the Code Visualizer
  graphs are re-rooted on the entity of each new request instead of growing as
  GNAT Studio's call trees do.

* **Tooling support**: we currently provide support for some _SPARK_, _GNATtest_, _GNATcoverage_, _GNAT SAS_, _GNATmetric_ and _GNATemulator_ [Tasks](#tasks), but some workflows may not be supported yet.

* **Alire support**: if the root folder contains an `alire.toml` file and
  an `alr` executable is found in the `PATH`, then the language server fetches
  the project's search path, environment variables and the project's file
  name from the crate description. [Tasks](#tasks) are also automatically
  invoked with Alire in this case.

* **Project support**: the [Scenario view](#scenario-view) lets you inspect
  and edit the scenario (external) variables of the loaded project tree.

  Source directories from imported projects should be added in a [workspace file](https://code.visualstudio.com/docs/editor/workspaces#_multiroot-workspaces). If you already have a workspace file, the extension will propose you to automatically add all the source directories coming from imported projects to your workspace automatically at startup.
