/**
 * Identifier for a hidden command used for building and running a project main.
 * The command accepts a parameter which is the URI of the main source file.
 * It is triggered by CodeLenses provided by the extension.
 *
 * @see {@link buildAndRunSpecifiedMain}
 */
export const CMD_BUILD_AND_RUN_MAIN = 'ada.buildAndRunMain';

/**
 * Identifier for a hidden command used for building and debugging a project main.
 * The command accepts a parameter which is the URI of the main source file.
 * It is triggered by CodeLenses provided by the extension.
 *
 * @see {@link buildAndDebugSpecifiedMain}
 */
export const CMD_BUILD_AND_DEBUG_MAIN = 'ada.buildAndDebugMain';

/**
 * Identifier for a hidden command used for building and running a project main,
 * using GNATemulator.
 * The command accepts a parameter which is the URI of the main source file.
 * It is triggered by CodeLenses provided by the extension.
 *
 * @see {@link buildAndRunMainWithGNATemulator}
 */
export const CMD_BUILD_AND_RUN_GNATEMULATOR = 'ada.buildAndRunGNATemulator';

/**
 * Identifier for a hidden command used for building and debugging a project main,
 * using GNATemulator.
 * The command accepts a parameter which is the URI of the main source file.
 * It is triggered by CodeLenses provided by the extension.
 *
 * @see {@link buildAndDebugSpecifiedMain}
 */
export const CMD_BUILD_AND_DEBUG_GNATEMULATOR = 'ada.buildAndDebugGNATemulator';

/**
 * Identifier for a hidden command that returns an array of strings constituting
 * the -P and -X project and scenario arguments.
 */
export const CMD_GPR_PROJECT_ARGS = 'ada.gprProjectArgs';

/**
 * Identifier for a hidden command that returns a string referencing the current
 * project.  That string is either `"$\{config:ada.projectFile\}"` if that
 * setting is configured, or otherwise the full path to the project file
 * returned from a query to the
 */
export const CMD_GET_PROJECT_FILE = 'ada.getProjectFile';

/**
 * Identifier for a hidden command that returns the path to the object directory used for
 * storing compiled files and metrics XML. The command is used by the CodeLens provider
 * to locate the metrics XML corresponding to a source file.
 * The object directory is either `"$\{config:ada.objectDir\}"` if that setting is configured,
 * or otherwise a default value (e.g., "obj").
 */
export const CMD_GET_OBJECT_DIR = 'ada.getObjectDir';

export const CMD_SPARK_LIMIT_SUBP_ARG = 'ada.spark.limitSubpArg';
export const CMD_SPARK_LIMIT_REGION_ARG = 'ada.spark.limitRegionArg';
export const CMD_SPARK_PROVE_SUBP = 'ada.spark.proveSubprogram';
export const CMD_SPARK_ASK_OPTIONS = 'ada.spark.askGNATproveOptions';
export const CMD_SPARK_CURRENT_GNATPROVE_OPTIONS = 'ada.spark.gnatproveOptions';

/**
 * Identifier for a hidden command that deletes the metrics XML file for a specific source file.
 * The command accepts a parameter which is the URI of the source file.
 */
export const CMD_DELETE_METRICS_FOR_FILE = 'ada.deleteMetricsForFile';

/**
 * Identifier for the command that opens the extension's user's guide.
 */
export const CMD_OPEN_USERS_GUIDE = 'ada.openUsersGuide';

/**
 * Identifier for the command that shows the extension's output in the Output panel.
 */
export const CMD_SHOW_EXTENSION_LOGS = 'ada.showExtensionOutput';

/**
 * Identifier for the command that shows the output of the ALS for Ada in the Output panel.
 */
export const CMD_SHOW_ADA_LS_OUTPUT = 'ada.showAdaLSOutput';

/**
 * Identifier for the command that shows the output of the ALS for GPR in the Output panel.
 */
export const CMD_SHOW_GPR_LS_OUTPUT = 'ada.showGprLSOutput';

/**
 * Identifier for the command that reloads the currently loaded project on server-side.
 */
export const CMD_RELOAD_PROJECT = 'als-reload-project';

/**
 * Identifier for the command that opens a project file.
 */
export const CMD_OPEN_PROJECT_FILE = 'ada.openProjectFile';

/**
 * Identifier for the command that edits a project file.
 */
export const CMD_EDIT_PROJECT_FILE = 'ada.editProjectFile';

/**
 * Identifier for the command that retrieves the list of dependencies of the specified
 * GPR project.
 */
export const CMD_GPR_PROJECT_DEPENDENCIES = 'als-gpr-dependencies';

/**
 * Identifier for the command that retrieves project view information from the ALS,
 * including all projects in the tree and their source files.
 */
export const CMD_PROJECT_VIEW_INFORMATION = 'als-project-view-information';

/**
 * Identifier for the command that retrieves library units and source parts.
 */
export const CMD_UNIT_HIERARCHY_INFORMATION = 'als-unit-hierarchy-information';

/**
 * Identifier for the command that sets a filter for the Project View.
 */
export const CMD_SET_PROJECT_VIEW_FILTER = 'ada.setProjectViewFilter';

/**
 * Identifier for the command that unsets a filter for the Project View.
 */
export const CMD_UNSET_PROJECT_VIEW_FILTER = 'ada.unsetProjectViewFilter';

/**
 * Identifier for the command that opens the Project View display options quick-pick.
 */
export const CMD_PROJECT_VIEW_OPTIONS = 'ada.projectView.viewOptions';

/** Identifier for the Project View sort order quick-pick. */
export const CMD_PROJECT_VIEW_SORT_BY = 'ada.projectView.sortBy';

/**
 * Identifiers for the commands that select the Project View layout.
 */
export const CMD_PROJECT_VIEW_SHOW_FILES = 'ada.projectView.showFiles';
export const CMD_PROJECT_VIEW_SHOW_UNITS = 'ada.projectView.showUnitHierarchy';

/**
 * Identifier for the command that reveals a file selected in the Project View in the Explorer.
 */
export const CMD_PROJECT_VIEW_REVEAL_IN_EXPLORER = 'ada.projectView.revealInExplorer';

/**
 * Identifier for the command that reveals the active editor's file in the Project View.
 */
export const CMD_PROJECT_VIEW_REVEAL_ACTIVE_FILE = 'ada.projectView.revealActiveFile';

/**
 * Identifier for the command that opens a quick-pick listing the source files of the
 * loaded GPR project, allowing to open one of them directly.
 */
export const CMD_PROJECT_GO_TO_FILE = 'ada.project.goToFile';

/**
 * Identifier for the command that shows the file dependencies graph for a source file
 * selected in the Project View.
 */
export const CMD_PROJECT_VIEW_VISUALIZE_FILES = 'ada.projectView.visualizeFiles';

/**
 * Identifier for the command that shows the GPR dependencies graph for a project file
 * selected in the Project View.
 */
export const CMD_PROJECT_VIEW_VISUALIZE_GPR = 'ada.projectView.visualizeGPR';

/**
 * Identifier for the command that open the documentation of AdaCore tools for the
 * project file open in the editor.
 */
export const CMD_TOOL_DOCUMENTATION = 'ada.project.openToolDocumentation';

/**
 * Identifier for the command that retrieves scenario (external) variables information
 * from the ALS, for use by the Scenario View.
 */
export const CMD_SCENARIO_VARIABLES_INFORMATION = 'als-scenario-variables-information';

/**
 * Identifier for the command that lets the user set the value of a scenario variable
 * selected in the Scenario View.
 */
export const CMD_SCENARIO_VIEW_SET_VARIABLE = 'ada.scenarioView.setVariable';

/**
 * Identifier for the command that resets a scenario variable selected in the Scenario View
 * back to its project default, by removing it from the `ada.scenarioVariables` setting.
 */
export const CMD_SCENARIO_VIEW_RESET_VARIABLE = 'ada.scenarioView.resetVariable';

/**
 * Identifier for the command that restarts all the language servers spawned by the extension
 * (Ada and GPR).
 */
export const CMD_RESTART_LANG_SERVERS = 'ada.restartLanguageServers';

/**
 * Identifier for the command that re-queries gnatcov for the GNATcoverage
 * external annotations and refreshes their display in the editor.
 */
export const CMD_EXT_ANNOTATIONS_REFRESH = 'ada.externalAnnotations.refresh';

/**
 * Identifier for the command that toggles the display of the GNATcoverage
 * external annotations in the editor.
 */
export const CMD_EXT_ANNOTATIONS_TOGGLE = 'ada.externalAnnotations.toggleDisplay';

/**
 * Identifier for the command that creates a GNATcoverage external annotation
 * from the current selection.
 */
export const CMD_EXT_ANNOTATIONS_CREATE = 'ada.externalAnnotations.create';

/**
 * Identifier for the command that deletes a GNATcoverage external annotation.
 * The command accepts the tree item of the annotation to delete.
 */
export const CMD_EXT_ANNOTATIONS_DELETE = 'ada.externalAnnotations.delete';

/**
 * Identifier for a hidden command that returns the `--level=...` argument
 * needed by `gnatcov instrument`, or an empty array if the project already
 * defines a coverage level via the `Coverage.Switches` project attribute.
 */
export const CMD_GNATCOV_LEVEL_ARGS_INSTRUMENT = 'ada.tasks.gnatcovLevelArgsInstrument';

/**
 * Identifier for a hidden command that returns the `--level=...` argument
 * needed by `gnatcov coverage`, or an empty array if the project already
 * defines a coverage level via the `Coverage.Switches` project attribute.
 */
export const CMD_GNATCOV_LEVEL_ARGS_COVERAGE = 'ada.tasks.gnatcovLevelArgsCoverage';

/**
 * Identifier for the command that asks the User to pick a Main and runs the
 * GNATcoverage instrumentation-based analysis workflow for it (instrument,
 * build, run, generate report). The GNATcoverage runtime library must have
 * been set up beforehand, e.g. via the 'GNATcoverage - Setup runtime library'
 * task.
 */
export const CMD_GNATCOV_RUN_ALL_ACTIONS_ASK = 'ada.gnatcov.runAllActionsAsk';

/**
 * Live doc URL of the Ada & SPARK VS Code extension User's Guide.
 */
export const VSCODE_UG_LIVE_DOC_URL =
    'https://docs.adacore.com/live/wave/als/html/als-doc/index.html';
