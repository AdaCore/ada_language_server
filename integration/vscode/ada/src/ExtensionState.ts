import { existsSync } from 'fs';
import path, { isAbsolute } from 'path';
import * as vscode from 'vscode';
import { createMetricDiagnostic } from './metricsUtils';
import {
    Disposable,
    ExecuteCommandParams,
    ExecuteCommandRequest,
} from 'vscode-languageclient/node';
import { AdaCodeLensProvider } from './AdaCodeLensProvider';
import { GprCodeLensProvider } from './GprCodeLensProvider';
import { AdaLanguageClient, createClient } from './clients';
import {
    CMD_EXT_ANNOTATIONS_CREATE,
    CMD_EXT_ANNOTATIONS_DELETE,
    CMD_EXT_ANNOTATIONS_REFRESH,
    CMD_EXT_ANNOTATIONS_TOGGLE,
    CMD_PROJECT_VIEW_INFORMATION,
    CMD_UNIT_HIERARCHY_INFORMATION,
    CMD_SCENARIO_VARIABLES_INFORMATION,
    CMD_RELOAD_PROJECT,
    CMD_RESTART_LANG_SERVERS,
    CMD_SHOW_ADA_LS_OUTPUT,
    CMD_SHOW_EXTENSION_LOGS,
    CMD_SHOW_GPR_LS_OUTPUT,
} from './constants';
import { watchAnnotationFiles } from './extAnnotations';
import { createAnnotationCommand, deleteAnnotationCommand } from './extAnnotationsCommands';
import { ExternalAnnotationDecorator } from './extAnnotationsDecorations';
import {
    AnnotationNode,
    AnnotationTreeItem,
    ExternalAnnotationTreeProvider,
    FileNode,
} from './extAnnotationsTree';
import { ProjectViewProvider } from './projectViewProvider';
import {
    ProjectViewInformation,
    Raw_ProjectViewResponse,
    parseProjectViewResponse,
    UnitHierarchyInformation,
} from './projectViewData';
import { ProjectViewMode, ProjectViewNode } from './projectViewTree';
import {
    ScenarioViewItem,
    ScenarioViewProvider,
    Raw_ScenarioVariablesResponse,
    parseScenarioVariablesResponse,
} from './scenarioViewProvider';
import { AdaInitialDebugConfigProvider, initializeDebugging } from './debugConfigProvider';
import { adaExtState, logger } from './extension';
import { GnatTaskProvider } from './gnatTaskProvider';
import { initializeTesting } from './gnattest';
import { GprTaskProvider } from './gprTaskProvider';
import { getSarifExtAPI } from './sarif';
import {
    applyLanguageOverrideToDocument,
    TERMINAL_ENV_SETTING_NAME,
    which,
    getArgValue,
    getAlireEnv,
} from './helpers';
import {
    SimpleTaskDef,
    SimpleTaskProvider,
    TASK_GNATCOV_BUILD_INSTRUMENTED,
    TASK_GNATCOV_SETUP,
    TASK_GNATSAS_REPORT,
    TASK_TYPE_ADA,
    TASK_TYPE_SPARK,
    createAdaTaskProvider,
    createSparkTaskProvider,
    getConventionalTaskLabel,
    hasTaskProblemMatchers,
    showTaskError,
} from './taskProviders';
import { isGNATmetricTask } from '../test/utils';
import { findMetricsXmlForSource, parseMetricsXml, getMetricsThresholds } from './metricsUtils';
import {
    getAlireData,
    AlireCompletionProvider,
    AlireTomlSelector,
    AlireHoverProvider,
} from './alireProviders';

/**
 * Return type of the 'als-source-dirs' LSP request.
 */
export type ALSSourceDirDescription = {
    name: string;
    uri: string;
};

/**
 * This class encapsulates all state that should be maintained throughout the
 * lifecyle of the extension. This includes e.g. the Ada and GPR LSP clients,
 * task providers, etc...
 *
 * The intent is for there to be a global singleton instance of this class
 * created during the activation of the extension and referenced subsequently
 * wherever needed.
 */
export class ExtensionState {
    public readonly adaClient: AdaLanguageClient;
    public readonly gprClient: AdaLanguageClient;
    public readonly context: vscode.ExtensionContext;
    public readonly dynamicDebugConfigProvider: {
        provideDebugConfigurations(
            _folder?: vscode.WorkspaceFolder | undefined,
        ): Promise<vscode.DebugConfiguration[]>;
    };
    public readonly initialDebugConfigProvider: AdaInitialDebugConfigProvider;

    private taskDisposables: Disposable[];

    public readonly adaCodelensProvider = new AdaCodeLensProvider();
    public readonly gprCodeLensProvider = new GprCodeLensProvider();
    public alireCompletionProvider: vscode.CompletionItemProvider | null = null;
    public alireHoverProvider: vscode.HoverProvider | null = null;
    public readonly testController: vscode.TestController;
    public readonly testData: Map<vscode.TestItem, object> = new Map();
    public readonly statusBar: vscode.StatusBarItem;
    public projectViewProvider?: ProjectViewProvider;
    public projectTreeView?: vscode.TreeView<ProjectViewNode>;
    public scenarioViewProvider?: ScenarioViewProvider;
    public scenarioTreeView?: vscode.TreeView<ScenarioViewItem>;

    /**
     * Transient override set by context-menu task commands immediately before
     * launching a task and cleared in a finally block afterwards.  While set,
     * {@link gprProjectArgs} returns `-P <uri>` for this URI instead of the
     * currently loaded root project.
     */
    public pendingProjectOverride?: vscode.Uri;

    /**
     * Diagnostic collection for metrics diagnostics
     */
    public readonly metricDiagnostics = vscode.languages.createDiagnosticCollection('gnatmetric');

    /**
     * Displays the GNATcoverage external annotations in the editor.
     */
    public readonly externalAnnotations = new ExternalAnnotationDecorator();

    /**
     * Lists the GNATcoverage external annotations of the whole project, and
     * provides the affordance for deleting them.
     */
    public readonly externalAnnotationsTree = new ExternalAnnotationTreeProvider();

    /**
     * The following fields are caches for ALS requests or costly properties.
     */
    cachedProjectUri: vscode.Uri | undefined;
    cachedObjectDir: Promise<string> | undefined;
    cachedSourceDirs: Promise<ALSSourceDirDescription[]> | undefined;
    cachedTargetPrefix: string | undefined;
    cachedMains: Promise<string[]> | undefined;
    cachedExecutables: Promise<string[]> | undefined;
    cachedAlireCrateFile: vscode.Uri | null | undefined;
    cachedDebugServerAddress: string | undefined | null;
    cachedGdb: string | undefined | null = undefined;
    projectAttributeCache: Map<string, Promise<string | string[]>> = new Map();
    private cachedProjectViewInfo: ProjectViewInformation | undefined;
    private cachedUnitHierarchyInfo: UnitHierarchyInformation | undefined;
    private unitHierarchyRequest: Promise<void> | undefined;
    private projectViewRevision = 0;
    private fileLanguageMap: Map<string, string> = new Map();

    private adaTaskProvider?: SimpleTaskProvider;
    private sparkTaskProvider?: SimpleTaskProvider;

    private clearALSCache() {
        this.cachedProjectUri = undefined;
        this.cachedObjectDir = undefined;
        this.cachedSourceDirs = undefined;
        this.cachedTargetPrefix = undefined;
        this.cachedMains = undefined;
        this.cachedExecutables = undefined;
        this.cachedAlireCrateFile = undefined;
        this.cachedDebugServerAddress = undefined;
        this.cachedGdb = undefined;
        this.projectAttributeCache.clear();
        this.cachedProjectViewInfo = undefined;
        this.cachedUnitHierarchyInfo = undefined;
        this.unitHierarchyRequest = undefined;
        this.projectViewRevision++;
        this.fileLanguageMap = new Map();
    }

    constructor(context: vscode.ExtensionContext) {
        this.context = context;
        this.gprClient = createClient(
            context,
            'gpr',
            'GPR Language Server',
            ['--language-gpr'],
            '**/.{gpr}',
        );
        this.adaClient = createClient(
            context,
            'ada',
            'Ada Language Server',
            [],
            '**/.{adb,ads,adc,ada}',
        );
        this.taskDisposables = [];
        const result = initializeDebugging(this.context);
        this.initialDebugConfigProvider = result.providerInitial;
        this.dynamicDebugConfigProvider = result.providerDynamic;
        this.testController = initializeTesting(context);
        this.statusBar = vscode.window.createStatusBarItem(vscode.StatusBarAlignment.Left);
        this.context.subscriptions.push(this.statusBar);
    }

    public start = async () => {
        await Promise.all([this.gprClient.start(), this.adaClient.start()]);

        this.registerTaskDisposables();
        this.context.subscriptions.push(
            vscode.languages.registerCodeLensProvider('ada', this.adaCodelensProvider),
        );
        this.context.subscriptions.push(
            vscode.languages.registerCodeLensProvider('gpr', this.gprCodeLensProvider),
        );

        /* Set completion and hover providers if Alire schema parsed successfully */
        this.registerAlireProviders(this.context.extensionPath);

        this.updateStatusBarVisibility(undefined);

        // Update metrics diagnostics when a document is opened,
        // closed or when the metrics thresholds configuration changes.
        this.context.subscriptions.push(
            vscode.workspace.onDidOpenTextDocument(async (doc) => {
                await updateMetricsDiagnostics(doc);
            }),
        );
        this.context.subscriptions.push(
            vscode.workspace.onDidCloseTextDocument((doc) => {
                adaExtState.metricDiagnostics.delete(doc.uri);
            }),
        );
        this.context.subscriptions.push(
            vscode.workspace.onDidChangeConfiguration(async (e) => {
                if (e.affectsConfiguration('ada.metricsThresholds')) {
                    for (const doc of vscode.workspace.textDocuments) {
                        await updateMetricsDiagnostics(doc);
                    }
                }
            }),
        );

        // Also refresh for all already-open documents at startup
        for (const doc of vscode.workspace.textDocuments) {
            await updateMetricsDiagnostics(doc);
        }

        // Display the GNATcoverage external annotations in the editor and in a
        // dedicated tree view.
        this.externalAnnotations.activate(this.context);

        const annotationsTreeView = vscode.window.createTreeView('gnatcovAnnotations', {
            treeDataProvider: this.externalAnnotationsTree,
        });

        let annotationsRevision = 0;
        const updateAnnotationsVisibility = async () => {
            const revision = ++annotationsRevision;
            let hasAnnotations = false;
            try {
                const roots = await this.externalAnnotationsTree.getChildren();
                hasAnnotations = roots.some((node) => node instanceof FileNode);
            } catch (error) {
                logger.debug(`Could not refresh annotation view visibility: ${String(error)}`);
            }

            // Ignore results from older project or annotation changes.
            if (revision === annotationsRevision) {
                await vscode.commands.executeCommand(
                    'setContext',
                    'gnatcovHasAnnotations',
                    hasAnnotations,
                );
            }
        };

        const refreshAnnotations = () => {
            this.externalAnnotationsTree.refresh();
            return this.externalAnnotations.refresh();
        };

        /*
         * A single watcher drives both views, so that a change made by the IDE
         * itself, by the command line, or by editing an annotation file by hand
         * all refresh the same way.
         */
        let annotationWatcher: vscode.Disposable | undefined;
        const rewatchAnnotations = async () => {
            annotationWatcher?.dispose();
            annotationWatcher = await watchAnnotationFiles(() => void refreshAnnotations());
        };
        void rewatchAnnotations();

        this.context.subscriptions.push(
            annotationsTreeView,
            this.externalAnnotationsTree,
            // Query the tree even while hidden, so its first annotation can show it.
            this.externalAnnotationsTree.onDidChangeTreeData(() => {
                void updateAnnotationsVisibility();
            }),
            new vscode.Disposable(() => {
                annotationsRevision++;
                annotationWatcher?.dispose();
            }),

            /*
             * Saving a source file may move the annotations within it, and
             * saving the project may change everything about them. The
             * decorations refresh themselves on save, so only the tree and the
             * watchers are this handler's business.
             */
            vscode.workspace.onDidSaveTextDocument(async (doc) => {
                if (doc.languageId === 'gpr') {
                    // The project may now designate other files, so the
                    // watchers are bound to stale paths.
                    await rewatchAnnotations();
                }
                this.externalAnnotationsTree.refresh();
            }),

            /*
             * Changing the project or its scenario changes which annotations
             * apply and where they live, so the tree and the watchers follow it
             * as the decorations already do.
             */
            vscode.workspace.onDidChangeConfiguration(async (e) => {
                if (
                    e.affectsConfiguration('ada.projectFile') ||
                    e.affectsConfiguration('ada.scenarioVariables')
                ) {
                    await rewatchAnnotations();
                    this.externalAnnotationsTree.refresh();
                }
            }),

            vscode.commands.registerCommand(CMD_EXT_ANNOTATIONS_REFRESH, async () => {
                await rewatchAnnotations();
                await refreshAnnotations();
            }),
            vscode.commands.registerCommand(CMD_EXT_ANNOTATIONS_TOGGLE, async () => {
                const conf = vscode.workspace.getConfiguration();
                const setting = 'ada.externalAnnotations.showInEditor';
                const enabled = conf.get<boolean>(setting) ?? true;
                await conf.update(setting, !enabled, vscode.ConfigurationTarget.Workspace);
            }),
            vscode.commands.registerCommand(CMD_EXT_ANNOTATIONS_CREATE, createAnnotationCommand),
            vscode.commands.registerCommand(
                CMD_EXT_ANNOTATIONS_DELETE,
                async (item: AnnotationTreeItem) => {
                    if (item instanceof AnnotationNode) {
                        await deleteAnnotationCommand(item.annotation);
                    }
                },
            ),
        );

        void updateAnnotationsVisibility();

        // Override VS Code's language detection for source files whose
        // language is reported by the GPR project (e.g. Ada files that do
        // not carry a standard extension due to a custom `Naming` package).
        // Already opened documents will be handled in the `refreshProjectView`
        // method, after fetching the project view information and building the
        // language map.
        this.context.subscriptions.push(
            vscode.workspace.onDidOpenTextDocument(async (doc) => {
                await applyLanguageOverrideToDocument(doc, this.getLanguageForUri(doc.uri));
            }),
        );
    };

    public dispose = () => {
        this.unregisterTaskDisposables();
    };

    /**
     * Register all the task disposables needed by the extension (e.g: task providers,
     * listeners...).
     */
    public registerTaskDisposables = (): void => {
        this.adaTaskProvider = createAdaTaskProvider();
        this.sparkTaskProvider = createSparkTaskProvider();

        this.taskDisposables = [
            vscode.tasks.registerTaskProvider(GnatTaskProvider.gnatType, new GnatTaskProvider()),
            vscode.tasks.registerTaskProvider(
                GprTaskProvider.gprTaskType,
                new GprTaskProvider(this.adaClient),
            ),
            vscode.tasks.registerTaskProvider(TASK_TYPE_ADA, this.adaTaskProvider),
            vscode.tasks.registerTaskProvider(TASK_TYPE_SPARK, this.sparkTaskProvider),

            // Add a listener on tasks to open the SARIF Viewer when the
            // task that ends outputs a SARIF file.
            vscode.tasks.onDidEndTaskProcess(openSARIFViewerIfNeeded),

            // Add a listener on tasks end to update the metrics decorations when a
            // task that might have updated the metrics XML files ends
            // (e.g: gnatmetric tasks).
            vscode.tasks.onDidEndTaskProcess(updateMetricsIfNeeded),

            // Add a listener on tasks end to hint the User to run the
            // GNATcoverage setup task when the task building the instrumented
            // project for coverage analysis fails, since a missing runtime
            // library is a common cause of failure for first-time users.
            vscode.tasks.onDidEndTaskProcess(hintGnatcovSetupIfNeeded),

            /**
             * Add a listener on tasks start to close SARIF report that might
             * be overwritten, to avoid parse errors from the SARIF extension
             * when the report is being deleted/re-written.
             */
            vscode.tasks.onDidStartTaskProcess(closeSARIFViewerIfNeeded),
        ];
    };

    /**
     * Try parsing Alire schema.
     * On success, initialize completion and hover providers for Alire manifest files
     * @param extDir - Extension directory where Alire schema is stored
     */
    public registerAlireProviders(extDir: string) {
        const schemaPath = path.join(extDir, 'schemas', 'alire-manifest.yaml');
        try {
            const dbParser = getAlireData(schemaPath);
            if (dbParser) {
                logger.debug('Initializing Alire completion support');
                this.alireCompletionProvider = new AlireCompletionProvider(dbParser.propCache);
                logger.debug('Initializing Alire hover support');
                this.alireHoverProvider = new AlireHoverProvider(dbParser.propCache);

                this.context.subscriptions.push(
                    vscode.languages.registerCompletionItemProvider(
                        AlireTomlSelector,
                        this.alireCompletionProvider,
                        ' ',
                    ),
                );
                this.context.subscriptions.push(
                    vscode.languages.registerHoverProvider(
                        AlireTomlSelector,
                        this.alireHoverProvider,
                    ),
                );
            }
        } catch (e) {
            const msg = e instanceof Error ? e.message : String(e);
            logger.error(`Failed to initialize Alire providers. Error: "${msg}"`);
        }
    }

    /**
     * Update the status bar item's visibility according to the current context.
     */
    public updateStatusBarVisibility = (editor: vscode.TextEditor | undefined) => {
        const activeEditor = editor ?? vscode.window.activeTextEditor;

        // Show the status bar if the active editor is on an Ada or a GPR source,
        // a JSON configuration file that might have an impact on the running ALS
        // instance (config.json, als.json, settings.json...) or
        // if it's the Output view that is focused (i.e: when the active editor's
        // document scheme is set to 'output') and showing Ada & SPARK extension's logs.
        if (
            activeEditor &&
            (['ada', 'gpr'].includes(activeEditor.document.languageId) ||
                activeEditor.document.fileName.endsWith('config.json') ||
                activeEditor.document.fileName.endsWith('als.json') ||
                activeEditor.document.fileName.endsWith('settings.json') ||
                (activeEditor.document.uri.scheme == 'output' &&
                    activeEditor.document.fileName.includes('AdaCore')))
        ) {
            this.statusBar.show();
        } else {
            this.statusBar.hide();
        }
    };

    /**
     * Update the status bar item's content according to currently displayed
     * diagnostics.
     */
    public updateStatusBarItem = () => {
        // Set the status bar item's default text ('Ada & SPARK')
        this.statusBar.text = 'Ada & SPARK';

        // Use markdown for the status bar item tiooltip. This allows to have
        // hyperlinks that run actual commands.
        this.statusBar.tooltip = new vscode.MarkdownString('', true);
        this.statusBar.tooltip.isTrusted = true;

        // Prepend the full project path to the tooltip if available, as a
        // clickable link that opens the .gpr file in the editor.
        if (this.cachedProjectUri) {
            const openProjectCmd = `command:vscode.open?${encodeURIComponent(
                JSON.stringify([this.cachedProjectUri]),
            )}`;
            this.statusBar.tooltip.appendMarkdown(
                `**Project:** [${path.basename(this.cachedProjectUri.fsPath)}]` +
                    `(${openProjectCmd})\n\n`,
            );
        }

        // Show the Problems view by default when clicking on the status
        // bar item.
        this.statusBar.command = 'workbench.panel.markers.view.focus';
        let alireProjectLoaded = false;

        // Monitor diagnostics related to project-loading in general, including
        // potential issues reported by Alire.
        const PROJECT_DIAGS_SOURCE = 'ada.project';
        const ALIRE_DIAGS_SOURCE = 'ada.alire';
        const diagnosticSources = [PROJECT_DIAGS_SOURCE, ALIRE_DIAGS_SOURCE];

        // Gather all the diagnostics from the interesting ALS diagnostics' sources.
        // For the status bar we are interested only in project-related diagnostics.
        const alsDiagnostics: vscode.Diagnostic[] = vscode.languages
            .getDiagnostics()
            .flatMap(([, diagnostics]) => diagnostics)
            .filter((diag) => diagnosticSources.includes(diag.source ?? ''));

        // Update the status bar according to the ALS project-related diagnostics
        if (alsDiagnostics.length > 0) {
            // Get the highest severity of the currently displayed project-diagnostics, to
            // update the status bar's colors accordingly.
            const statusBarSeverity: vscode.DiagnosticSeverity = alsDiagnostics
                .map((a) => a.severity)
                .reduce((a, b) => (a < b ? a : b));

            // Check if we have successfully loaded the project through Alire and adapt
            // the status bar item's text contents if it's the case, to mention that
            // Alire was used for project-loading. This is independent of the severity
            // of the diagnostics: even if project-loading has issued warnings or errors
            // (e.g. GPR2 warning about directories being created on a fresh checkout),
            // the project may still have been located and loaded through Alire.
            alireProjectLoaded = alsDiagnostics.some(
                (diagnostic) =>
                    diagnostic.source == PROJECT_DIAGS_SOURCE &&
                    diagnostic.message.includes('Alire'),
            );

            switch (statusBarSeverity) {
                case vscode.DiagnosticSeverity.Error:
                    this.statusBar.tooltip.appendMarkdown(
                        'Project loading has issued errors, see the [Problems]' +
                            '(command:workbench.panel.markers.view.focus) view' +
                            ' for more information.',
                    );
                    this.statusBar.backgroundColor = new vscode.ThemeColor(
                        'statusBarItem.errorBackground',
                    );
                    this.statusBar.color = new vscode.ThemeColor('statusBarItem.errorForeground');
                    break;

                case vscode.DiagnosticSeverity.Warning:
                    this.statusBar.tooltip.appendMarkdown(
                        'Project loading has issued warnings, see the [Problems]' +
                            '(command:workbench.panel.markers.view.focus) view' +
                            ' for more information.',
                    );
                    this.statusBar.backgroundColor = new vscode.ThemeColor(
                        'statusBarItem.warningBackground',
                    );
                    this.statusBar.color = new vscode.ThemeColor('statusBarItem.warningForeground');
                    break;

                default:
                    this.statusBar.backgroundColor = undefined;
                    this.statusBar.color = undefined;

                    if (alireProjectLoaded) {
                        this.statusBar.tooltip.appendMarkdown(
                            'Project was loaded successfully through Alire',
                        );
                    } else {
                        this.statusBar.tooltip.appendMarkdown('Project was loaded successfully.');
                    }
            }

            if (alireProjectLoaded) {
                this.statusBar.text += ' (Alire)';
            }
        } else {
            // We don't have any project-related diagnostics, just clear any color/background color
            // of the status bar.
            this.statusBar.tooltip.appendMarkdown('Project was loaded successfully.');
            this.statusBar.backgroundColor = undefined;
            this.statusBar.color = undefined;
        }

        // Append the project name to the status bar text if the project is known.
        const rootProjectEntry = this.cachedProjectViewInfo
            ? this.cachedProjectViewInfo.projects.get(this.cachedProjectViewInfo.root_project_id)
            : undefined;
        if (rootProjectEntry) {
            this.statusBar.text += ` — ${rootProjectEntry.project.name}`;
        }

        if (this.statusBar.tooltip.value) {
            this.statusBar.tooltip.appendMarkdown('\n\n---\n\n');
        }
        this.statusBar.tooltip.appendMarkdown(
            `[$(terminal) Open Extension Logs](command:${CMD_SHOW_EXTENSION_LOGS}
 "Show Ada Extension Output")

[$(terminal) Open Logs for Ada & SPARK](command:${CMD_SHOW_ADA_LS_OUTPUT}
 "Show Ada Language Server for Ada & SPARK Output")

[$(terminal) Open Logs for GPR](command:${CMD_SHOW_GPR_LS_OUTPUT}
 "Show Ada Language Server for GPR Output")

[$(refresh) Reload Project](command:${CMD_RELOAD_PROJECT} "Reload Project")

[$(debug-restart) Restart Language Servers](command:${CMD_RESTART_LANG_SERVERS}
 "Restart Ada Language Servers")`,
        );
    };

    /**
     * Unregister all the task disposables needed by the extension (e.g: task providers,
     * listeners...).
     */
    public unregisterTaskDisposables = (): void => {
        for (const item of this.taskDisposables) {
            item.dispose();
        }
        this.taskDisposables = [];
    };

    /**
     * Show a popup asking the user to restart the Ada and GPR language
     * servers when some changes are made that require a restart
     * (e.g: terminal environment settings, .als.json configuration).
     * If clearCachesOnRestart is set to true, the extension's caches will also be
     * cleared if the servers get restarted.
     * @param reason - optional description of what changed; defaults to
     * a generic workspace-environment message.
     * @param clearCachesOnRestart - whether to clear the extension's caches when
     * restarting the servers.
     */
    public async showRestartLanguageServersPopup(
        reason: string = 'The workspace environment has changed',
        clearCachesOnRestart: boolean = false,
    ): Promise<void> {
        const restartLabel = 'Restart Language Servers';

        const selection = await vscode.window.showWarningMessage(
            `${reason}: the Ada Language Server instances ` +
                `need to be restarted in order to take the ` +
                `changes into account. ` +
                `Do you want to restart the Ada Language Server instances?`,
            restartLabel,
        );

        // Restart the Ada and GPR language servers if the user asks for it
        // and clear the extension's caches if asked.
        if (selection == restartLabel) {
            if (clearCachesOnRestart) {
                this.clearCacheAndTasks(`${reason}: clearing caches and tasks`);
            }
            void vscode.commands.executeCommand(CMD_RESTART_LANG_SERVERS);
        }
    }

    //  React to changes in configuration to recompute predefined tasks if the user
    //  changes scenario variables' values.
    public configChanged = (e: vscode.ConfigurationChangeEvent) => {
        logger.info('didChangeConfiguration event received');

        if (
            e.affectsConfiguration('ada.scenarioVariables') ||
            e.affectsConfiguration('ada.projectFile')
        ) {
            this.clearCacheAndTasks(
                'project related settings have changed: clearing caches and tasks',
            );
            void this.refreshProjectView();
            void this.refreshScenarioView();
        }

        //  The Project View caches its display preferences. Re-read them when
        //  settings change through Project View commands or the Settings UI.
        //  This keeps the tree and features such as the runtime files listed
        //  by 'Go to File in Project' in sync with the settings.
        if (e.affectsConfiguration('ada.projectView')) {
            this.projectViewProvider?.applyViewSettingsFromConfig();
        }

        //  React to changes made in the environment variables, showing
        //  a popup to reload the VS Code window and thus restart the
        //  Ada and GPR language servers.
        if (e.affectsConfiguration(TERMINAL_ENV_SETTING_NAME)) {
            const new_value = vscode.workspace.getConfiguration().get(TERMINAL_ENV_SETTING_NAME);
            logger.info(`${TERMINAL_ENV_SETTING_NAME} has changed: show reload popup`);
            logger.info(`${TERMINAL_ENV_SETTING_NAME}: ${JSON.stringify(new_value, undefined, 2)}`);

            void this.showRestartLanguageServersPopup();
        }
    };

    /**
     * Clear the extension's cache and, unregister its predefined tasks and register them
     * again to make sure they take into account the current extension's state
     * (environment, loaded project...).
     *
     * @param msg - Log message explaning why the cache is being cleared.
     */
    public clearCacheAndTasks(logMsg = ''): void {
        logger.info(logMsg);
        this.clearALSCache();
        this.unregisterTaskDisposables();
        this.registerTaskDisposables();
    }

    /**
     * Returns the value of the given project attribute, or raises
     * an exception when the queried attribute is not known
     * (i.e: not registered in GPR2's knowledge database).
     *
     * Query results are cached by default so that querying the same attribute
     * multiple times will result in only one request to the server.
     *
     * @param attribute - The name of the project attribute (e.g: 'Target')
     * @param pkg - The name of the attribute's package (e.g: 'Compiler').
     * Can be empty for project-level attributes.
     * @param index - Attribute's index, if any. Can be a file or a language
     * (e.g: 'for Runtime ("Ada") use...').
     * @param useCache - whether to use cached result from previous query. If
     * set to false, the request will be sent to the server and the result will
     * be used to update the cache. This allows refreshing a particular project
     * attribute in the cache.
     * @returns the value of the queried project attribute. Can be either a string or a
     * list of strings, depending on the attribute itself (e.g: 'Main' attribute is
     * specified as a list of strings while 'Target' as a string)
     */
    public getProjectAttributeValue(
        attribute: string,
        pkg: string = '',
        index: string = '',
        useCache = true,
    ): Promise<string | string[]> {
        const queryArgs = {
            attribute: attribute,
            pkg: pkg,
            index: index,
        };

        /**
         * In the JS Map class, keys are compared using something equivalent to
         * ===. So two distinct objects with the same deep content will
         * constitute different keys. A common way of using objects as Map keys
         * is to stringify them.
         */
        const mapKey = JSON.stringify(queryArgs);
        const cachedPromise = useCache ? this.projectAttributeCache.get(mapKey) : undefined;

        if (cachedPromise === undefined) {
            const params: ExecuteCommandParams = {
                command: 'als-get-project-attribute-value',
                arguments: [queryArgs],
            };

            const queryPromise = this.adaClient
                .sendRequest(ExecuteCommandRequest.type, params)
                .then((value) => value as string | string[])
                .catch((err: unknown) => {
                    /**
                     * Evict the cache entry on failure so that subsequent
                     * callers can retry instead of getting a rejected promise.
                     */
                    this.projectAttributeCache.delete(mapKey);
                    throw err;
                });

            /**
             * Cache the pending promise immediately so that concurrent callers
             * requesting the same attribute share the single in-flight request
             * rather than each firing a redundant one.
             */
            if (useCache) {
                this.projectAttributeCache.set(mapKey, queryPromise);
            }

            return queryPromise;
        } else {
            return cachedPromise;
        }
    }

    /**
     *
     * @returns the full path to the `gdb` executable, taking into consideration the
     * `PATH` variable in the `terminal.integrated.env.*` setting if set. Otherwise,
     * the `PATH` variable of the current process environment is considered. When
     * a non-native target is specified, it will be prepeneded to the `gdb` executable
     * before looking in the `PATH` (e.g: `arm-eabi-gdb` for `arm-eabi` target).
     *
     * The current process environment is unlikely to change during the lifetime of
     * the extension, and we already prompt the User to reload the window in case
     * the `terminal.integrated.env.*` variables change. For this reason, we compute
     * the value only on the first call, and cache it for subsequent calls to return
     * it efficiently.
     *
     * @param target - The target for which gdb should be looked for.
     */
    public getOrFindGdb(target: string = ''): string | undefined {
        if (this.cachedGdb === undefined) {
            /**
             * If undefined yet, try to compute it.
             */
            const gdbBaseName = target != '' ? `${target}-gdb` : 'gdb';

            /* If an Alire crate is detected at the project root,
             * check the Alire environment for a debugger.
             * Otherwise default to user terminal settings. */
            const searchEnv = this.cachedAlireCrateFile
                ? getAlireEnv(this.cachedAlireCrateFile)
                : undefined;
            const gdb = which(gdbBaseName, searchEnv);
            if (gdb) {
                this.cachedGdb = gdb;
                logger.info(`Found debugger at: ${gdb}`);
                return this.cachedGdb;
            } else {
                // Not found. Assign null to cache to avoid recomputing at every call.
                this.cachedGdb = null;
                logger.warn(`Could not find '${gdbBaseName}' in PATH.`);
            }
        }

        // When returning, coerce null to undefined because the distinction doesn't
        // matter on the caller side.
        return this.cachedGdb ?? undefined;
    }

    /**
     * @returns the URI of the main project file from the ALS
     */
    public async getProjectUri(): Promise<vscode.Uri | undefined> {
        if (!this.cachedProjectUri) {
            const strUri = (await this.adaClient.sendRequest(ExecuteCommandRequest.type, {
                command: 'als-project-file',
            })) as string;
            if (strUri != '') {
                this.cachedProjectUri = vscode.Uri.parse(strUri, true);
            }
        }

        return this.cachedProjectUri;
    }

    /**
     * Maps a GPR language name to a VS Code language ID.
     * If the GPR language does not map to a known VS Code language ID, returns the
     * lowercased GPR language name as a fallback.
     * This is a best-effort mapping used for the language-override feature: new cases can
     * be added as needed.
     */
    private static gprToVscodeLangId(gprLang: string): string {
        switch (gprLang.toLowerCase()) {
            case 'c++':
                return 'cpp';
            default:
                return gprLang.toLowerCase();
        }
    }

    /**
     * (Re-)builds `fileLanguageMap` from the cached project view information.
     * Only sources whose GPR language maps to a known VS Code language ID
     * are entered into the map.
     *
     * The map is keyed by `fsPath` to avoid mismatches from URI percent-encoding
     * or drive-letter casing differences on Windows. Symlinked workspace roots
     * remain a potential source of silent mismatches if the server and VS Code
     * resolve them differently.
     */
    private buildFileLanguageMap(): void {
        this.fileLanguageMap = new Map();
        if (!this.cachedProjectViewInfo) return;

        for (const entry of this.cachedProjectViewInfo.projects.values()) {
            for (const source of entry.sources) {
                if (!source.language) continue;
                const langId = ExtensionState.gprToVscodeLangId(source.language);
                if (langId) {
                    this.fileLanguageMap.set(vscode.Uri.file(source.file_name).fsPath, langId);
                }
            }
        }
    }

    /**
     * Returns the VS Code language ID for a source file as reported by the
     * GPR project, or undefined if the file does not belong to the loaded
     * GPR project.
     */
    public getLanguageForUri(uri: vscode.Uri): string | undefined {
        return this.fileLanguageMap.get(uri.fsPath);
    }

    /**
     * Returns the project view information last obtained from the ALS, or
     * undefined if no project is loaded or the information could not be
     * fetched. Call `refreshProjectView()` first if a fresh view is required.
     */
    public getProjectViewInfo(): ProjectViewInformation | undefined {
        return this.cachedProjectViewInfo;
    }

    /**
     * Locates the given file in the Project View tree and selects it.
     *
     * Shows an information message and returns false when the file does not
     * belong to the loaded project, or when the tree could not reveal it.
     *
     * @param uri - the URI of the file to reveal
     * @returns whether the file could be revealed
     */
    public async revealUriInProjectView(uri: vscode.Uri): Promise<boolean> {
        const provider = this.projectViewProvider;
        const treeView = this.projectTreeView;
        if (!provider || !treeView) return false;

        const editor = vscode.window.activeTextEditor;
        const position =
            editor?.document.uri.toString() === uri.toString()
                ? editor.selection.active
                : undefined;
        const item = provider.findSourceFileItem(uri, position);

        if (!item) {
            void vscode.window.showInformationMessage(
                `'${path.basename(uri.fsPath)}' is not found in the Project view.`,
            );
            return false;
        }

        try {
            await treeView.reveal(item, { select: true, focus: true, expand: true });
            return true;
        } catch {
            void vscode.window.showInformationMessage(
                `'${path.basename(uri.fsPath)}' could not be found in the Project view.`,
            );
            return false;
        }
    }

    /**
     * Iterates over all currently open text documents and overrides the
     * VS Code language ID for any document whose language is known from
     * the GPR project metadata but does not yet match.
     *
     * This handles files that were already open when the project info was
     * first (or re-)loaded.
     */
    private async applyLanguageOverridesToOpenDocuments(): Promise<void> {
        for (const doc of vscode.workspace.textDocuments) {
            await applyLanguageOverrideToDocument(doc, this.getLanguageForUri(doc.uri));
        }
    }

    /**
     * Refreshes the Project View by fetching project view information from the
     * ALS, rebuilding the language map, applying language overrides to open
     * documents, and notifying the Project View provider of the new data.
     *
     * This runs unconditionally so that the language-override feature works
     * even when the Project View panel is closed or has never been opened.
     *
     * This never rejects: any failure to reach the ALS is logged and leaves an
     * empty project state. Callers can therefore await it and then inspect
     * `getProjectViewInfo()` to tell whether a project is available.
     */
    public async refreshProjectView(): Promise<void> {
        const revision = ++this.projectViewRevision;
        this.cachedUnitHierarchyInfo = undefined;
        this.unitHierarchyRequest = undefined;
        this.projectViewProvider?.setUnitHierarchyInfo(undefined);
        // Clear the cached project URI to fetch a fresh one
        this.cachedProjectUri = undefined;

        try {
            //  getProjectUri() queries the ALS, so it rejects when the server
            //  is restarting or otherwise unavailable. It has to stay inside
            //  the try, so that such a failure yields an empty project state
            //  like any other failure to fetch the project information.
            //
            //  The ALS answers these queries only once any pending project
            //  reload is done, which can take several seconds on large
            //  projects: show the view's progress bar meanwhile, so that the
            //  view does not look up to date while it is not.
            const raw = await vscode.window.withProgress(
                { location: { viewId: 'projectView' } },
                async () => {
                    const projectUri = await this.getProjectUri();
                    return projectUri
                        ? await vscode.commands.executeCommand<Raw_ProjectViewResponse | null>(
                              CMD_PROJECT_VIEW_INFORMATION,
                          )
                        : null;
                },
            );

            if (revision !== this.projectViewRevision) return;
            if (raw?.projects) {
                this.cachedProjectViewInfo = parseProjectViewResponse(raw);
                this.buildFileLanguageMap();
                await this.applyLanguageOverridesToOpenDocuments();
            } else {
                this.cachedProjectViewInfo = undefined;
                this.fileLanguageMap = new Map();
            }
        } catch (error) {
            if (revision !== this.projectViewRevision) return;
            logger.error(`Failed to fetch project view information: ${String(error)}`);
            this.cachedProjectViewInfo = undefined;
            this.fileLanguageMap = new Map();
        }

        if (revision !== this.projectViewRevision) return;
        if (this.projectViewProvider) {
            this.projectViewProvider.setProjectViewInfo(this.cachedProjectViewInfo);
        }

        this.updateProjectViewDescription();
        if (this.projectTreeView) {
            const filter = this.projectViewProvider?.getFilter();
            this.projectTreeView.message = filter ? `Filtered by: "${filter}"` : undefined;
        }

        // Refresh the unit hierarchy if the Project View is currently in "units" mode.
        // This ensures that the unit hierarchy is up-to-date with the latest
        // project information.
        if (this.projectViewProvider?.mode === ProjectViewMode.UNIT_HIERARCHY)
            await this.refreshUnitHierarchy();

        // Refresh the status bar to reflect the updated project name.
        this.updateStatusBarItem();
    }

    /**
     * Shows the root project and active layout next to the view's fixed title.
     */
    public updateProjectViewDescription(): void {
        if (this.projectTreeView) {
            const rootEntry = this.cachedProjectViewInfo
                ? this.cachedProjectViewInfo.projects.get(
                      this.cachedProjectViewInfo.root_project_id,
                  )
                : undefined;
            const mode =
                this.projectViewProvider?.mode === ProjectViewMode.UNIT_HIERARCHY
                    ? 'Unit Hierarchy'
                    : 'Files';
            this.projectTreeView.description = [rootEntry?.project.name, mode]
                .filter(Boolean)
                .join(' · ');
        }
    }

    /**
     * Fetches unit metadata on demand and keeps it until the project reloads.
     * Collecting all units after each source edit would be too costly.
     * Older requests cannot replace data from a new project.
     */
    public async refreshUnitHierarchy(): Promise<void> {
        // Reuse cached data or a pending request for the current project.
        if (!this.cachedProjectViewInfo || this.cachedUnitHierarchyInfo) return;
        if (this.unitHierarchyRequest) return this.unitHierarchyRequest;

        // Remember the project revision and show progress while querying ALS.
        const revision = this.projectViewRevision;
        const request = vscode.window.withProgress(
            { location: { viewId: 'projectView' } },
            async () => {
                try {
                    // Check that the connected server supports the command.
                    const commands =
                        this.adaClient.initializeResult?.capabilities.executeCommandProvider
                            ?.commands;
                    if (!commands?.includes(CMD_UNIT_HIERARCHY_INFORMATION)) {
                        throw new Error(
                            'The Ada language server does not support the unit hierarchy command',
                        );
                    }
                    const info =
                        await vscode.commands.executeCommand<UnitHierarchyInformation | null>(
                            CMD_UNIT_HIERARCHY_INFORMATION,
                        );

                    // Discard results if the project was reloaded during the query.
                    if (revision !== this.projectViewRevision) return;

                    // Pass the returned ALS data to the provider and restore
                    // the filter message in unit mode.
                    this.cachedUnitHierarchyInfo = info ?? undefined;
                    this.projectViewProvider?.setUnitHierarchyInfo(this.cachedUnitHierarchyInfo);
                    if (
                        this.projectTreeView &&
                        this.projectViewProvider?.mode === ProjectViewMode.UNIT_HIERARCHY
                    ) {
                        const filter = this.projectViewProvider.getFilter();
                        this.projectTreeView.message = info
                            ? filter
                                ? `Filtered by: "${filter}"`
                                : undefined
                            : 'No unit hierarchy is available for this project.';
                    }
                } catch (error) {
                    // Ignore failures from older projects, as with successful replies.
                    if (revision !== this.projectViewRevision) return;
                    logger.error(`Failed to fetch unit hierarchy information: ${String(error)}`);
                    if (
                        this.projectTreeView &&
                        this.projectViewProvider?.mode === ProjectViewMode.UNIT_HIERARCHY
                    ) {
                        this.projectTreeView.message =
                            'Unable to load the unit hierarchy. See the Ada extension logs.';
                    }
                }
            },
        );

        // Share this request with concurrent callers until it finishes.
        this.unitHierarchyRequest = Promise.resolve(request);
        try {
            await this.unitHierarchyRequest;
        } finally {
            // A reload may have started another request: leave it intact.
            if (revision === this.projectViewRevision) this.unitHierarchyRequest = undefined;
        }
    }

    /**
     * Refreshes the Scenario View by fetching scenario (external) variables
     * information from the ALS and notifying the Scenario View provider of
     * the new data.
     */
    public async refreshScenarioView(): Promise<void> {
        if (!this.scenarioViewProvider) {
            return;
        }

        const provider = this.scenarioViewProvider;

        //  As in refreshProjectView, show the view's progress bar while the
        //  ALS finishes any pending project reload, so that the previous
        //  values are not mistaken for the new ones.
        await vscode.window.withProgress({ location: { viewId: 'scenarioView' } }, async () => {
            const projectUri = await this.getProjectUri();

            if (!projectUri) {
                provider.setScenarioVariables([]);
                return;
            }

            try {
                const raw =
                    await vscode.commands.executeCommand<Raw_ScenarioVariablesResponse | null>(
                        CMD_SCENARIO_VARIABLES_INFORMATION,
                    );
                provider.setScenarioVariables(raw ? parseScenarioVariablesResponse(raw) : []);
            } catch (error) {
                logger.error(`Failed to fetch scenario variables information: ${String(error)}`);
                provider.setScenarioVariables([]);
            }
        });
    }

    /**
     * Returns true if the loaded project is a native project, false if
     * it's a cross/bare-metal one.
     *
     * @returns a boolean indicating if the loaded project is a native one.
     */
    public async isNativeProject(): Promise<boolean> {
        const targetPrefix = await this.getTargetPrefix();
        return targetPrefix == '' || targetPrefix === undefined;
    }

    /**
     * Returns the target prefix that should be used when spawning tools
     * like gnat, gcc or gdb.
     * For instance if the project has an 'arm-eabi' target, this
     * function will return 'arm-eabi'. For native projects, this
     * will return an empty string.
     *
     * @returns the target prefix
     */
    public async getTargetPrefix(): Promise<string> {
        if (this.cachedTargetPrefix === undefined) {
            // Get the compiler driver's path from the Compiler.Driver project
            // attribute, and delete the last bit to get the prefix.
            // We get an exception when the attribute is not defined, which can
            // happen when there is no available toolchain for the project's target:
            // in that case, consider the project as a native one.
            try {
                const driverPath = (await this.getProjectAttributeValue(
                    'driver',
                    'compiler',
                    'ada',
                )) as string;
                logger.info(`Got Project.Compiler.Driver ("ada") = ${driverPath}`);
                const driver = path.basename(driverPath);
                this.cachedTargetPrefix = driver.substring(0, driver.lastIndexOf('-'));
                logger.info(`Computed target prefix: ${this.cachedTargetPrefix}`);
            } catch (err) {
                const errMessage =
                    err instanceof Error ? err.message : typeof err === 'string' ? err : '';
                logger.warn(`Failed to get Project.Compiler.Driver ("ada"): ${errMessage}`);
                logger.warn('Assuming empty target prefix');
                this.cachedTargetPrefix = '';
            }
        }

        return this.cachedTargetPrefix;
    }

    /**
     * Returns the debug server address that should be used when debugging executables
     * built for non-native projects.
     * This checks for the IDE'Program_Host project attribute if {@link forGNATemulator} is
     * set to false, and the Emulator'Debug_Port otherwise (GNATemulator project attribute).
     * @param forGNATemulator - Set it to true to retrieve the debug server address that should
     * be used by GNATemulator.
     * @returns the debug server address, as a string (e.g: 'localhost:1234')
     */
    public async getDebugServerAddress(forGNATemulator = false): Promise<string | null> {
        type AttributeID = {
            name: string;
            package: string;
        };

        if (this.cachedDebugServerAddress === undefined) {
            const attrID: AttributeID = {
                name: forGNATemulator ? 'Debug_Port' : 'Program_Host',
                package: forGNATemulator ? 'Emulator' : 'IDE',
            };
            try {
                const debugServerAddress = (await this.getProjectAttributeValue(
                    attrID.name,
                    attrID.package,
                )) as string;
                logger.info(`Got Project.${attrID.package}.${attrID.name} = ${debugServerAddress}`);
                this.cachedDebugServerAddress = forGNATemulator
                    ? `localhost:${debugServerAddress}`
                    : debugServerAddress;
                logger.info(`Computed debug server address: ${this.cachedDebugServerAddress}`);
            } catch (err) {
                const errMessage =
                    err instanceof Error ? err.message : typeof err === 'string' ? err : '';
                logger.warn(
                    `Failed to get Project.${attrID.package}.${attrID.name}: ${errMessage}`,
                );
                logger.warn('Assuming there is no debug server address');
                this.cachedDebugServerAddress = null;
            }
        }

        return this.cachedDebugServerAddress;
    }

    /**
     * @returns the full path of the main project file from the ALS
     */
    public async getProjectFile(): Promise<string> {
        return (await this.getProjectUri())?.fsPath ?? '';
    }

    /**
     *
     * @returns the full path of the project object directory obtained from the ALS
     */
    public getObjectDir(): Promise<string> {
        if (!this.cachedObjectDir) {
            this.cachedObjectDir = this.adaClient
                .sendRequest(ExecuteCommandRequest.type, { command: 'als-object-dir' })
                .then((value) => value as string)
                .catch((err: unknown) => {
                    this.cachedObjectDir = undefined;
                    throw err;
                });
        }

        return this.cachedObjectDir;
    }

    /**
     *
     * @returns the list of source directories defined in the project loaded by the ALS
     */
    public getSourceDirs(): Promise<ALSSourceDirDescription[]> {
        if (this.cachedSourceDirs === undefined) {
            this.cachedSourceDirs = this.adaClient
                .sendRequest(ExecuteCommandRequest.type, { command: 'als-source-dirs' })
                .then((value) => value as ALSSourceDirDescription[])
                .catch((err: unknown) => {
                    this.cachedSourceDirs = undefined;
                    throw err;
                });
        }

        return this.cachedSourceDirs;
    }

    /**
     *
     * @returns the list of full paths of main sources defined in the project from the ALS
     */
    public getMains(): Promise<string[]> {
        if (!this.cachedMains) {
            this.cachedMains = this.adaClient
                .sendRequest(ExecuteCommandRequest.type, { command: 'als-mains' })
                .then((value) => value as string[])
                .catch((err: unknown) => {
                    this.cachedMains = undefined;
                    throw err;
                });
        }

        return this.cachedMains;
    }

    /**
     *
     * @returns the list of full paths of executables corresponding to main
     * sources defined in the project from the ALS
     */
    public getExecutables(): Promise<string[]> {
        if (!this.cachedExecutables) {
            this.cachedExecutables = this.adaClient
                .sendRequest(ExecuteCommandRequest.type, { command: 'als-executables' })
                .then((value) => value as string[])
                .catch((err: unknown) => {
                    this.cachedExecutables = undefined;
                    throw err;
                });
        }

        return this.cachedExecutables;
    }

    public async getAlireCrateFile(): Promise<vscode.Uri | null> {
        if (this.cachedAlireCrateFile == undefined) {
            const alireTomls = await vscode.workspace.findFiles('alire.toml', null, 1);
            this.cachedAlireCrateFile = alireTomls.length > 0 ? alireTomls[0] : null;
        }

        return this.cachedAlireCrateFile;
    }

    /**
     *
     * @returns the SPARK task provider which can be useful for resolving tasks
     * created on the fly, e.g. when running SPARK CodeLenses.
     */
    public getSparkTaskProvider() {
        return this.sparkTaskProvider;
    }

    /**
     *
     * @returns the Ada task provider which can be useful for resolving tasks
     * created on the fly, e.g. when running GNATtest tests in coverage mode.
     */
    public getAdaTaskProvider() {
        return this.adaTaskProvider;
    }

    /**
     *
     * @returns path under the project object dir where the VS Code extension can
     * store temporary state
     */
    public async getVSCodeObjectSubdir(): Promise<string> {
        return path.join(await this.getObjectDir(), 'vscode-ada');
    }
}

const currentlyOpenedSASSarifs: Set<vscode.Uri> = new Set();
const currentlyOpenedGnatproveSarifs: Set<vscode.Uri> = new Set();

async function closeSARIFViewerIfNeeded(e: vscode.TaskStartEvent) {
    /**
     * SARIF reports need to be closed and reopened to refresh their content.
     *
     * Moreover, overwriting a SARIF report that is currently opened in the
     * SARIF Viewer seems to trigger sporadic errors. So it's better to close
     * the SARIF report at the start of the task.
     *
     * Finally, closing the SARIF report at the start of the task avoids the
     * situation where the analysis fails and an obsolete report is still
     * displayed in the viewer.
     *
     * Reports must be managed separately for GNATprove and for GNAT
     * SAS because we don't want an execution of GNAT SAS to close
     * reports opened for GNATprove and vice versa.
     */

    const task = e.execution.task;
    if (
        task.definition.type == TASK_TYPE_SPARK ||
        isGnatSASSarifTask(task) ||
        /**
         * Closing the report at the start of the `gnatsas report sarif` task
         * is not enough since that task is not reached if the `gnatsas analyze`
         * step fails.
         *
         * Consequently, we close the report also when the GNAT SAS
         * analyze+report compound task is started.
         */
        isGnatSASCompoundSarifTask(task)
    ) {
        const sarif = await getSarifExtAPI();
        if (sarif) {
            const current =
                task.definition.type == TASK_TYPE_SPARK
                    ? currentlyOpenedGnatproveSarifs
                    : currentlyOpenedSASSarifs;

            await sarif.closeLogs([...current]);
            current.clear();
        }
    }
}

function isGnatSASSarifTask(task: vscode.Task): boolean {
    return (
        task.definition.type == TASK_TYPE_ADA &&
        !!(task.definition as SimpleTaskDef).args?.some((arg) => getArgValue(arg).includes('sarif'))
    );
}

function isGnatSASCompoundSarifTask(task: vscode.Task): boolean {
    return (
        task.definition.type == TASK_TYPE_ADA &&
        !!(task.definition as SimpleTaskDef).compound?.some((t) =>
            t.includes(TASK_GNATSAS_REPORT.label),
        )
    );
}

async function updateMetricsDiagnostics(document: vscode.TextDocument): Promise<void> {
    // Only update diagnostics for Ada source files
    if (document.languageId === 'ada') {
        const metricsThresholds = getMetricsThresholds();

        // If no thresholds are configured, we don't need to compute diagnostics,
        // but clear existing ones if any.
        if (!metricsThresholds) {
            adaExtState.metricDiagnostics.delete(document.uri);
            return;
        }

        adaExtState.metricDiagnostics.delete(document.uri);
        const objectDir = await adaExtState.getObjectDir();
        const metricsXml = findMetricsXmlForSource(document.uri.fsPath, objectDir);
        const diagnostics: vscode.Diagnostic[] = [];

        if (metricsXml) {
            const parsed = await parseMetricsXml(metricsXml);
            if (parsed && Array.isArray(parsed.units)) {
                const { units, displayNames } = parsed;

                // Iterate over the metrics of each compilation unit and create diagnostics for
                // those exceeding the configured thresholds
                for (const unit of units) {
                    if (unit.sloc) {
                        for (const [key, value] of Object.entries(unit.metrics)) {
                            if (unit.sloc) {
                                // Create a diagnostic for this metric if it
                                // exceeds the configured threshold
                                const diagnostic: vscode.Diagnostic | undefined =
                                    createMetricDiagnostic(key, value, unit.sloc, displayNames);

                                // Only create a diagnostic if the metric value
                                // exceeds the configured threshold
                                if (diagnostic) {
                                    diagnostics.push(diagnostic);
                                }
                            }
                        }
                    }
                }
                // Update the diagnostics collection for this document with
                // the new diagnostics
                adaExtState.metricDiagnostics.set(document.uri, diagnostics);
            }
        }
    }
}

/**
 * Refresh the metrics code lenses when a task that might have updated the
 * metrics XML files ends (i.e: gnatmetric tasks).
 */
async function updateMetricsIfNeeded(e: vscode.TaskProcessEndEvent) {
    const task = e.execution.task;
    if (isGNATmetricTask(task)) {
        adaExtState.adaCodelensProvider.refresh();
        // Refresh metrics diagnostics for all open Ada documents
        for (const doc of vscode.workspace.textDocuments) {
            await updateMetricsDiagnostics(doc);
        }
    }
}

/**
 * Hint the User to run the GNATcoverage setup task when the task that builds
 * the instrumented project for coverage analysis fails. A missing/outdated
 * GNATcoverage runtime library (i.e: the User never ran, or needs to re-run,
 * the 'GNATcoverage - Setup runtime library' task) is a common cause of
 * failure for this task, surfacing as gprbuild being unable to find
 * 'gnatcov_rts.gpr'.
 */
async function hintGnatcovSetupIfNeeded(e: vscode.TaskProcessEndEvent) {
    const task = e.execution.task;
    if (
        e.exitCode !== undefined &&
        e.exitCode !== 0 &&
        getConventionalTaskLabel(task) == getConventionalTaskLabel(TASK_GNATCOV_BUILD_INSTRUMENTED)
    ) {
        const action = await showTaskError(
            task,
            'Failed to build the instrumented project for coverage analysis. ' +
                'If the failure relates to the GNATcoverage runtime library ' +
                "(e.g. 'gnatcov_rts.gpr' not found), make sure it has been set up first.",
            'Run Setup Task',
        );
        if (action === 'Run Setup Task') {
            void vscode.commands.executeCommand(
                'workbench.action.tasks.runTask',
                getConventionalTaskLabel(TASK_GNATCOV_SETUP),
            );
        }
    }
}

/**
 *
 * Open the SARIF Viewer if the given task outputs its results in
 * a SARIF file (e.g: GNAT SAS Report task).
 */
async function openSARIFViewerIfNeeded(e: vscode.TaskProcessEndEvent) {
    const task = e.execution.task;
    const definition: SimpleTaskDef = task.definition;

    /**
     * Open the SARIF Viewer only if the task executed successfully.
     */
    if (definition && e.exitCode === 0) {
        const args = definition.args;

        // SPARK tasks with problem matchers already display their diagnostics.
        if (
            (definition.type == TASK_TYPE_SPARK && !hasTaskProblemMatchers(task)) ||
            isGnatSASSarifTask(task)
        ) {
            const sarifExtAPI = await getSarifExtAPI();

            if (!sarifExtAPI) {
                // Could not access the SARIF Viewer extension API
                logger.warn(
                    'Could not access the SARIF Viewer extension API: is the extension installed?',
                );
                return;
            }

            if (definition.type == TASK_TYPE_SPARK) {
                /**
                 * Find new reports and open them
                 */
                const objDir = await adaExtState.getObjectDir();
                const gnatproveDir = path.join(objDir, 'gnatprove');
                if (existsSync(gnatproveDir)) {
                    const gnatProveUri = vscode.Uri.file(gnatproveDir);
                    const sarifFiles = await vscode.workspace.fs.readDirectory(gnatProveUri);
                    const sarifUris = sarifFiles
                        .filter(
                            ([name, type]) =>
                                type === vscode.FileType.File && name.endsWith('.sarif'),
                        )
                        .map(([name]) => vscode.Uri.joinPath(gnatProveUri, name));

                    await sarifExtAPI.openLogs(sarifUris);
                    sarifUris.forEach((v) => currentlyOpenedGnatproveSarifs.add(v));
                }
            } else {
                const execution = task.execution;
                let cwd = undefined;

                if (
                    execution instanceof vscode.ProcessExecution ||
                    execution instanceof vscode.ShellExecution
                ) {
                    cwd = execution.options?.cwd;
                }

                if (!cwd && vscode.workspace.workspaceFolders) {
                    cwd = vscode.workspace.workspaceFolders[0].uri.fsPath;
                }

                if (!cwd) {
                    // Could not determine the current working directory
                    logger.warn('Could not determine the current working directory');
                    return;
                }

                const cwdURI = vscode.Uri.file(cwd);

                /**
                 * Find the SARIF output file argument
                 */
                const outputFilePathArgRaw = args!.find((arg) =>
                    getArgValue(arg).includes('.sarif'),
                );

                if (outputFilePathArgRaw) {
                    // Convert the raw argument into a string
                    const outputFilePathArg = getArgValue(outputFilePathArgRaw);

                    // The SARIF output file can be specified as '--output=path/to/file.sarif':
                    // split the argument on '=' if that's the case, to retrieve only the file path
                    const outputFilePath = outputFilePathArg.includes('=')
                        ? outputFilePathArg.split('=').pop()
                        : outputFilePathArg;
                    if (outputFilePath) {
                        const sarifFileURI = isAbsolute(outputFilePath)
                            ? vscode.Uri.file(outputFilePath)
                            : vscode.Uri.joinPath(cwdURI, outputFilePath);
                        if (existsSync(sarifFileURI.fsPath)) {
                            await sarifExtAPI.openLogs([sarifFileURI]);
                            currentlyOpenedSASSarifs.add(sarifFileURI);
                        }
                    }
                }
            }
        }
    }
}
