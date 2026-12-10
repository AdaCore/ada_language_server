/* eslint-disable @typescript-eslint/no-unused-vars */
/* eslint-disable max-len */
import assert from 'assert';
import {
    copyFileSync,
    existsSync,
    mkdirSync,
    mkdtempSync,
    readFileSync,
    rmSync,
    writeFileSync,
} from 'fs';
import { tmpdir } from 'os';
import path from 'path';
import * as vscode from 'vscode';
import { getEnclosingSymbol, getSelectedRegion } from '../../src/commands';
import { exe, getProjectFile, gprScenarioArgs, TERMINAL_ENV_SETTING_NAME } from '../../src/helpers';
import {
    createAdaTaskProvider,
    createSparkTaskProvider,
    findTaskByName,
    getConventionalTaskLabel,
    getProcessTaskEnvironment,
    isFromWorkspace,
    runTaskAndGetResult,
    runTaskSequence,
    SimpleTaskDef,
    TASK_TYPE_ADA,
    DEFAULT_PROBLEM_MATCHERS,
} from '../../src/taskProviders';
import {
    activate,
    closeAllEditors,
    getCmdLine,
    getCommandLines,
    isCoreTask,
    isGNATcovTask,
    testTask,
    waitForExpectedDiagnostics,
} from '../utils';

// npm's Node executable can run task scripts without relying on Electron's
// executable supporting node mode inside the Windows task terminal.
const nodeExecutable = process.env.npm_node_execpath ?? process.execPath;

suite('Task Providers', function () {
    let projectPath: string;

    this.beforeAll(async () => {
        await activate();
        projectPath = await getProjectFile();
    });

    this.beforeEach(function () {
        // Set timeout to 15 seconds unless already configured to more
        this.timeout(Math.max(this.timeout(), 15000));
    });

    /**
     * Check that the list of offered Ada tasks is expected.
     */
    test('Ada tasks list', async () => {
        const prov = createAdaTaskProvider();
        const tasks = await prov.provideTasks();
        assert(tasks);

        const expectedTasksList = `
ada: Clean current project
ada: Build current project
ada: Check current file
ada: Compile current file
ada: Generate documentation from the project
ada: Build main - src/main1.adb
ada: Run main - src/main1.adb
ada: Build and run main - src/main1.adb
ada: Build main - src/test.adb
ada: Run main - src/test.adb
ada: Build and run main - src/test.adb
`.trim();

        const actualTaskList = tasks
            .filter(isCoreTask)
            .map((t) => `${t.source}: ${t.name}`)
            .join('\n');
        assert.strictEqual(actualTaskList, expectedTasksList);
    });

    test('Ada task command lines', async function () {
        const expectedCmdLines = `
ada: Clean current project - gprclean -P ${projectPath}
ada: Build current project - gprbuild -P ${projectPath} -cargs:ada -gnatef
ada: Check current file - gprbuild -q -f -c -u -gnatc -P ${projectPath} \${fileBasename} -cargs:ada -gnatef
ada: Compile current file - gprbuild -q -f -c -u -P ${projectPath} \${fileBasename} -cargs:ada -gnatef
ada: Generate documentation from the project - gnatdoc -P ${projectPath}
ada: Build main - src/main1.adb - gprbuild -P ${projectPath} src/main1.adb -cargs:ada -gnatef
ada: Run main - src/main1.adb - .${path.sep}obj${path.sep}main1exec${exe}
ada: Build main - src/test.adb - gprbuild -P ${projectPath} src/test.adb -cargs:ada -gnatef
ada: Run main - src/test.adb - .${path.sep}obj${path.sep}test${exe}
`.trim();

        const prov = createAdaTaskProvider();
        /**
         * Exclude GNAT SAS tasks because they are tested in integration-testsuite.
         */
        const actualCommandLines = await getCommandLines(prov, isCoreTask);
        assert.equal(actualCommandLines, expectedCmdLines);
    });

    test('GNATcoverage tasks list', async () => {
        const prov = createAdaTaskProvider();
        const tasks = await prov.provideTasks();
        assert(tasks);

        const expectedTasksList = `
ada: GNATcoverage - Setup runtime library
ada: GNATcoverage - Instrument project
ada: GNATcoverage - Build instrumented project
ada: GNATcoverage - Generate report - src/main1.adb
ada: GNATcoverage - Run all actions - src/main1.adb
ada: GNATcoverage - Generate report - src/test.adb
ada: GNATcoverage - Run all actions - src/test.adb
`.trim();

        const actualTaskList = tasks
            .filter(isGNATcovTask)
            .map((t) => `${t.source}: ${t.name}`)
            .join('\n');
        assert.strictEqual(actualTaskList, expectedTasksList);
    });

    test('GNATcoverage task command lines', async function () {
        /**
         * Unlike `${command:ada.gprProjectArgs}`, `${command:ada.getObjectDir}`
         * and `${workspaceFolder}` appear embedded within a larger argument
         * (e.g. `--output-dir=${command:ada.getObjectDir}`), so they are left
         * untouched by the task provider and only get resolved by VS Code
         * itself when the task actually runs. They therefore appear literally
         * below, since this test only resolves the tasks without running them.
         */
        const expectedCmdLines = `
ada: GNATcoverage - Setup runtime library - gnatcov setup
ada: GNATcoverage - Instrument project - gnatcov instrument -P ${projectPath} --level=stmt --dump-filename-simple
ada: GNATcoverage - Build instrumented project - gprbuild -m -s -P ${projectPath} --src-subdirs=gnatcov-instr --implicit-with=gnatcov_rts.gpr -cargs:ada -gnatef
ada: GNATcoverage - Generate report - src/main1.adb - gnatcov coverage -P ${projectPath} --level=stmt --annotate=xml --output-dir=\${command:ada.getObjectDir} -T \${workspaceFolder}/main1exec${exe}.srctrace
ada: GNATcoverage - Generate report - src/test.adb - gnatcov coverage -P ${projectPath} --level=stmt --annotate=xml --output-dir=\${command:ada.getObjectDir} -T \${workspaceFolder}/test${exe}.srctrace
`.trim();

        const prov = createAdaTaskProvider();
        const actualCommandLines = await getCommandLines(prov, isGNATcovTask);
        assert.equal(actualCommandLines, expectedCmdLines);
    });

    /**
     * Check that starting from a User-defined task, the task provider is able
     * to resolve it into a complete task with the expected command line.
     */
    test('Resolving User task', async () => {
        const prov = createAdaTaskProvider();

        const def: SimpleTaskDef = {
            type: 'ada',
            command: 'gprbuild',
            args: ['${command:ada.gprProjectArgs}', '-d'],
        };
        const task = new vscode.Task(def, vscode.TaskScope.Workspace, 'My Task', 'ada');
        const resolved = await prov.resolveTask(task);

        assert(resolved);
        assert(resolved.execution);

        const exec = resolved.execution as vscode.ProcessExecution;

        const actualCmd = getCmdLine(exec);

        /**
         * The workspace doesn't have the ada.projectFile setting set, so the
         * extension will use the full path to the project file obtained from
         * the ALS.
         */
        const expectedCmd = `gprbuild -P ${projectPath} -d`;

        assert.strictEqual(actualCmd, expectedCmd);
    });

    test('Process task environment macros are expanded', async () => {
        assert(vscode.workspace.workspaceFolders);
        const workspace = vscode.workspace.workspaceFolders[0].uri.fsPath;
        const config = vscode.workspace.getConfiguration();
        const previousEnv = config.inspect(TERMINAL_ENV_SETTING_NAME)?.workspaceValue;
        const previousRetained = process.env.ALS_TASK_ENV_RETAINED;
        const previousRemoved = process.env.ALS_TASK_ENV_REMOVED;
        const root = mkdtempSync(path.join(tmpdir(), 'als process environment '));

        try {
            await vscode.window.showTextDocument(
                vscode.Uri.file(path.join(workspace, 'src', 'test.adb')),
            );
            process.env.ALS_TASK_ENV_RETAINED = 'inherited value';
            process.env.ALS_TASK_ENV_REMOVED = 'remove inherited value';
            await config.update(
                TERMINAL_ENV_SETTING_NAME,
                {
                    ...(config.get(TERMINAL_ENV_SETTING_NAME) ?? {}),
                    PATH: '${env:PATH}' + path.delimiter + '${workspaceFolder}/task tools',
                    ALS_TASK_ENV_LITERAL: 'literal value',
                    ALS_TASK_ENV_DIRECTORY: '${fileDirname}',
                    ALS_TASK_ENV_REMOVED: null,
                    ELECTRON_RUN_AS_NODE: '1',
                },
                vscode.ConfigurationTarget.Workspace,
            );

            for (const prov of [createAdaTaskProvider(), createSparkTaskProvider()]) {
                const reportFile = path.join(root, prov.taskType + '.json');
                const task = await prov.resolveTask(
                    new vscode.Task(
                        {
                            type: prov.taskType,
                            command: nodeExecutable,
                            args: [
                                '-e',
                                `require('fs').writeFileSync(process.argv[1], JSON.stringify({
                                    retained: process.env.ALS_TASK_ENV_RETAINED,
                                    removed: 'ALS_TASK_ENV_REMOVED' in process.env,
                                    literal: process.env.ALS_TASK_ENV_LITERAL,
                                    directory: process.env.ALS_TASK_ENV_DIRECTORY
                                }))`,
                                reportFile,
                            ],
                        },
                        vscode.TaskScope.Workspace,
                        'Task with terminal environment macros',
                        prov.taskType,
                    ),
                );
                assert(task?.execution instanceof vscode.ProcessExecution);
                const env = task.execution.options?.env;
                assert(env);
                assert.strictEqual(
                    env.PATH,
                    (process.platform === 'win32' ? (process.env.PATH ?? '') : '${env:PATH}') +
                        path.delimiter +
                        '${workspaceFolder}/task tools',
                );
                assert.strictEqual(env.ALS_TASK_ENV_DIRECTORY, '${fileDirname}');
                assert.strictEqual(env.ALS_TASK_ENV_LITERAL, 'literal value');
                assert.strictEqual(env.ALS_TASK_ENV_RETAINED, 'inherited value');
                assert(!('ALS_TASK_ENV_REMOVED' in env));
                assert.strictEqual(process.env.ALS_TASK_ENV_REMOVED, 'remove inherited value');

                assert.strictEqual(await runTaskAndGetResult(task), 0);
                const report = JSON.parse(readFileSync(reportFile, 'utf8')) as {
                    directory: string;
                };
                // VS Code variables and Uri.fsPath can use different drive-letter
                // casing on Windows while referring to the same directory.
                report.directory = vscode.Uri.file(report.directory).fsPath;
                assert.deepStrictEqual(report, {
                    retained: 'inherited value',
                    removed: false,
                    literal: 'literal value',
                    directory: path.join(workspace, 'src'),
                });
            }
        } finally {
            if (previousRetained === undefined) delete process.env.ALS_TASK_ENV_RETAINED;
            else process.env.ALS_TASK_ENV_RETAINED = previousRetained;
            if (previousRemoved === undefined) delete process.env.ALS_TASK_ENV_REMOVED;
            else process.env.ALS_TASK_ENV_REMOVED = previousRemoved;
            await config.update(
                TERMINAL_ENV_SETTING_NAME,
                previousEnv,
                vscode.ConfigurationTarget.Workspace,
            );
            rmSync(root, { recursive: true, force: true, maxRetries: 3, retryDelay: 100 });
        }
    });

    test('Customized task Path overrides the Windows executable search path', async () => {
        const config = vscode.workspace.getConfiguration();
        const previousTasks = config.get<vscode.TaskDefinition[]>('tasks.tasks');
        const override = 'C:\\task tools\\bin';
        try {
            await config.update(
                'tasks.tasks',
                [
                    ...(previousTasks ?? []),
                    {
                        type: TASK_TYPE_ADA,
                        label: 'Task with Path override',
                        command: 'gprbuild',
                        args: [],
                        options: { env: { Path: override } },
                    },
                ],
                vscode.ConfigurationTarget.Workspace,
            );
            const definition = { type: TASK_TYPE_ADA, command: 'gprbuild', args: [] };
            for (const [name, source] of [
                ['Task with Path override', 'Workspace'],
                ['An auto-detected task with another label', TASK_TYPE_ADA],
            ]) {
                const task = new vscode.Task(definition, vscode.TaskScope.Workspace, name, source);
                const env = getProcessTaskEnvironment(task, 'win32');
                assert.deepStrictEqual(
                    Object.keys(env).filter((key) => key.toLowerCase() === 'path'),
                    ['Path'],
                );
                assert(!env.Path.includes('${env:PATH}'));
            }
            if (process.platform !== 'win32') return;
            const task = (await vscode.tasks.fetchTasks({ type: TASK_TYPE_ADA })).find(
                (candidate) => candidate.name === 'Task with Path override',
            );
            assert(task?.execution instanceof vscode.ProcessExecution);
            const env = task.execution.options?.env;
            assert(env);
            const pathKeys = Object.keys(env).filter((key) => key.toLowerCase() === 'path');
            assert.deepStrictEqual(pathKeys, ['Path']);
            assert.strictEqual(env.Path, override);
        } finally {
            await config.update('tasks.tasks', previousTasks, vscode.ConfigurationTarget.Workspace);
        }
    });

    test('Task PATH macros are expanded before Windows executable lookup', async () => {
        const config = vscode.workspace.getConfiguration();
        const previousTasks = config.get<vscode.TaskDefinition[]>('tasks.tasks');
        const terminalSetting = 'terminal.integrated.env.windows';
        const previousEnv = config.inspect(terminalSetting)?.workspaceValue;
        const root = mkdtempSync(path.join(tmpdir(), 'als task PATH macros '));
        const toolDir = path.join(root, 'tools with spaces', 'bin');
        const inheritedPath = process.env.PATH ?? '';
        const expectedPath = inheritedPath + ';' + toolDir;
        const probe = 'als-task-path-probe.exe';
        try {
            mkdirSync(toolDir, { recursive: true });
            if (process.platform === 'win32') {
                copyFileSync(nodeExecutable, path.join(toolDir, probe));
            }
            await config.update(
                terminalSetting,
                {
                    ...config.get<Record<string, string | null>>(terminalSetting),
                    ALS_TASK_PATH: inheritedPath,
                },
                vscode.ConfigurationTarget.Workspace,
            );

            for (const [key, macro] of [
                ['Path', '${env:PATH}'],
                ['PATH', '${env:PATH}'],
                ['path', '${config:terminal.integrated.env.windows.ALS_TASK_PATH}'],
            ]) {
                const rawPath = macro + ';' + toolDir;
                const reportFile = path.join(root, key + '.json');
                const definitions = [
                    {
                        type: TASK_TYPE_ADA,
                        label: 'Inherited PATH macro',
                        command: 'gprbuild',
                        args: ['--version'],
                        options: { env: { [key]: rawPath } },
                    },
                    {
                        type: TASK_TYPE_ADA,
                        label: 'Executable in a PATH directory with spaces',
                        command: probe,
                        args: [
                            '-e',
                            "require('fs').writeFileSync(process.argv[1], JSON.stringify(process.env.PATH))",
                            reportFile,
                        ],
                        options: { env: { [key]: rawPath } },
                    },
                ];
                await config.update(
                    'tasks.tasks',
                    [...(previousTasks ?? []), ...definitions],
                    vscode.ConfigurationTarget.Workspace,
                );

                if (process.platform !== 'win32') {
                    const task = new vscode.Task(
                        definitions[0],
                        vscode.TaskScope.Workspace,
                        definitions[0].label,
                        'Workspace',
                    );
                    // Model VS Code's later merge, followed by its selection of
                    // the first case-insensitive PATH key for executable lookup.
                    const env = { ...getProcessTaskEnvironment(task, 'win32'), [key]: rawPath };
                    assert.strictEqual(
                        Object.entries(env).find(([name]) => name.toLowerCase() === 'path')?.[1],
                        expectedPath,
                    );
                    continue;
                }

                // fetchTasks applies the built-in options.env customization.
                // Exercise both the inherited list and the appended directory.
                const tasks = await vscode.tasks.fetchTasks({ type: TASK_TYPE_ADA });
                for (const definition of definitions) {
                    const task = tasks.find((candidate) => candidate.name === definition.label);
                    assert(task?.execution instanceof vscode.ProcessExecution);
                    assert.strictEqual(await runTaskAndGetResult(task), 0);
                    assert.strictEqual(
                        Object.entries(task.execution.options?.env ?? {}).find(
                            ([name]) => name.toLowerCase() === 'path',
                        )?.[1],
                        expectedPath,
                    );
                }
                assert.strictEqual(JSON.parse(readFileSync(reportFile, 'utf8')), expectedPath);
            }
        } finally {
            await config.update('tasks.tasks', previousTasks, vscode.ConfigurationTarget.Workspace);
            await config.update(terminalSetting, previousEnv, vscode.ConfigurationTarget.Workspace);
            rmSync(root, { recursive: true, force: true, maxRetries: 3, retryDelay: 100 });
        }
    });

    test('current regions and subprograms', async () => {
        assert(vscode.workspace.workspaceFolders);
        const testAdbUri = vscode.Uri.joinPath(
            vscode.workspace.workspaceFolders[0].uri,
            'src',
            'test.adb',
        );

        /**
         * Position the cursor within the nested P3 subprogram
         */
        await vscode.window.showTextDocument(testAdbUri, {
            selection: new vscode.Range(17, 13, 17, 13),
        });
        assert.deepEqual(
            (await getEnclosingSymbol(vscode.window.activeTextEditor, [vscode.SymbolKind.Function]))
                ?.range,
            // The expected range is that of the inner-most subprogram P3
            new vscode.Range(13, 9, 18, 16),
        );
        assert.equal(getSelectedRegion(vscode.window.activeTextEditor), '18:18');

        /**
         * Select a multi-line range
         */
        await vscode.window.showTextDocument(testAdbUri, {
            selection: new vscode.Range(15, 13, 17, 13),
        });
        assert.equal(getSelectedRegion(vscode.window.activeTextEditor), '16:18');
    });

    /**
     * Task discovery evaluates --limit-subp before gnatprove is run, including
     * in environments without SPARK tooling. Symbol lookup may return undefined
     * or an empty array.
     * Check that both results mean no enclosing symbol and that task resolution
     * uses the existing file/line-number fallback instead.
     */
    for (const symbols of [undefined, []]) {
        test(`SPARK tasks without document symbols (${JSON.stringify(symbols)})`, async () => {
            assert(vscode.workspace.workspaceFolders);
            const uri = vscode.Uri.joinPath(
                vscode.workspace.workspaceFolders[0].uri,
                'src',
                'test.adb',
            );
            const editor = await vscode.window.showTextDocument(uri);
            const originalExecuteCommand = vscode.commands.executeCommand;

            // Simulate missing symbols while letting the other task argument
            // commands execute normally, so the test covers task resolution.
            vscode.commands.executeCommand = <T>(command: string, ...args: unknown[]) => {
                if (command === 'vscode.executeDocumentSymbolProvider') {
                    return Promise.resolve(symbols as T);
                }
                return originalExecuteCommand<T>(command, ...args);
            };

            try {
                // Missing symbols must be treated as no enclosing subprogram.
                assert.strictEqual(
                    await getEnclosingSymbol(editor, [vscode.SymbolKind.Function]),
                    null,
                );
                const tasks = await createSparkTaskProvider().provideTasks();
                for (const name of ['Prove subprogram', 'Examine subprogram']) {
                    const task = tasks.find((t) => t.name === name);

                    // Both tasks must remain available as process invocations.
                    assert(task, `${name} should still be offered without document symbols`);
                    assert(task.execution instanceof vscode.ProcessExecution);

                    // Without a subprogram's start line, defer to VS Code's
                    // current file and cursor line when the task runs.
                    assert(
                        task.execution.args.includes('--limit-subp=${fileBasename}:${lineNumber}'),
                    );
                }
            } finally {
                vscode.commands.executeCommand = originalExecuteCommand;
            }
        });
    }

    /**
     * Verify that {@link findTaskByName} returns the predefined task that
     * has been customized in the workspaces's 'tasks.json' file if any, and
     * not the default predefined task from the extension's TaskProvider.
     */
    test('Customized predefined task command line', async function () {
        const initialTasks: vscode.TaskDefinition[] =
            vscode.workspace.getConfiguration('tasks').get('tasks') ?? [];

        try {
            // Customize the 'ada: Build current project' task
            const tasks: vscode.TaskDefinition[] = initialTasks.concat();
            const def: SimpleTaskDef = {
                type: 'ada',
                command: 'gprbuild',
                problemMatcher: ['$ada'],
                args: [
                    '${command:ada.gprProjectArgs}',
                    '--no-object-check',
                    '-cargs:ada',
                    '-gnatef',
                ],
                label: 'ada: Build current project',
            };
            tasks.push(def);
            await vscode.workspace.getConfiguration().update('tasks.tasks', tasks);

            //  Fetch the available tasks to find the one we have customized: make
            //  sure its source is 'workspace', since it has been manually customized.

            const prov = createAdaTaskProvider();
            const adaTasks = await vscode.tasks.fetchTasks({ type: TASK_TYPE_ADA });
            const buildTask = await findTaskByName('ada: Build current project', adaTasks);
            const resolved = await prov.resolveTask(buildTask);
            assert(resolved);
            assert(resolved.execution);
            assert(
                isFromWorkspace(resolved),
                'Build task does not come from workspace. Source is: ' + resolved.source,
            );

            const exec = buildTask.execution as vscode.ProcessExecution;
            const actualCmd = getCmdLine(exec);

            // The '--no-object-check' switch has been added to the 'ada: Build current project'
            // predefined task in the workspace's tasks.json file: check that it's indeed present
            // in the returned task's command line.
            const expectedCmd = `gprbuild -P ${projectPath} --no-object-check -cargs:ada -gnatef`;

            assert.strictEqual(actualCmd, expectedCmd);
        } finally {
            // Reset the 'tasks.tasks' setting. If the previous value was
            // empty, update to 'undefined' so that the setting gets removed.
            await vscode.workspace
                .getConfiguration()
                .update('tasks.tasks', initialTasks ?? undefined);
        }
    });

    test('Obsolete task definition causes error', async function () {
        const obsoleteTaskDef: vscode.TaskDefinition = {
            type: 'ada',
            configuration: {},
        };
        const obsoleteTask = new vscode.Task(
            obsoleteTaskDef,
            vscode.TaskScope.Workspace,
            'Obsolete Task',
            'Workspace',
        );

        const prov = createAdaTaskProvider();

        /**
         * Assert that an Error is thrown with the word 'obsolete' in the message.
         */
        await assert.rejects(prov.resolveTask(obsoleteTask), /obsolete/);
    });

    test('Invalid task defs', async function () {
        const invalidTaskDefs: SimpleTaskDef[] = [
            {
                type: 'ada',
            },
            {
                type: 'ada',
                args: [],
            },
            {
                type: 'ada',
                command: 'cmd',
                compound: [],
            },
            {
                type: 'ada',
                args: [],
                compound: [],
            },
            {
                type: 'ada',
                command: 'cmd',
                args: [],
                compound: [],
            },
        ];

        const prov = createAdaTaskProvider();
        for (const t of invalidTaskDefs) {
            const invalidTask = new vscode.Task(
                t,
                vscode.TaskScope.Workspace,
                'Invalid Task',
                'Workspace',
            );

            /**
             * Assert that an Error is thrown
             */
            await assert.rejects(prov.resolveTask(invalidTask));
        }
    });
});

suite('Task diagnostics', function () {
    const isWindows = process.platform === 'win32';
    type TestDiagnostic = { severity: number; message: string };
    function problem(s: number, msg: string): TestDiagnostic {
        return { severity: s, message: msg };
    }
    let projectDiagnosticsEnabled: boolean | undefined = undefined;
    this.beforeAll(async function () {
        await activate();
        const projectDiagnosticsCfg = vscode.workspace
            .getConfiguration('ada')
            .get<boolean | null>('projectDiagnostics');
        projectDiagnosticsEnabled = projectDiagnosticsCfg != false;
        assert.notEqual(
            projectDiagnosticsEnabled,
            undefined,
            'Should have successfully queried projectDiagnostics setting',
        );
    });

    /**
     * Helper function to test problem matchers with compiler messages
     */
    async function testProblemMatchersWithCompilerMessages(
        fileName: string,
        expectedDiagnostics: TestDiagnostic[],
    ) {
        const prov = createAdaTaskProvider();

        /**
         * Run a task that dumps some compiler messages contained in the specified file.
         */
        const messagesPath = path.join('main_with_problem', fileName);
        const def: SimpleTaskDef = {
            type: 'ada',
            // Run 'type' on Windows to dump the file contents, and '
            // cat' on Linux/macOS
            command: isWindows ? 'cmd.exe' : 'cat',
            args: isWindows ? ['/d', '/c', 'type', messagesPath] : [messagesPath],
        };
        const task = new vscode.Task(
            def,
            vscode.TaskScope.Workspace,
            'Fake Compile Main With Error',
            'ada',
        );
        task.problemMatchers = DEFAULT_PROBLEM_MATCHERS;
        const resolved = await prov.resolveTask(task);
        assert(resolved);
        assert(resolved.execution);

        assert.strictEqual(await runTaskAndGetResult(resolved), 0);

        if (isWindows && projectDiagnosticsEnabled) {
            /**
             * On windows, project diagnostics need to be included
             */
            const projectLoadWarning = problem(
                1,
                'The project file was loaded but contains warnings.',
            );
            expectedDiagnostics.push(projectLoadWarning);
        }
        /**
         * Wait for the problemMatchers
         */
        const expectedMessages: string[] = expectedDiagnostics.map((d) => d.message);

        let alsDiagnostics: vscode.Diagnostic[] = [];

        /**
         * This helper gets all Ada diagnostics and filters down to those matching
         * the text of expectedMessages.
         * On Windows, a partial match is applied due to truncation.
         */
        await assert.doesNotReject(async () => {
            alsDiagnostics = await waitForExpectedDiagnostics(expectedMessages);
        });

        /**
         * Check that we have the expected number of diagnostics, with the
         * expected severities.
         * On Linux, we check for the messages content too, but not on Windows
         * because the messages get sometimes truncated for an unknown reason.
         */
        if (isWindows) {
            alsDiagnostics.forEach((problem, idx) => {
                const matched = expectedDiagnostics.find((diagnostic) =>
                    diagnostic.message.includes(problem.message),
                );
                assert(matched, `No diagnostic found matching "${problem.message}"!`);
                assert.deepEqual(
                    problem.severity,
                    matched.severity,
                    `Problem [${idx}] should have severity ${problem.severity}, not ${matched.severity}`,
                );
            });
        } else {
            alsDiagnostics.forEach((d, idx) => {
                assert.deepEqual(
                    d.message,
                    expectedMessages[idx],
                    `Message mismatch. \nExpected: "${d.message}"\nActual: "${expectedMessages[idx]}"`,
                );
                assert.deepEqual(
                    d.severity,
                    expectedDiagnostics[idx].severity,
                    `Severity mismatch: expected ${d.severity}, got ${expectedDiagnostics[idx].severity}.`,
                );
            });
        }
    }

    test('problemMatchers severities', async () => {
        const expectedDiagnostics: TestDiagnostic[] = [
            problem(1, 'procedure "Hello" is not referenced [-gnatwu]'),
            problem(1, 'bad casing of "Hello" declared at line 4 [-gnatyr]'),
            problem(1, 'bad casing of "Hello" declared at line 4 [-gnatyr]'),
            problem(1, 'incorrect layout [-gnatyl]'),
            problem(1, '"begin" in wrong column, should be in column 1 [-gnatyl]'),
            problem(1, 'bad indentation [-gnaty0]'),
            problem(
                1,
                'possibly useless assignment to "X", value might not be referenced [-gnatwm]',
            ),
            problem(1, '"X" may be referenced before it has a value [enabled by default]'),
            problem(1, 'this is a low warning'),
            problem(0, 'missing ";"'),
            problem(0, 'this message has no severity level'),
            problem(2, 'this is an extra message'),
            problem(2, 'hello world (trying: to confuse the regexp here)'),
        ];
        await testProblemMatchersWithCompilerMessages('compiler_messages.txt', expectedDiagnostics);
    });

    test('problemMatchers severities (warnings only)', async () => {
        const expectedDiagnostics = [
            problem(1, 'no entities of "Ada.Strings.Fixed" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Fixed" has no effect [-gnatwu]'),
            problem(1, 'no entities of "GNAT.Strings" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Strings" has no effect [-gnatwu]'),
            problem(1, 'no entities of "GNATCOLL.Utils" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Utils" has no effect [-gnatwu]'),
            problem(1, 'no entities of "GPS.Intl" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Intl" has no effect [-gnatwu]'),
            problem(1, 'no entities of "GPS.Kernel.Task_Manager" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Task_Manager" has no effect [-gnatwu]'),
            problem(1, 'no entities of "Commands" are referenced [-gnatwu]'),
            problem(1, 'use clause for package "Commands" has no effect [-gnatwu]'),
            problem(1, 'use clause for package "GUI_Utils" has no effect [-gnatwu]'),
            problem(1, 'no entities of "Language_Handlers" are referenced [-gnatwu]'),
            problem(1, `use clause for package "Language_Handlers" has no effect [-gnatwu]`),
            problem(1, `no entities of "String_Utils" are referenced [-gnatwu]`),
            problem(1, 'use clause for package "String_Utils" has no effect [-gnatwu]'),
            problem(1, 'use clause for package "Known" has no effect [-gnatwu]'),
            problem(1, 'function "Get_Or_Create_Manager" is not referenced [-gnatwu]'),
        ];
        await testProblemMatchersWithCompilerMessages(
            'compiler_messages_warnings_only.txt',
            expectedDiagnostics,
        );
    });

    test('problemMatchers severities (errors only)', async () => {
        /**
         * When multiple messages are produced for the same SLOC, only
         * one is captured by the problem matcher. The choice of which one
         * is captured is different on Windows and on Linux, hence using
         * different expected sets of messages here.
         */
        const expectedDiagnostics = isWindows
            ? [
                  problem(0, '"New_Var_Edit" is undefined (more references follow)'),
                  problem(0, 'unmatched actual "Title" in call'),
                  problem(0, '"Update_Variable" is undefined (more references follow)'),
                  problem(
                      0,
                      'missing argument for parameter "Flags" in call to "Gtk_New" declared at gtk-message_dialog.ads:124',
                  ),
                  problem(
                      0,
                      'missing argument for parameter "Buttons" in call to "Gtk_New" declared at gtk-message_dialog.ads:124',
                  ),
                  problem(
                      0,
                      `expected an access type with designated type "Gtk_Widget_Record'Class" defined at gtk-widget.ads:350`,
                  ),
                  problem(0, 'found type "Action_Filter" defined at gps-kernel.ads:458'),
              ]
            : [
                  problem(0, '"New_Var_Edit" is undefined (more references follow)'),
                  problem(0, 'no candidate interpretations match the actuals:'),
                  problem(0, 'unmatched actual "Title" in call'),
                  problem(0, '"Update_Variable" is undefined (more references follow)'),
                  problem(0, 'no candidate interpretations match the actuals:'),
                  problem(0, 'found type "Kernel_Handle" defined at gps-kernel.ads:92'),

                  problem(0, 'expected type "Standard.Boolean"'),
              ];
        await testProblemMatchersWithCompilerMessages(
            'compiler_messages_errors_only.txt',
            expectedDiagnostics,
        );
    });
    test('problemMatchers severities (fallback)', async () => {
        const expectedDiagnostics = [
            problem(0, 'procedure "Hello" is not referenced [-gnatwu]'),
            problem(0, 'bad casing of "Hello" declared at line 4 [-gnatyr]'),
            problem(0, 'bad casing of "Hello" declared at line 4 [-gnatyr]'),
            problem(0, 'incorrect layout [-gnatyl]'),
            problem(0, '"begin" in wrong column, should be in column 1 [-gnatyl]'),
            problem(0, 'bad indentation [-gnaty0]'),
            problem(
                0,
                'possibly useless assignment to "X", value might not be referenced [-gnatwm]',
            ),
            problem(0, '"X" may be referenced before it has a value [enabled by default]'),
            problem(0, 'missing ";"'),
            problem(0, 'this is an extra message'),
            problem(0, 'hello world (trying: to confuse the regexp here)'),
            problem(0, 'this is a low warning'),
        ];
        await testProblemMatchersWithCompilerMessages(
            'compiler_messages_fallback.txt',
            expectedDiagnostics,
        );
    });
});

suite('Task Execution', function () {
    /**
     * Use longer timeout to accomodate for tool invocations
     */
    this.timeout('30s');

    const testedTaskLabels = new Set<string>();

    const allProvidedTasks: vscode.Task[] = [];

    this.beforeAll(async () => {
        await activate();
        allProvidedTasks.push(...(await createAdaTaskProvider().provideTasks()).filter(isCoreTask));
    });

    this.beforeEach(async function () {
        await closeAllEditors();
    });

    declTaskTest('ada: Build current project');
    declTaskTest('ada: Run main - src/main1.adb');
    declTaskTest('ada: Run main - src/test.adb');
    declTaskTest('ada: Check current file', openSrcFile);
    declTaskTest('ada: Compile current file', openSrcFile);
    declTaskTest('ada: Clean current project');
    declTaskTest('ada: Build main - src/main1.adb');
    declTaskTest('ada: Build main - src/test.adb');
    declTaskTest('ada: Build and run main - src/main1.adb');
    declTaskTest('ada: Build and run main - src/test.adb');
    declTaskTest('ada: Generate documentation from the project');

    /**
     * Check that the 'buildAndRunMain' task works fine with projects that
     * produce the executable at the root of the workspace. In that case it is
     * necessary to preserve the executable's relative path rather than look
     * up its name on PATH.
     */
    test('Build and run main task when exec at workspace root', async () => {
        // Load a custom project that does not define any object dir by
        // changing the 'ada.projectFile' setting.
        const initialProjectFile = vscode.workspace.getConfiguration().get('ada.projectFile');
        try {
            await vscode.workspace
                .getConfiguration()
                .update('ada.projectFile', 'prj_exec_at_root' + path.sep + 'prj_exec_at_root.gpr');

            /**
             * Wait a bit until the ALS loads the new project
             */
            await new Promise((resolve) => setTimeout(resolve, 1000));

            /**
             * Check that the task command starts with ./
             */
            const runTask = (await vscode.tasks.fetchTasks({ type: 'ada' })).find((t) =>
                t.name.includes('Run main'),
            );
            assert(runTask?.execution instanceof vscode.ProcessExecution);
            const cmdLine = getCmdLine(runTask.execution);
            assert(
                cmdLine.startsWith('.' + path.sep),
                `Task command doesn't start with './': ${cmdLine}`,
            );

            /**
             * Check that the build and run task work.
             */
            await testTask('Build main - src/main1.adb', testedTaskLabels, allProvidedTasks);
            await testTask('Run main - src/main1.adb', testedTaskLabels, allProvidedTasks);
            await testTask(
                'Build and run main - src/main1.adb',
                testedTaskLabels,
                allProvidedTasks,
            );
        } finally {
            // Reset the 'ada.projectFile' setting. If the previous value was
            // empty, update to 'undefined' so that the setting gets removed.
            // That's because the default value of that setting is the empty
            // string.
            await vscode.workspace
                .getConfiguration()
                .update(
                    'ada.projectFile',
                    initialProjectFile === null ? undefined : initialProjectFile,
                );
        }
    });

    /**
     * Test that buildAndRunMain fails when configured with non-existing tasks
     */
    test('Compound task failure', async () => {
        const prov = createAdaTaskProvider();
        let def: SimpleTaskDef = {
            type: 'ada',
            compound: ['non existing task'],
        };
        let task = new vscode.Task(def, vscode.TaskScope.Workspace, 'Task 1', 'ada');
        let resolved = await prov.resolveTask(task);
        assert(resolved);
        /**
         * The expected code when errors occur before the invocation of the
         * build and run tasks is 2.
         */
        assert.equal(await runTaskAndGetResult(resolved), 2);
        testedTaskLabels.add(task.name);

        def = {
            type: 'ada',
            compound: [
                'ada: Build current project', // Existing build task
                'non existing task',
            ],
        };
        task = new vscode.Task(def, vscode.TaskScope.Workspace, 'Task 2', 'ada');
        resolved = await prov.resolveTask(task);
        assert(resolved);
        assert.equal(await runTaskAndGetResult(resolved), 2);
    });

    test('Missing executable does not hang process tasks', async () => {
        const root = mkdtempSync(path.join(tmpdir(), 'als missing executable '));
        try {
            const prov = createAdaTaskProvider();
            const task = await prov.resolveTask(
                new vscode.Task(
                    { type: TASK_TYPE_ADA, command: path.join(root, 'missing' + exe), args: [] },
                    vscode.TaskScope.Workspace,
                    'Missing executable',
                    TASK_TYPE_ADA,
                ),
            );
            assert(task?.execution instanceof vscode.ProcessExecution);
            assert.notStrictEqual(await runTaskAndGetResult(task).catch(() => 1), 0);
            assert.notStrictEqual(await runTaskSequence([task]).catch(() => 1), 0);
        } finally {
            rmSync(root, { recursive: true, force: true });
        }
    });

    test('Task command variables may take longer than the process startup timeout', async () => {
        const command = vscode.commands.registerCommand('alsTest.slowTaskArgument', async () => {
            await new Promise((resolve) => setTimeout(resolve, 6000));
            return '--version';
        });
        const task = new vscode.Task(
            { type: TASK_TYPE_ADA },
            vscode.TaskScope.Workspace,
            'Task with a slow command variable',
            TASK_TYPE_ADA,
            new vscode.ProcessExecution(nodeExecutable, ['${command:alsTest.slowTaskArgument}'], {
                env: { ELECTRON_RUN_AS_NODE: '1' },
            }),
        );
        try {
            assert.strictEqual(await runTaskAndGetResult(task), 0);
        } finally {
            command.dispose();
        }
    });

    for (const delayedHandle of [false, true]) {
        test(`Task startup timeout terminates a ${delayedHandle ? 'late' : 'pending'} execution`, async () => {
            const task = new vscode.Task(
                { type: TASK_TYPE_ADA },
                vscode.TaskScope.Workspace,
                'Delayed process startup',
                TASK_TYPE_ADA,
                new vscode.ProcessExecution('delayed-process'),
            );
            let terminations = 0;
            const execution: vscode.TaskExecution = {
                task,
                terminate: () => {
                    terminations++;
                },
            };
            let resolveExecution!: (execution: vscode.TaskExecution) => void;
            const pendingExecution = new Promise<vscode.TaskExecution>((resolve) => {
                resolveExecution = resolve;
            });
            const executeTask = vscode.tasks.executeTask;
            const onDidStartTask = vscode.tasks.onDidStartTask;
            const taskStarted = new vscode.EventEmitter<vscode.TaskStartEvent>();
            Object.assign(vscode.tasks, { onDidStartTask: taskStarted.event });
            vscode.tasks.executeTask = (requestedTask) => {
                if (requestedTask !== task) return executeTask(requestedTask);
                taskStarted.fire({ execution });
                return delayedHandle ? pendingExecution : Promise.resolve(execution);
            };
            try {
                await assert.rejects(runTaskAndGetResult(task), /did not start in time/);
                if (delayedHandle) {
                    assert.strictEqual(terminations, 0);
                    resolveExecution(execution);
                    // Let the continuation of executeTask receive the late handle.
                    await Promise.resolve();
                    await Promise.resolve();
                }
                assert.strictEqual(terminations, 1);
            } finally {
                resolveExecution(execution);
                vscode.tasks.executeTask = executeTask;
                Object.assign(vscode.tasks, { onDidStartTask });
                taskStarted.dispose();
            }
        });
    }

    test('Scenario variables in process build task', async () => {
        const root = mkdtempSync(path.join(tmpdir(), 'als scenario variables '));
        const projectFile = path.join(root, 'show_ip.gpr');
        const config = vscode.workspace.getConfiguration('ada');
        const terminalConfig = vscode.workspace.getConfiguration();
        const previousEnv = terminalConfig.inspect(TERMINAL_ENV_SETTING_NAME)?.workspaceValue;
        const previousVariables = config.inspect('scenarioVariables')?.workspaceValue;
        const scenarioCommand = vscode.commands.registerCommand(
            'ada.testScenarioArgs',
            gprScenarioArgs,
        );

        try {
            mkdirSync(path.join(root, 'src'));
            writeFileSync(
                path.join(root, 'src', 'main.adb'),
                'procedure Main is begin null; end Main;\n',
            );
            writeFileSync(
                projectFile,
                `project Show_IP is
   Target_IP := external ("TARGET_IP", "127.0.0.1");
   for Source_Dirs use ("src");
   for Object_Dir use "obj/" & Target_IP;
   for Main use ("main.adb");
end Show_IP;
`,
            );
            await config.update(
                'scenarioVariables',
                { TARGET_IP: '192.168.0.10' },
                vscode.ConfigurationTarget.Workspace,
            );

            const prov = createAdaTaskProvider();
            const task = await prov.resolveTask(
                new vscode.Task(
                    {
                        type: TASK_TYPE_ADA,
                        command: 'gprbuild',
                        args: [
                            '-p',
                            '-P',
                            projectFile,
                            '${command:ada.testScenarioArgs}',
                            '-cargs:ada',
                            '-gnatef',
                        ],
                    },
                    vscode.TaskScope.Workspace,
                    'Build project with dotted scenario variable',
                    TASK_TYPE_ADA,
                ),
            );
            assert(task?.execution instanceof vscode.ProcessExecution);
            assert.deepStrictEqual(task.execution.args, [
                '-p',
                '-P',
                projectFile,
                '-XTARGET_IP=192.168.0.10',
                '-cargs:ada',
                '-gnatef',
            ]);
            assert.strictEqual(await runTaskAndGetResult(task), 0);

            const objectDir = path.join(root, 'obj', '192.168.0.10');
            const executable = path.join(objectDir, 'main' + exe);
            assert(existsSync(path.join(objectDir, 'main.ali')));
            assert(existsSync(executable));
            assert(!existsSync(path.join(root, 'obj', '192')));

            const runTask = await prov.resolveTask(
                new vscode.Task(
                    { type: TASK_TYPE_ADA, command: executable, args: [] },
                    vscode.TaskScope.Workspace,
                    'Run executable with spaces in its path',
                    TASK_TYPE_ADA,
                ),
            );
            assert(runTask?.execution instanceof vscode.ProcessExecution);
            assert.strictEqual(await runTaskAndGetResult(runTask), 0);

            // Also find the executable by name through a PATH setting containing
            // spaces and an inherited list of directories.
            await terminalConfig.update(
                TERMINAL_ENV_SETTING_NAME,
                {
                    ...(terminalConfig.get(TERMINAL_ENV_SETTING_NAME) ?? {}),
                    PATH: objectDir + path.delimiter + '${env:PATH}',
                },
                vscode.ConfigurationTarget.Workspace,
            );
            const pathTask = await prov.resolveTask(
                new vscode.Task(
                    { type: TASK_TYPE_ADA, command: 'main' + exe, args: [] },
                    vscode.TaskScope.Workspace,
                    'Find executable through terminal PATH',
                    TASK_TYPE_ADA,
                ),
            );
            assert(pathTask);
            assert.strictEqual(await runTaskAndGetResult(pathTask), 0);
        } finally {
            scenarioCommand.dispose();
            await config.update(
                'scenarioVariables',
                previousVariables,
                vscode.ConfigurationTarget.Workspace,
            );
            await terminalConfig.update(
                TERMINAL_ENV_SETTING_NAME,
                previousEnv,
                vscode.ConfigurationTarget.Workspace,
            );
            rmSync(root, { recursive: true, force: true, maxRetries: 3, retryDelay: 100 });
        }
    });

    test('All tasks tested', function () {
        const allTaskNames = allProvidedTasks.map(getConventionalTaskLabel);

        const untested = allTaskNames.filter((v) => !testedTaskLabels.has(v));

        if (untested.length > 0) {
            assert.fail(`${untested.length} tasks were not tested:\n${untested.join('\n')}`);
        }
    });

    /**
     *
     * This function makes it easier to declare tests that execute a given task. It
     * has to be defined in the same module as the testsuite in order for the
     * testing GUI to detect the tests in VS Code.
     */
    function declTaskTest(taskName: string, prolog?: () => void | Promise<void>): Mocha.Test {
        return test(taskName, async function () {
            if (prolog) {
                await prolog();
            }

            /**
             * If there was a prolog, don't use the static task list computed at
             * the beginning. Tasks are sensitive to the current cursor location
             * so we recompute available tasks instead of using the static task
             * list.
             */
            await testTask(taskName, testedTaskLabels, prolog ? undefined : allProvidedTasks);
        });
    }
});

async function openSrcFile() {
    assert(vscode.workspace.workspaceFolders);
    const testAdbUri = vscode.Uri.joinPath(
        vscode.workspace.workspaceFolders[0].uri,
        'src',
        'test.adb',
    );

    await vscode.window.showTextDocument(testAdbUri);
}
