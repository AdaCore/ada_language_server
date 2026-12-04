import assert from 'assert';
import { X2jOptions, XMLParser } from 'fast-xml-parser';
import * as fs from 'fs';
import { cpus } from 'os';
import * as path from 'path';
import * as vscode from 'vscode';
import { CancellationToken } from 'vscode-languageclient';
import { logger } from './extension';
import {
    getMatchingPrefixes,
    parallelize,
    showErrorMessageWithOpenLogButton,
    staggerProgress,
    toPosix,
} from './helpers';

/**
 * Parsing GNATcoverage XML reports.
 *
 * GNATcoverage generates an XSD schema along with its XML reports, however the
 * library 'fast-xml-parser' that we are using doesn't support a schema based
 * import. It parses an XML file into JS object with no assumptions on the
 * types of XML attributes and child objects.
 *
 * For example, when the parser encounters a tag `<a>`, it creates a field `a`
 * in the parent object whose value is a JS object. Later if another `<a>` is
 * encountered, the value is replaced with a list. Also, all attributes are
 * parsed as strings by default since the parser doesn't have any knowledge of
 * the schema.
 *
 * To address that, the parser is configured with a function `isArray`
 * where we can give the XML paths that should always be parsed as lists, even
 * when one tag is encountered. However if no tags are encountered, the parser
 * simply doesn't create the corresponding property in the result object, and
 * accessing the property yields `undefined`. For this reason all array
 * properties are typed as optional.
 *
 * Similarly, the parser is configured with a function
 * `attributeValueProcessor` allowing to convert attributes to more specific
 * types based on the attribute name (e.g. numbers).
 *
 * Below we define a set of types that represent a parsed GNATcoverage report,
 * but bare in mind that the parsed XML object is not checked for validity
 * against the declared types, it is simply cast without a check. So there can
 * be divergence between the declared types and the underlying objects, e.g. if
 * GNATcoverage generates an XML that violates the schema, or if a developer
 * makes a mistake in the type declaration.
 */

/**
 * TypeScript types to represent data from GNATcoverage XML reports
 */
export type document_type = {
    coverage_report: coverage_report_type;
};
type coverage_report_type = {
    coverage_info?: coverage_info_type;
    coverage_summary?: coverage_summary_type;
    sources?: sources_type;
    '@_coverage_level': coverage_level_type;
};
type coverage_info_type = {
    traces: traces_type;
};
type traces_type = {
    trace?: trace_type[];
};
type trace_type = {
    '@_filename': string;
    '@_kind': trace_kind_type;
    '@_program': string;
    '@_date': string;
    '@_tag'?: string;
};
type trace_kind_type = 'binary' | 'source';
type coverage_summary_type = {
    metric?: metric_type[];
    obligation_stats?: obligation_stats_type[];
    file?: file_type[];
};
type file_type = {
    metric?: metric_type[];
    obligation_stats?: obligation_stats_type[];
    '@_name'?: string;
};
type coverage_level_type =
    | 'branch'
    | 'insn'
    | 'stmt'
    | 'stmt+decision'
    | 'stmt+mcdc'
    | 'stmt+uc_mcdc';

type sources_type = {
    source?: source_type[];
    'xi:include'?: xi_include_type[];
};

type xi_include_type = {
    '@_parse': string;
    '@_href': string;
};

export type source_type = {
    '@_file': string;
    '@_coverage_level': coverage_level_type;
    scope_metric?: scope_metric_type[];
    src_mapping?: src_mapping_type[];
};
type scope_metric_type = {
    metric?: metric_type[];
    obligation_stats?: obligation_stats_type[];
    scope_metric?: scope_metric_type[];
    '@_scope_name': string;
    '@_scope_line': number;
};
type metric_type = {
    '@_kind': metric_kind_type;

    '@_count': number;
    '@_ratio': number;
};
type metric_kind_type =
    | 'total_obligations_of_relevance'
    | 'total_lines_of_relevance'
    | 'fully_covered'
    | 'partially_covered'
    | 'not_covered'
    | 'undetermined_coverage'
    | 'disabled_coverage'
    | 'exempted_no_violation'
    | 'exempted_undetermined_coverage'
    | 'exempted';
type obligation_stats_type = {
    metric?: metric_type[];
    '@_kind': string;
};
export type src_mapping_type = {
    src: src_type;
    statement?: statement_type[];
    decision?: decision_type[];
    message?: message_type[];
    '@_coverage': coverage_type;
};
type src_type = {
    line?: line_type[];
};
export type line_type = {
    '@_num': number;
    '@_src': string;
    '@_column_begin': number;
    '@_column_end': number;
};
type statement_type = {
    src?: src_type;
    '@_coverage': coverage_type;
    '@_id': number;
    '@_text': string;
};

/**
 *
 *   .   |  No coverage obligation is attached to the line
 *
 *   -   |  Coverage obligations attached to the line, none satisfied
 *   !   |  Coverage obligations attached to the line, some satisfied
 *   ?   |  Coverage obligations attached to the line, undetermined coverage state
 *       |  (in the absence of other violations)
 *   +   |  Coverage obligations attached to the line, all satisfied
 *
 *   #   |  Zero violations in exempted region
 *   *   |  One violation in exempted region
 *   \@  |  Also related to exemptions, unclear semantics
 *
 *   0   |  not coverable code, only relevant in binary traces mode (no
 *       |  instrumentation) which is unsupported in VS Code
 *
 *   v, \>  |  symbols for object level coverage which is not supported in VS
 *          |  Code. We only support source level coverage.
 * See
 * https://docs.adacore.com/gnatcoverage-docs/html/gnatcov/cov_source.html#annotated-sources-text-xcov
 * and
 * https://docs.adacore.com/gnatcoverage-docs/html/gnatcov/exemptions.html#reporting-about-coverage-exemptions
 * for more information.
 */
export const coverage_type_values = [
    '.',
    '+',
    '-',
    '!',
    '?',
    '#',
    '@',
    '*',
    '0',
    'v',
    '>',
] as const;
export type coverage_type = (typeof coverage_type_values)[number];

type decision_type = {
    src?: src_type;
    condition?: condition_type[];
    '@_coverage': coverage_type;
    '@_id': number;
    '@_text': string;
};
type condition_type = {
    src?: src_type;
    '@_coverage': coverage_type;
    '@_id': number;
    '@_text': string;
};
type message_type = {
    '@_kind': message_kind_type;
    '@_address': string;
    '@_SCO': string;
    '@_message': string;
};
type message_kind_type =
    | 'notice'
    | 'warning'
    | 'error'
    | 'violation'
    | 'undetermined_cov'
    | 'exclusion';

/**
 * Process attribute values to convert certain attributes to number values.
 *
 * @param name - attribute name
 * @param value - unprocessed value
 * @returns processed value
 */
function attributeValueProcessor(name: string, value: string): unknown {
    return ['scope_line', 'count', 'ratio', 'num', 'column_begin', 'column_end', 'id'].includes(
        name,
    )
        ? Number.parseInt(value)
        : value;
}

/**
 * This constant lists the XML paths that should always be parsed as a list.
 *
 * (otherwise the XML parser parses a simple object if there is only one in the
 * XML file, and then updates to a list if another object is encountered. We
 * want to avoid this ambivalence so we ask the parser to always create lists
 * for these XML paths.)
 */
const INDEX_XML_ARRAY_PATHS = [
    'document.coverage_report.sources.source',
    'document.coverage_report.sources.xi:include',
    'document.coverage_report.coverage_summary.metric',
    'document.coverage_report.coverage_summary.obligation_stats',
    'document.coverage_report.coverage_summary.obligation_stats.metric',
    'document.coverage_report.coverage_summary.file',
    'document.coverage_report.coverage_summary.file.metric',
    'document.coverage_report.coverage_summary.file.obligation_stats',
    'document.coverage_report.coverage_summary.file.obligation_stats.metric',
];
/**
 *
 * @param path - path to GNATcoverage index.xml report
 * @returns parsed report
 */
export function parseGnatcovIndexXml(path: string): document_type {
    const fileContentAsBuffer = fs.readFileSync(path);

    const options: Partial<X2jOptions> = {
        // By default the parser ignores attributes, so we set this option
        // to obtain attributes.
        ignoreAttributes: false,
        // This prefix is used in the JS objects resulting from the parsing
        // to differentiate attributes from child nodes.
        attributeNamePrefix: '@_',
        isArray: (_, jPath) => {
            return typeof jPath === 'string' && INDEX_XML_ARRAY_PATHS.indexOf(jPath) !== -1;
        },
        trimValues: false,
        attributeValueProcessor: attributeValueProcessor,
    };
    const parser = new XMLParser(options);
    // eslint-disable-next-line @typescript-eslint/no-unsafe-assignment
    const parseResult = parser.parse(fileContentAsBuffer);
    if ('document' in parseResult) {
        // eslint-disable-next-line @typescript-eslint/no-unsafe-member-access
        return parseResult.document as document_type;
    } else {
        throw Error(`Could not parse GNATcoverage report: ${path}`);
    }
}

/**
 * This constant lists the XML paths that should always be parsed as a list.
 *
 * (otherwise the XML parser parses a simple object if there is only one in the
 * XML file, and then updates to a list if another object is encountered. We
 * want to avoid this ambivalence so we ask the parser to always create lists
 * for these XML paths.)
 */
const SOURCE_XML_ARRAY_PATHS = [
    'source.src_mapping',
    'source.src_mapping.statement',
    'source.src_mapping.decision',
    'source.src_mapping.message',
    'source.src_mapping.src.line',
    'source.src_mapping.statement.src.line',
    'source.src_mapping.decision.src.line',
    'source.src_mapping.decision.condition',
    'source.src_mapping.decision.condition.src.line',
];
/**
 *
 * @param path - path to GNATcoverage <source-file>.xml report
 * @returns parsed report
 */
export function parseGnatcovFileXml(path: string): source_type {
    const fileContentAsBuffer = fs.readFileSync(path);

    const options: Partial<X2jOptions> = {
        // By default the parser ignores attributes, so we set this option
        // to obtain attributes.
        ignoreAttributes: false,
        // This prefix is used in the JS objects resulting from the parsing
        // to differentiate attributes from child nodes.
        attributeNamePrefix: '@_',
        isArray: (_, jPath) => {
            return typeof jPath === 'string' && SOURCE_XML_ARRAY_PATHS.indexOf(jPath) !== -1;
        },
        /**
         * By default, attribute values are trimmed from leading and trailing
         * whitespace. GNATcov stores the content of source code lines in XML
         * attributes so we don't want to trim in order to preserve the
         * original content.
         */
        trimValues: false,
        attributeValueProcessor: attributeValueProcessor,
    };

    const parser = new XMLParser(options);
    // eslint-disable-next-line @typescript-eslint/no-unsafe-assignment
    const parseResult = parser.parse(fileContentAsBuffer);
    if ('source' in parseResult) {
        // eslint-disable-next-line @typescript-eslint/no-unsafe-member-access
        return parseResult.source as source_type;
    } else {
        throw Error(`Could not parse GNATcoverage report: ${path}`);
    }
}

// ─────────────────────────────────────────────────────────────────────────────
// Shared utilities
// ─────────────────────────────────────────────────────────────────────────────

/**
 * The format of an XML coverage report.
 */
export const enum CoverageFormat {
    GnatcovXml = 'gnatcov-xml',
    Cobertura = 'cobertura',
}

/**
 * Identify the format of an XML coverage report by inspecting its content.
 *
 * GNATcoverage XML reports contain a `<coverage_report>` element (as a child
 * of the `<document>` root), while Cobertura reports use `<coverage>` as the
 * root element.  The first 4 KiB of the file is read to locate one of the two
 * markers; an error is thrown when neither is present.
 *
 * @param filePath - path to the XML file to inspect
 * @returns {@link CoverageFormat.GnatcovXml} or {@link CoverageFormat.Cobertura}
 * @throws if neither marker is found in the first 4 KiB of the file
 */
export function detectCoverageFormat(filePath: string): CoverageFormat {
    const fd = fs.openSync(filePath, 'r');
    let header: string;
    try {
        const buf = Buffer.alloc(4096);
        const bytesRead = fs.readSync(fd, buf, 0, 4096, 0);
        header = buf.toString('utf-8', 0, bytesRead);
    } finally {
        fs.closeSync(fd);
    }
    if (header.includes('<coverage_report')) {
        return CoverageFormat.GnatcovXml;
    } else if (header.includes('<coverage')) {
        return CoverageFormat.Cobertura;
    } else {
        throw new Error(
            `Unrecognised coverage report format: neither '<coverage_report' nor` +
                ` '<coverage' found in the first 4096 bytes of ${filePath}`,
        );
    }
}

/**
 * Return the number of parallel workers to use when processing coverage files.
 *
 * Reads the `PROCESSORS` environment variable first (the same variable used by
 * the rest of the build infrastructure), then falls back to the number of
 * logical CPUs, clamped to [1, 8].
 */
function getConcurrencyLevel(): number {
    let procs = process.env.PROCESSORS ? Number(process.env.PROCESSORS) : 0;
    if (!Number.isInteger(procs) || procs === 0) {
        procs = cpus().length ?? 1;
    }
    return Math.max(1, Math.min(procs, 8));
}

/**
 * Resolves foreign source-file paths (i.e. paths recorded in a coverage
 * report, potentially on a different machine) to local {@link vscode.Uri}s.
 *
 * The resolver maintains a prefix-pair cache so that once the foreign-to-local
 * prefix mapping has been established from the first resolved file, subsequent
 * files can be resolved without a workspace search.
 *
 * The path resolution strategy is:
 *
 *  1. If the foreign path is absolute and the prefix mapping is already known,
 *     substitute the prefix to build a local path and check whether it exists.
 *  2. Otherwise fall back to a workspace file search by basename.
 *  3. Once a file is located, derive the prefix mapping so that step 1 can be
 *     used for the remaining files.
 */
class ForeignPathResolver {
    private posixForeignPrefix: string | undefined;
    private posixLocalPrefix: string | undefined;

    /**
     * @param token    - cancellation token forwarded to workspace searches
     * @param exclude  - glob pattern for paths to exclude from workspace
     *                   searches
     *
     * GNATcov generates instrumented versions of the sources with the same
     * basenames. We want to avoid associating coverage data with the
     * instrumented sources, so by default we exclude any paths containing the
     * special directory `*gnatcov-instr`. Ideally it would have been nice to
     * exclude precisely `<obj-dir>/<prj-name>-gnatcov-instr` but that would
     * need to be computed for each project in the closure. As we don't have
     * access to that information, we ignore all paths containing a
     * `*gnatcov-instr` component.
     *
     * Note that a previous version excluded the entire object dir which did
     * not work well on projects that use '.' as the object dir. In that case
     * excluding the object dir would exclude the entire workspace and prevent
     * finding any files.
     */
    constructor(
        private readonly token: vscode.CancellationToken,
        private readonly exclude: string = '**/*gnatcov-instr/**',
    ) {}

    /**
     * Resolve a foreign path to a workspace URI, or return `undefined` if the
     * file cannot be found.
     */
    async resolve(foreignPath: string): Promise<vscode.Uri | undefined> {
        const posixForeignPath = toPosix(foreignPath);
        let srcUri: vscode.Uri | undefined;

        if (path.posix.isAbsolute(posixForeignPath)) {
            let localFullPath: string | undefined;
            if (this.posixLocalPrefix && this.posixForeignPrefix) {
                if (posixForeignPath.startsWith(this.posixForeignPrefix)) {
                    const posixForeignRelPath = path.relative(
                        this.posixForeignPrefix,
                        posixForeignPath,
                    );
                    localFullPath = path.join(this.posixLocalPrefix, posixForeignRelPath);
                }
            }
            localFullPath = localFullPath ?? foreignPath;
            if (fs.existsSync(localFullPath)) {
                srcUri = vscode.Uri.file(localFullPath);
            }
        }

        if (srcUri === undefined) {
            const found = await vscode.workspace.findFiles(
                `**/${path.posix.basename(posixForeignPath)}`,
                this.exclude,
                1,
                this.token,
            );
            if (found.length === 0) {
                return undefined;
            }
            srcUri = found[0];
        }

        if (
            this.posixForeignPrefix === undefined &&
            this.posixLocalPrefix === undefined &&
            path.posix.isAbsolute(posixForeignPath)
        ) {
            [this.posixForeignPrefix, this.posixLocalPrefix] = getMatchingPrefixes(
                posixForeignPath,
                toPosix(srcUri.fsPath),
            );
        }

        return srcUri;
    }
}

// ─────────────────────────────────────────────────────────────────────────────
// Cobertura XML support
// ─────────────────────────────────────────────────────────────────────────────

/**
 * TypeScript types to represent data from Cobertura XML coverage reports.
 *
 * The Cobertura format is a single XML file containing per-package,
 * per-class (source file), and per-line coverage information.
 */
type CoberturaDocument = {
    coverage: CoberturaRootElement;
};

type CoberturaRootElement = {
    packages: CoberturaPackagesElement;
    '@_lines-valid': number;
    '@_lines-covered': number;
    '@_branches-covered': number;
    '@_branches-valid': number;
};

type CoberturaPackagesElement = {
    package?: CoberturaPackageElement[];
};

type CoberturaPackageElement = {
    classes: CoberturaClassesElement;
    '@_name': string;
};

type CoberturaClassesElement = {
    class?: CoberturaClassElement[];
};

export type CoberturaClassElement = {
    lines?: CoberturaLinesElement;
    '@_name': string;
    '@_filename': string;
    '@_line-rate': number;
    '@_branch-rate': number;
};

type CoberturaLinesElement = {
    line?: CoberturaLineElement[];
};

export type CoberturaLineElement = {
    conditions?: CoberturaConditionsElement;
    /** 1-based line number */
    '@_number': number;
    /** Number of times the line was executed */
    '@_hits': number;
    /** Whether this line has branch coverage data */
    '@_branch': string;
    /** e.g. "50% (1/2)" */
    '@_condition-coverage'?: string;
};

type CoberturaConditionsElement = {
    condition?: CoberturaConditionElement[];
};

type CoberturaConditionElement = {
    '@_number': number;
    '@_type': string;
    /** e.g. "50%" */
    '@_coverage': string;
};

/**
 * The XML paths in Cobertura XML files that should always be parsed as arrays.
 */
const COBERTURA_XML_ARRAY_PATHS = [
    'coverage.packages.package',
    'coverage.packages.package.classes.class',
    'coverage.packages.package.classes.class.lines.line',
    'coverage.packages.package.classes.class.lines.line.conditions.condition',
];

/**
 * Parse a Cobertura XML coverage report.
 *
 * @param filePath - path to the Cobertura XML file
 * @returns parsed document
 */
export function parseCoberturaXml(filePath: string): CoberturaDocument {
    const fileContentAsBuffer = fs.readFileSync(filePath);

    const options: Partial<X2jOptions> = {
        ignoreAttributes: false,
        attributeNamePrefix: '@_',
        isArray: (_, jPath) =>
            typeof jPath === 'string' && COBERTURA_XML_ARRAY_PATHS.indexOf(jPath) !== -1,
        trimValues: true,
        attributeValueProcessor: (name, value) => {
            if (
                [
                    'lines-valid',
                    'lines-covered',
                    'branches-covered',
                    'branches-valid',
                    'number',
                    'hits',
                ].includes(name)
            ) {
                return Number.parseInt(value);
            }
            if (['line-rate', 'branch-rate'].includes(name)) {
                return Number.parseFloat(value);
            }
            return value;
        },
    };

    const parser = new XMLParser(options);
    // eslint-disable-next-line @typescript-eslint/no-unsafe-assignment
    const parseResult = parser.parse(fileContentAsBuffer);
    if ('coverage' in parseResult) {
        return parseResult as CoberturaDocument;
    } else {
        throw Error(`Could not parse Cobertura report: ${filePath}`);
    }
}

/**
 * Convert an array of Cobertura line elements into VS Code
 * {@link vscode.StatementCoverage} objects, including branch coverage for
 * lines that have condition data.
 *
 * @param lines - parsed Cobertura `<line>` elements
 * @returns VS Code coverage details
 */
export function convertCoberturaLines(
    lines: CoberturaLineElement[],
    token?: CancellationToken,
): vscode.StatementCoverage[] {
    return lines.map((line) => {
        if (token?.isCancellationRequested) {
            throw new vscode.CancellationError();
        }
        // VS Code uses 0-based line numbers
        const lineNum = line['@_number'] - 1;
        const covered = line['@_hits'] > 0;
        const range = new vscode.Range(lineNum, 0, lineNum, 0);
        const stmt = new vscode.StatementCoverage(covered, range);

        if (line['@_branch'] === 'true') {
            const conditions = line.conditions?.condition;
            if (conditions && conditions.length > 0) {
                stmt.branches = conditions.map(
                    (cond) =>
                        new vscode.BranchCoverage(
                            Number.parseInt(cond['@_coverage']) > 0,
                            range,
                            `condition ${cond['@_number']} (${cond['@_coverage']})`,
                        ),
                );
            } else if (line['@_condition-coverage']) {
                // Fallback: derive covered/total from the "50% (1/2)" string
                const match = line['@_condition-coverage'].match(/\((\d+)\/(\d+)\)/);
                if (match) {
                    const covered = Number.parseInt(match[1]);
                    const total = Number.parseInt(match[2]);
                    stmt.branches = Array.from(
                        { length: total },
                        (_, i) => new vscode.BranchCoverage(i < covered, range, `branch ${i}`),
                    );
                }
            }
        }

        return stmt;
    });
}

/**
 * A class that holds the summary and per-line coverage data for a single
 * source file from a Cobertura report, and provides a method to return
 * detailed coverage information to VS Code.
 */
export class CoberturaFileCoverage extends vscode.FileCoverage {
    private readonly lines: CoberturaLineElement[];

    constructor(
        uri: vscode.Uri,
        statementCoverage: vscode.TestCoverageCount,
        branchCoverage: vscode.TestCoverageCount | undefined,
        lines: CoberturaLineElement[],
    ) {
        super(uri, statementCoverage, branchCoverage);
        this.lines = lines;
    }

    public load(token?: CancellationToken): Promise<vscode.FileCoverageDetail[]> {
        return Promise.resolve(convertCoberturaLines(this.lines, token));
    }
}

/**
 * Load coverage data from a Cobertura XML report into a VS Code test run.
 *
 * @param run - the test run to add coverage data to
 * @param coberturaXmlPath - path to the Cobertura XML report file
 */
export async function addCoverageDataFromCobertura(run: vscode.TestRun, coberturaXmlPath: string) {
    const data = parseCoberturaXml(coberturaXmlPath);

    await vscode.window.withProgress(
        {
            cancellable: true,
            location: vscode.ProgressLocation.Notification,
            title: 'Loading Cobertura coverage report',
        },
        async (progress, token) => {
            const classes =
                data.coverage.packages.package?.flatMap((pkg) => pkg.classes.class ?? []) ?? [];

            let done = 0;
            let skipped = 0;
            let lastProgress = 0;
            const totalFiles = classes.length;
            progress.report({ message: `${done} / ${totalFiles} source files` });

            const resolver = new ForeignPathResolver(token);

            const fileCovs = (
                await parallelize(
                    classes,
                    getConcurrencyLevel(),
                    async (cls) => {
                        if (token.isCancellationRequested) {
                            throw new vscode.CancellationError();
                        }

                        const srcUri = await resolver.resolve(cls['@_filename']);
                        if (srcUri === undefined) {
                            logger.warn(
                                'Cobertura coverage: source file not found in workspace: ' +
                                    cls['@_filename'],
                            );
                            ++skipped;
                            return undefined;
                        }

                        const lines = cls.lines?.line ?? [];

                        const coveredLines = lines.filter((l) => l['@_hits'] > 0).length;
                        const stmtCoverage: vscode.TestCoverageCount = {
                            covered: coveredLines,
                            total: lines.length,
                        };

                        // Compute branch coverage summary from condition-coverage attributes
                        let branchCoverage: vscode.TestCoverageCount | undefined;
                        const branchLines = lines.filter((l) => l['@_branch'] === 'true');
                        if (branchLines.length > 0) {
                            let totalBranches = 0;
                            let coveredBranches = 0;
                            for (const line of branchLines) {
                                const conds = line.conditions?.condition ?? [];
                                if (conds.length > 0) {
                                    totalBranches += conds.length;
                                    coveredBranches += conds.filter(
                                        (c) => Number.parseInt(c['@_coverage']) > 0,
                                    ).length;
                                } else {
                                    const match =
                                        line['@_condition-coverage']?.match(/\((\d+)\/(\d+)\)/);
                                    if (match) {
                                        coveredBranches += Number.parseInt(match[1]);
                                        totalBranches += Number.parseInt(match[2]);
                                    }
                                }
                            }
                            if (totalBranches > 0) {
                                branchCoverage = {
                                    covered: coveredBranches,
                                    total: totalBranches,
                                };
                            }
                        }

                        const fileCov = new CoberturaFileCoverage(
                            srcUri,
                            stmtCoverage,
                            branchCoverage,
                            lines,
                        );

                        ++done;
                        lastProgress = staggerProgress(
                            done,
                            totalFiles,
                            lastProgress,
                            (increment) => {
                                progress.report({
                                    message: `${done} / ${totalFiles} source files`,
                                    increment: increment,
                                });
                            },
                        );

                        return fileCov;
                    },
                    token,
                )
            ).filter((v) => !!v);

            fileCovs.forEach((fileCov) => run.addCoverage(fileCov));
            if (skipped > 0) {
                void showErrorMessageWithOpenLogButton(
                    `Cobertura coverage: ${skipped} source file(s) could not be found in` +
                        ` the workspace and were skipped. See the output log for details.`,
                );
            }
        },
    );
}

// ─────────────────────────────────────────────────────────────────────────────

/**
 *
 * @param run - the test run to add coverage data to
 * @param covDir - The path to the directory containing GNATcoverage XML
 * reports. The directory must contain a single 'index.xml' file, either
 * directly or inside an 'xml/' subdirectory (which GNATcoverage creates when
 * multiple --annotate formats are used simultaneously, e.g. when the project
 * file defines Coverage.Switches with additional annotate types).
 * @param token - optional cancellation token, combined with progress cancellation
 */
export async function addCoverageData(
    run: vscode.TestRun,
    covDir: string,
    token?: vscode.CancellationToken,
) {
    if (token?.isCancellationRequested) {
        throw new vscode.CancellationError();
    }
    // When GNATcoverage is invoked with multiple --annotate formats (e.g. via
    // Coverage.Switches in the project file), it places each format in its own
    // subdirectory. For XML that subdirectory is named 'xml/'. Fall back to
    // that path when the flat layout is not present.
    const flatIndexPath = path.join(covDir, 'index.xml');
    const subDirIndexPath = path.join(covDir, 'xml', 'index.xml');
    let indexPath: string;
    if (fs.existsSync(flatIndexPath)) {
        indexPath = flatIndexPath;
    } else if (fs.existsSync(subDirIndexPath)) {
        indexPath = subDirIndexPath;
    } else {
        throw new Error(`No GNATcoverage index.xml found under ${covDir}`);
    }
    // The per-file XML reports are resolved relative to the directory
    // containing index.xml, which may differ from covDir in the subdirectory
    // layout.
    const reportDir = path.dirname(indexPath);
    const data = parseGnatcovIndexXml(indexPath);

    await vscode.window.withProgress(
        {
            cancellable: true,
            location: vscode.ProgressLocation.Notification,
            title: 'Loading GNATcoverage report',
        },
        async (progress, progressToken) => {
            const cancellation = new vscode.CancellationTokenSource();
            const parentCancellation = token?.onCancellationRequested(() => cancellation.cancel());
            const progressCancellation = progressToken.onCancellationRequested(() =>
                cancellation.cancel(),
            );
            const importToken = cancellation.token;
            try {
                if (token?.isCancellationRequested || progressToken.isCancellationRequested) {
                    cancellation.cancel();
                    throw new vscode.CancellationError();
                }
                const array = data.coverage_report.coverage_summary?.file ?? [];
                let done: number = 0;
                let lastProgress = 0;
                const totalFiles = array.length;
                progress.report({
                    message: `${done} / ${totalFiles} source files`,
                });

                const resolver = new ForeignPathResolver(importToken);

                const fileCovs = (
                    await parallelize(
                        array,
                        getConcurrencyLevel(),
                        async (file) => {
                            if (importToken.isCancellationRequested) {
                                throw new vscode.CancellationError();
                            }

                            assert(file['@_name']);
                            const srcUri = await resolver.resolve(file['@_name']);
                            if (importToken.isCancellationRequested) {
                                throw new vscode.CancellationError();
                            }

                            assert(
                                srcUri,
                                `Could not find the file in the workspace: ${file['@_name']}`,
                            );

                            const fileReportBasename = data.coverage_report.sources?.[
                                'xi:include'
                            ]?.find(
                                (inc) => inc['@_href'] == `${path.posix.basename(srcUri.path)}.xml`,
                            )?.['@_href'];

                            if (!fileReportBasename) {
                                const msg = `Malformed GNATcoverage report ${indexPath}`;
                                void showErrorMessageWithOpenLogButton(msg);
                                logger.warn(
                                    `${msg}: cannot find <xi:include> element for source file ` +
                                        `${path.posix.basename(srcUri.path)}`,
                                );
                                return undefined;
                            }

                            const fileReportPath = path.join(reportDir, fileReportBasename);

                            const stmtStats = getStats(file, 'Stmt') ?? { covered: 0, total: 0 };
                            const decisionStats = getStats(file, 'Decision');
                            const mcdcStats = getStats(file, 'MCDC');

                            let branchCoverage: vscode.TestCoverageCount | undefined = undefined;
                            if (decisionStats || mcdcStats) {
                                /**
                                 * The VS Code API doesn't have a kind of coverage
                                 * dedicated to MC/DC, so we report the stats along
                                 * with the decision level coverage.
                                 */
                                branchCoverage = {
                                    covered:
                                        (decisionStats?.covered ?? 0) + (mcdcStats?.covered ?? 0),
                                    total: (decisionStats?.total ?? 0) + (mcdcStats?.total ?? 0),
                                };
                            }

                            const fileCov = new GnatcovFileCoverage(
                                fileReportPath,
                                srcUri,
                                stmtStats,
                                branchCoverage,
                            );

                            /**
                             * Do we need a lock to increment this counter given
                             * that we are processing with threads?
                             *
                             * The answer is no.
                             *
                             * In JavaScript semantics each function runs to
                             * completion uninterrupted. 'async' doesn't mean that
                             * functions run concurrently. It means that something
                             * will be executed later.
                             *
                             * When a function flow encounters 'await', it hands
                             * off processing to another async operation.
                             *
                             * So at any one time, only one function is executing
                             * and accessing the counter. It is safe to increment
                             * without locking.
                             */
                            ++done;

                            /**
                             * Reporting progress too often can cause the UI to freeze.
                             * Instead we use staggerProgress to report progress only
                             * when the percentage has increased by 1%.
                             */
                            lastProgress = staggerProgress(
                                done,
                                totalFiles,
                                lastProgress,
                                (increment) => {
                                    progress.report({
                                        message: `${done} / ${totalFiles} source files`,
                                        increment: increment,
                                    });
                                },
                            );

                            return fileCov;
                        },
                        importToken,
                    )
                ).filter((v) => !!v);
                // Publish only once all files are ready and cancellation has been checked.
                if (importToken.isCancellationRequested) {
                    throw new vscode.CancellationError();
                }
                fileCovs.forEach((fileCov) => run.addCoverage(fileCov));
            } finally {
                parentCancellation?.dispose();
                progressCancellation.dispose();
                cancellation.dispose();
            }
        },
    );
}
/**
 * A class that holds the summary coverage data of a source file, and provides
 * a method to load detailed coverage data about that source file.
 */
export class GnatcovFileCoverage extends vscode.FileCoverage {
    sourceFileXmlReport: string;

    /**
     *
     * @param detailedXmlReportPath - The path to the GNATcov XML report for the given source file.
     * @param uri - URI of the source file
     * @param statementCoverage - statement coverage information
     * @param branchCoverage - branch coverage information, if available
     * @param declarationCoverage - declaration coverage information, if available
     */
    constructor(
        detailedXmlReportPath: string,
        uri: vscode.Uri,
        statementCoverage: vscode.TestCoverageCount,
        branchCoverage?: vscode.TestCoverageCount,
        declarationCoverage?: vscode.TestCoverageCount,
    ) {
        super(uri, statementCoverage, branchCoverage, declarationCoverage);
        this.sourceFileXmlReport = detailedXmlReportPath;
    }

    /**
     * Report detailed coverage information by loading the file's GNATcov XML report.
     */
    public async load(token?: CancellationToken): Promise<vscode.FileCoverageDetail[]> {
        const data = parseGnatcovFileXml(this.sourceFileXmlReport);
        return Promise.resolve(convertSourceReport(data, token));
    }
}

/**
 *
 * @param file - a `file_type` object from a GNATcoverage XML report
 * @param level - the coverage level as it appears in the XML report
 * @returns the coverage summary as a {@link vscode.TestCoverageCount} object
 * if the requested coverage level exists in the report, otherwise `undefined`.
 */
function getStats(
    file: file_type,
    level: 'Stmt' | 'Decision' | 'MCDC',
): vscode.TestCoverageCount | undefined {
    const stats = file.obligation_stats?.find((s) => s['@_kind'] == level);
    if (stats) {
        const total =
            stats?.metric?.find((m) => m['@_kind'] == 'total_obligations_of_relevance')?.[
                '@_count'
            ] ?? 0;
        const covered =
            stats?.metric?.find((m) => m['@_kind'] == 'fully_covered')?.['@_count'] ?? 0;
        return { covered, total };
    } else {
        return undefined;
    }
}

export function convertSourceReport(
    data: source_type,
    token?: CancellationToken,
): vscode.StatementCoverage[] {
    return (
        data.src_mapping
            ?.flatMap((src_mapping) => {
                if (token?.isCancellationRequested) {
                    throw new vscode.CancellationError();
                }

                return convertSrcMapping(src_mapping);
            })
            .flat()
            .filter((v) => !!v) ?? []
    );
}

export function convertSrcMapping(src_mapping: src_mapping_type): vscode.StatementCoverage[] {
    /**
     * Create one StatementCoverage per statement in the report
     */
    const statementsCov =
        src_mapping.statement
            // Skip statements with no coverage obligation
            ?.filter((s) => s['@_coverage'] != '.')
            ?.map((stmt) => {
                const src = stmt.src;
                assert(src);
                const range = toRange(src);
                return new vscode.StatementCoverage(stmt['@_coverage'] == '+', range);
            }) ?? [];

    /**
     * Create BranchCoverage objects for reported decisions
     */
    for (const decision of src_mapping.decision
        // Skip decisions with no coverage obligation
        ?.filter((d) => d['@_coverage'] != '.') ?? []) {
        assert(decision.src);
        const range = toRange(decision.src);
        /**
         * Find the statement coverage object that encompasses this decision
         */
        const stmt =
            statementsCov.find((s) => (s.location as vscode.Range).contains(range)) ??
            // Fallback to the first statement of the <src_mapping>
            statementsCov[0];

        if (stmt) {
            type Branches = {
                true: vscode.BranchCoverage;
                false: vscode.BranchCoverage;
            };
            const branches: Branches = {
                true: new vscode.BranchCoverage(false, range, 'True'),
                false: new vscode.BranchCoverage(false, range, 'False'),
            };

            switch (decision['@_coverage']) {
                case '+':
                    // All coverage obligations are satisfied, mark both branches as covered
                    branches.true.executed = branches.false.executed = true;
                    break;
                case '!':
                    // Some of the coverage obligations are satisfied,
                    // mark one of the branches as covered
                    branches.true.executed = true;
                    break;

                default:
                    // Leave both branches uncovered by default
                    break;
            }

            /**
             * Determine which branch got covered based on reported messages
             */
            // Find message with the decision ID
            const relevantMsgs = getMessages(decision, src_mapping);
            for (const br in branches) {
                const outcomeNeverExercised = !!relevantMsgs.find((m) =>
                    m['@_message'].includes(`outcome ${br.toLocaleUpperCase()} never exercised`),
                );
                branches[br as keyof Branches].executed = !outcomeNeverExercised;
            }

            stmt.branches = [
                /**
                 * The order is relevant to the reporting in the UI.
                 * The last object of the list determines the color of
                 * the decision highlight.
                 *
                 * - If the last item is covered, the decision is
                 * highlighted as green and a small orange square
                 * appears in case of other uncovered branches.
                 *
                 * - If the last item is uncovered, the decision is
                 * highlighted in red.
                 *
                 * We choose to report the True branch last so that the
                 * highlighting of the decision matches the status of
                 * the True branch which is the closest syntactically.
                 * Missing coverage of the farther False branch will
                 * appear as the orange square.
                 */
                branches.false,
                branches.true,
            ];

            /**
             * Add <condition> reports as more branches
             */
            const conditions: vscode.BranchCoverage[] = (decision.condition ?? [])
                .filter((c) => c['@_coverage'] != '.')
                .flatMap((condition) => {
                    assert(condition.src);
                    const mergedText = mergeText(condition.src);
                    const messages = getMessages(condition, src_mapping);
                    if (messages.length > 0) {
                        /**
                         * Return one BranchCoverage object per message.
                         */
                        return messages.map(
                            (m) =>
                                new vscode.BranchCoverage(
                                    m['@_kind'] == 'notice',
                                    condition.src ? toRange(condition.src) : undefined,

                                    `condition ${m['@_kind']}: '${mergedText}' ${m['@_message']}`,
                                ),
                        );
                    } else {
                        /**
                         * If there are no messages, create one
                         * BranchCoverage object to report if
                         * everything is covered or not.
                         */

                        const label = `condition '${mergedText}' independent influence pair`;
                        return new vscode.BranchCoverage(
                            condition['@_coverage'] == '+',
                            toRange(condition.src),
                            label,
                        );
                    }
                });

            stmt.branches.push(...conditions);
        }
    }

    return statementsCov;
}

/**
 *
 * @param item - an XML object with an 'id' attribute
 * @param src_mapping - a `<src_mapping>` potentially holding messages
 * @returns the messages of the `<src_mapping>` pertaining to the given id.
 */
function getMessages(item: { '@_id': number }, src_mapping: src_mapping_type) {
    const scoPrefix = `SCO #${item['@_id']}`;
    const messages = src_mapping.message?.filter((m) => m['@_SCO'].startsWith(scoPrefix)) ?? [];
    return messages;
}

/**
 *
 * @param src - a `<src>` object from a GNATcoverage XML report
 * @returns the joined lines spanned by the src object
 */
function mergeText(src: src_type | undefined): string {
    return src?.line?.map((l) => l['@_src'].trim()).join(' ') ?? '';
}

/**
 *
 * @param src - an `src_type` from a GNATcoverage XML report
 * @returns a {@link vscode.Range} that spans the corresponding region
 */
function toRange(src: src_type): vscode.Range {
    /**
     * The <src> object may contain multiple <line>s, so we need to compute the
     * region start and end based on the first and last lines.
     */
    const firstLine = src.line?.at(0);
    assert(firstLine);
    const lastLine = src.line?.at(-1);
    assert(lastLine);
    const range = new vscode.Range(
        firstLine['@_num'] - 1,
        firstLine['@_column_begin'] - 1,
        lastLine['@_num'] - 1,
        lastLine['@_column_end'],
    );
    return range;
}
