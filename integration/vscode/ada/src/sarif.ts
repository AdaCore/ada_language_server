import * as vscode from 'vscode';
import { logger } from './extension';

/**
 * This is the API of the SARIF extension, as defined at
 * https://github.com/microsoft/sarif-vscode-extension/blob/main/src/extension/index.d.ts
 *
 * Since the package is not available on npmjs.org for direct referencing, we
 * copy it here to benefit from typing.
 */
interface SARIFExtAPI {
    /**
     * A modified log must be closed and reopened to refresh its content.
     */
    openLogs(logs: vscode.Uri[]): Promise<void>;
    closeLogs(
        logs: vscode.Uri[],
        _options?: unknown,
        cancellationToken?: vscode.CancellationToken,
    ): Promise<void>;
    closeAllLogs(): Promise<void>;
    selectByIndex(uri: vscode.Uri, runIndex: number, resultIndex: number): Promise<void>;
    uriBases: ReadonlyArray<vscode.Uri>;
    dispose(): void;
}

/**
 * Return the viewer API when the extension is available and can be activated.
 */
export async function getSarifExtAPI(): Promise<SARIFExtAPI | undefined> {
    const sarifExt = vscode.extensions.getExtension<SARIFExtAPI>('ms-sarifvscode.sarif-viewer');
    try {
        return await sarifExt?.activate();
    } catch (error) {
        logger.warn(`Could not activate the SARIF Viewer extension: ${String(error)}`);
        return undefined;
    }
}
