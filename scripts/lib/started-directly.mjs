import { pathToFileURL } from 'node:url';

/**
 * Whether node was started with the script of this address, its `import.meta.url`. A test, or another
 * script, imports one for what it exports, and that must not set it to work.
 */
export const startedDirectly = url => process.argv[1] !== undefined && pathToFileURL(process.argv[1]).href === url;
