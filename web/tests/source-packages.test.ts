import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { describe, expect, it } from 'vitest';
import { browserUnavailableModules } from '../src/reportRuntime';

// A converted report keeps the source analyses, so the browser's report preview needs every package
// jmv2gg recognizes as a source (R/parser.R source_packages). The preview installs only what the
// pinned lock lists and silently skips the rest, so each one must be in the lock, be jmv2gg's own
// BetterGG (installed from the app repository), or be refused before R starts (0.2.8: medmod was
// missing and a medmod report failed only after its package installs).
const root = resolve(__dirname, '..', '..');
const parser = readFileSync(resolve(root, 'R', 'parser.R'), 'utf8');
const lock = readFileSync(resolve(__dirname, '..', 'public', 'locks', 'packages.dcf'), 'utf8');

describe('source packages in the browser report preview', () => {
  it('are each installable from the lock, BetterGG, or refused up front', () => {
    const line = /^source_packages <- c\(([^)]*)\)/m.exec(parser);
    expect(line).not.toBeNull();
    const sources = [...line![1].matchAll(/"([^"]+)"/g)].map(m => m[1]);
    expect(sources.length).toBeGreaterThanOrEqual(6);
    const locked = new Set([...lock.matchAll(/^Package: (\S+)$/gm)].map(m => m[1]));
    const uncovered = sources.filter(name => name !== 'BetterGG' && !locked.has(name)
      && browserUnavailableModules(`${name}::f()`).length === 0);
    expect(uncovered).toEqual([]);
    // control: a package in neither place is reported
    expect(['notapackage'].filter(name => !locked.has(name)
      && browserUnavailableModules(`${name}::f()`).length === 0)).toEqual(['notapackage']);
  });
});
