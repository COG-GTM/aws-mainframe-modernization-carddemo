import { readFileSync, readdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import { parseBms } from './bms-parser.mjs';

const bmsDir = resolve(dirname(fileURLToPath(import.meta.url)), '../../../app/bms');
const load = (name) => parseBms(readFileSync(resolve(bmsDir, name), 'utf8'));
const field = (map, name) => map.fields.find((f) => f.name === name);

describe('parseBms', () => {
  it('reads every mapset in app/bms', () => {
    const files = readdirSync(bmsDir).filter((f) => f.endsWith('.bms'));
    expect(files).toHaveLength(17);
    for (const f of files) expect(load(f).maps.length).toBeGreaterThan(0);
  });

  it('derives COSGN0A field attributes', () => {
    const map = load('COSGN00.bms').maps[0];
    expect(field(map, 'USERID')).toMatchObject({ row: 19, col: 43, length: 8, protected: false, initialCursor: true, label: 'User ID' });
    expect(field(map, 'PASSWD')).toMatchObject({ length: 8, dark: true, protected: false });
    expect(field(map, 'ERRMSG')).toMatchObject({ row: 23, length: 78, protected: true, bright: true });
  });

  it('joins continuation lines in INITIAL constants', () => {
    const map = load('COSGN00.bms').maps[0];
    expect(map.texts.map((t) => t.text)).toContain('This is a Credit Card Demo Application for Mainframe Modernization');
  });

  it('marks NUM fields numeric', () => {
    const numeric = load('CORPT00.bms').maps[0].fields.filter((f) => f.numeric);
    expect(numeric.length).toBeGreaterThan(0);
  });

  it('never uses a separator constant as a caption', () => {
    for (const f of ['COACTUP.bms', 'CORPT00.bms', 'COCRDUP.bms']) {
      for (const fld of load(f).maps[0].fields) if (fld.label) expect(fld.label).toMatch(/[A-Za-z]/);
    }
  });

  it('rejects labels that are not BMS names', () => {
    expect(() => parseBms("../x  DFHMSD TYPE=MAP\n", 'x.bms')).toThrow(/Invalid BMS label/);
  });
});
