// Parses CICS BMS macro source (app/bms/*.bms) into map and field definitions for the React screens.
// Columns follow the assembler convention: statement text in 1-71, continuation mark in 72,
// continued text from column 16.

const ATTRIBUTE_FLAGS = new Set(['ASKIP', 'PROT', 'UNPROT', 'NUM', 'BRT', 'NORM', 'DRK', 'IC', 'FSET']);

function physicalStatements(source) {
  const statements = [];
  let current = null;
  let inQuote = false;
  for (const rawLine of source.split(/\r?\n/)) {
    if (current === null && (rawLine.startsWith('*') || rawLine.trim() === '')) continue;
    const continues = rawLine.length >= 72 && rawLine[71] !== ' ';
    let segment = current === null ? rawLine.slice(0, 71) : rawLine.slice(15, 71);
    inQuote = quoteStateAfter(segment, inQuote);
    if (!inQuote) segment = segment.trimEnd();
    current = current === null ? segment : current + segment;
    if (!continues) {
      statements.push(current);
      current = null;
      inQuote = false;
    }
  }
  if (current !== null) statements.push(current);
  return statements;
}

function quoteStateAfter(text, inQuote) {
  let state = inQuote;
  for (const ch of text) if (ch === "'") state = !state;
  return state;
}

function splitOperands(text) {
  const operands = [];
  let depth = 0;
  let inQuote = false;
  let token = '';
  for (let i = 0; i < text.length; i++) {
    const ch = text[i];
    if (ch === "'") {
      inQuote = !inQuote;
      token += ch;
    } else if (inQuote) {
      token += ch;
    } else if (ch === ' ') {
      break;
    } else if (ch === '(') {
      depth++;
      token += ch;
    } else if (ch === ')') {
      depth--;
      token += ch;
    } else if (ch === ',' && depth === 0) {
      operands.push(token);
      token = '';
    } else {
      token += ch;
    }
  }
  if (token) operands.push(token);
  return operands;
}

function parseOperands(text) {
  const result = {};
  for (const operand of splitOperands(text)) {
    const eq = operand.indexOf('=');
    if (eq < 0) {
      result[operand] = true;
      continue;
    }
    const key = operand.slice(0, eq);
    let value = operand.slice(eq + 1);
    if (value.startsWith("'") && value.endsWith("'")) {
      result[key] = value.slice(1, -1).replace(/''/g, "'").replace(/&&/g, '&');
    } else if (value.startsWith('(') && value.endsWith(')')) {
      result[key] = value.slice(1, -1).split(',').map((v) => v.trim());
    } else {
      result[key] = value;
    }
  }
  return result;
}

function parseStatement(statement) {
  const match = /^(\S*)\s+(DFHMSD|DFHMDI|DFHMDF)\s*(.*)$/.exec(statement);
  if (!match) return null;
  // Labels become TypeScript keys and generated file names.
  if (match[1] && !/^[A-Za-z][A-Za-z0-9]{0,7}$/.test(match[1])) throw new Error(`Invalid BMS label ${match[1]}`);
  return { label: match[1] || null, macro: match[2], operands: parseOperands(match[3]) };
}

function toAttributes(attrb) {
  const flags = new Set((attrb ?? []).map((a) => a.toUpperCase()));
  for (const flag of flags) {
    if (!ATTRIBUTE_FLAGS.has(flag)) throw new Error(`Unknown BMS attribute ${flag}`);
  }
  // 3270: a field is protected unless UNPROT is given; ASKIP implies protected.
  const isProtected = !flags.has('UNPROT');
  return {
    protected: isProtected,
    autoSkip: flags.has('ASKIP'),
    numeric: flags.has('NUM'),
    bright: flags.has('BRT'),
    dark: flags.has('DRK'),
    initialCursor: flags.has('IC'),
  };
}

export function parseBms(source) {
  let mapset = null;
  const maps = [];
  let map = null;
  for (const statement of physicalStatements(source)) {
    const parsed = parseStatement(statement);
    if (!parsed) continue;
    const { label, macro, operands } = parsed;
    if (macro === 'DFHMSD') {
      if (label) mapset = label;
    } else if (macro === 'DFHMDI') {
      const [rows, cols] = (operands.SIZE ?? ['24', '80']).map(Number);
      map = { name: label, rows, cols, fields: [], texts: [] };
      maps.push(map);
    } else if (macro === 'DFHMDF' && map) {
      const [row, col] = operands.POS.map(Number);
      const length = Number(operands.LENGTH ?? 0);
      if (label) {
        const field = {
          name: label,
          row,
          col,
          length,
          ...toAttributes(operands.ATTRB),
        };
        if (operands.COLOR) field.color = operands.COLOR;
        if (operands.INITIAL !== undefined) field.initial = operands.INITIAL;
        if (operands.PICIN) field.picin = operands.PICIN;
        if (operands.PICOUT) field.picout = operands.PICOUT;
        if (operands.JUSTIFY) field.justify = operands.JUSTIFY;
        map.fields.push(field);
      } else if (operands.INITIAL !== undefined && operands.INITIAL.trim() !== '' && length > 0) {
        map.texts.push({ row, col, text: operands.INITIAL });
      }
    }
  }
  for (const m of maps) {
    for (const field of m.fields) {
      const label = nearestLabel(m.texts, field);
      if (label) field.label = label;
    }
  }
  return { mapset, maps };
}

// The caption of an input field is the text constant that ends closest before it on the same row.
function nearestLabel(texts, field) {
  let best = null;
  for (const t of texts) {
    // Skip separators between split fields (date '/', SSN '-'): a caption has a letter in it.
    if (t.row !== field.row || t.col >= field.col || !/[A-Za-z]/.test(t.text)) continue;
    if (!best || t.col > best.col) best = t;
  }
  if (!best) return null;
  const label = best.text.replace(/[\s:.]+$/, '').trim();
  return label || null;
}
