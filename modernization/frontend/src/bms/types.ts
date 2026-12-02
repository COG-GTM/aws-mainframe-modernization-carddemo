/** A named DFHMDF field. Attributes come from `ATTRB=` (3270: protected unless UNPROT). */
export interface BmsField {
  readonly name: string;
  readonly row: number;
  readonly col: number;
  readonly length: number;
  readonly protected: boolean;
  readonly autoSkip: boolean;
  readonly numeric: boolean;
  readonly bright: boolean;
  readonly dark: boolean;
  readonly initialCursor: boolean;
  readonly label?: string;
  readonly color?: string;
  readonly initial?: string;
  readonly picin?: string;
  readonly picout?: string;
  readonly justify?: readonly string[];
}

/** An unnamed DFHMDF constant (captions, headings, PF-key legends). */
export interface BmsText {
  readonly row: number;
  readonly col: number;
  readonly text: string;
}

/** A DFHMDI map inside a DFHMSD mapset. */
export interface BmsMap {
  readonly mapset: string;
  readonly name: string;
  readonly source: string;
  readonly rows: number;
  readonly cols: number;
  readonly fields: Readonly<Record<string, BmsField>>;
  readonly texts: readonly BmsText[];
}
