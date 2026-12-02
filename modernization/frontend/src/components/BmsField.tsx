import { forwardRef, useId, type ChangeEvent } from 'react';
import type { BmsField as BmsFieldDef } from '../bms/types';
import styles from './Screen.module.css';

interface Props {
  field: BmsFieldDef;
  value: string;
  onChange?: (value: string) => void;
  /** Overrides the caption taken from the map. */
  label?: string;
  hint?: string;
  error?: boolean;
}

/** 3270 numeric shift (ATTRB=NUM) accepts digits, '.' and '-'. */
const NUMERIC_REJECT = /[^0-9.-]/g;

/**
 * An input built from a DFHMDF definition: LENGTH → maxLength, PROT/ASKIP → read-only, NUM → numeric
 * keyboard and filter, DRK → masked, IC → initial focus, BRT → emphasis.
 */
export const BmsField = forwardRef<HTMLInputElement, Props>(function BmsField(
  { field, value, onChange, label, hint, error },
  ref,
) {
  const id = useId();
  const caption = label ?? field.label ?? field.name;
  const readOnly = field.protected || !onChange;

  function handleChange(event: ChangeEvent<HTMLInputElement>) {
    const next = field.numeric ? event.target.value.replace(NUMERIC_REJECT, '') : event.target.value;
    onChange?.(next.slice(0, field.length));
  }

  return (
    <div className={styles.field}>
      <label htmlFor={id}>{caption}</label>
      <input
        ref={ref}
        id={id}
        name={field.name}
        data-bms-field={field.name}
        value={value}
        onChange={handleChange}
        maxLength={field.length}
        size={Math.max(field.length, 4)}
        readOnly={readOnly}
        tabIndex={readOnly ? -1 : undefined}
        type={field.dark ? 'password' : 'text'}
        inputMode={field.numeric ? 'decimal' : undefined}
        autoFocus={field.initialCursor && !readOnly}
        autoComplete="off"
        spellCheck={false}
        aria-invalid={error || undefined}
        aria-describedby={hint ? `${id}-hint` : undefined}
        className={[field.bright ? styles.bright : '', error ? styles.invalid : ''].join(' ').trim() || undefined}
      />
      {hint && (
        <span id={`${id}-hint`} className={styles.hint}>
          {hint}
        </span>
      )}
    </div>
  );
});
