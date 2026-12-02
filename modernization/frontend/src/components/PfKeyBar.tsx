import type { PfKeyBinding } from './pfKeys';
import styles from './Screen.module.css';

/** The BMS PF-key legend line, as buttons. ENTER is the form's submit button. */
export function PfKeyBar({ bindings }: { bindings: readonly PfKeyBinding[] }) {
  return (
    <nav className={styles.pfBar} aria-label="Function keys">
      {bindings.map((b) =>
        b.key === 'ENTER' ? (
          <button key={b.key} type="submit" className={styles.primary} disabled={b.disabled} aria-keyshortcuts="Enter">
            <kbd>Enter</kbd> {b.label}
          </button>
        ) : (
          <button key={b.key} type="button" onClick={b.action} disabled={b.disabled} aria-keyshortcuts={b.key}>
            <kbd>{b.key}</kbd> {b.label}
          </button>
        ),
      )}
    </nav>
  );
}
