import styles from './Screen.module.css';

/** The ERRMSG line (row 23 on every map): COBOL WS-MESSAGE, red when WS-ERR-FLG is on. */
export function MessageLine({ message, error = true }: { message: string; error?: boolean }) {
  return (
    <p role={error ? 'alert' : 'status'} aria-live="polite" className={error ? styles.messageError : styles.messageInfo} data-testid="message-line">
      {message}
    </p>
  );
}
