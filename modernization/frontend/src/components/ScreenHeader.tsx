import { useEffect, useState } from 'react';
import { formatHeaderDate, formatHeaderTime, TITLE01, TITLE02 } from './headerFormat';
import styles from './Screen.module.css';

export function ScreenHeader({ tranId, program, title }: { tranId: string; program: string; title: string }) {
  const [now, setNow] = useState(() => new Date());
  useEffect(() => {
    const t = window.setInterval(() => setNow(new Date()), 1000);
    return () => window.clearInterval(t);
  }, []);
  return (
    <header className={styles.header}>
      <dl className={styles.headerMeta}>
        <div>
          <dt>Tran</dt>
          <dd data-testid="tran-id">{tranId}</dd>
        </div>
        <div>
          <dt>Prog</dt>
          <dd data-testid="program">{program}</dd>
        </div>
      </dl>
      <div className={styles.titles}>
        <span>{TITLE01}</span>
        <strong>{TITLE02}</strong>
      </div>
      <dl className={styles.headerMeta}>
        <div>
          <dt>Date</dt>
          <dd>{formatHeaderDate(now)}</dd>
        </div>
        <div>
          <dt>Time</dt>
          <dd>{formatHeaderTime(now)}</dd>
        </div>
      </dl>
      <h1 className={styles.screenTitle}>{title}</h1>
    </header>
  );
}
