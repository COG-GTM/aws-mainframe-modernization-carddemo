import { useState } from 'react';
import { useNavigate } from 'react-router-dom';
import { useAuth } from '../auth/context';
import { BmsField } from '../components/BmsField';
import { BmsScreen } from '../components/BmsScreen';
import type { ScreenDef } from './registry';
import styles from '../components/Screen.module.css';

/** COTTL01Y header and ERRMSG fields: rendered by BmsScreen, not by the map body. */
const CHROME_FIELDS = new Set(['TRNNAME', 'PGMNAME', 'TITLE01', 'TITLE02', 'CURDATE', 'CURTIME', 'APPLID', 'SYSID', 'ERRMSG']);

/**
 * Route placeholder for a screen whose program is not migrated yet: renders the map's fields read-only
 * and binds DFHPF3 to the program's return target. Each screen ticket replaces this with the program's own
 * `EVALUATE EIBAID`.
 */
export function PendingScreen({ screen }: { screen: ScreenDef }) {
  const navigate = useNavigate();
  const { signOut } = useAuth();
  const [message, setMessage] = useState(`${screen.program} is not migrated yet.`);
  const fields = Object.values(screen.map.fields).filter((f) => !CHROME_FIELDS.has(f.name));

  function back() {
    if (screen.back === '/signon') signOut();
    navigate(screen.back);
  }

  return (
    <BmsScreen
      tranId={screen.tranId}
      program={screen.program}
      title={screen.title}
      pfKeys={[{ key: 'F3', label: screen.back === '/signon' ? 'Sign off' : 'Back', action: back }]}
      message={message}
      messageIsError={false}
      onInvalidKey={setMessage}
    >
      <div className={styles.fields}>
        {fields.map((f) => (
          <BmsField key={f.name} field={{ ...f, protected: true }} value={f.initial?.trim() ?? ''} />
        ))}
      </div>
    </BmsScreen>
  );
}
