import { useEffect, useRef, useState } from 'react';
import { useNavigate } from 'react-router-dom';
import { authApi } from '../../api/client';
import { isErrorEnvelope } from '../../api/errors';
import { useAuth } from '../../auth/context';
import { homeRoute } from '../../auth/home';
import { BmsField } from '../../components/BmsField';
import { BmsScreen } from '../../components/BmsScreen';
import { COSGN0A } from '../../bms/generated';
import { screenFor } from '../registry';
import styles from '../../components/Screen.module.css';

const screen = screenFor('COSGN00');

/** CSMSG01Y CCDA-MSG-THANK-YOU. */
export const THANK_YOU_MESSAGE = 'Thank you for using CardDemo application...      ';

export const MSG_ENTER_USER_ID = 'Please enter User ID ...';
export const MSG_ENTER_PASSWORD = 'Please enter Password ...';
export const MSG_UNABLE_TO_VERIFY = 'Unable to verify the User ...';

/** COBOL `= SPACES OR LOW-VALUES`. */
function isBlank(value: string) {
  return value.trim() === '';
}

/** @cobol COSGN00C MAIN-PARA */
export function SignOnScreen() {
  const navigate = useNavigate();
  const { signIn, signOut } = useAuth();
  const [userId, setUserId] = useState('');
  const [password, setPassword] = useState('');
  const [message, setMessage] = useState('');
  const [errorField, setErrorField] = useState<'USERID' | 'PASSWD' | null>(null);
  const [busy, setBusy] = useState(false);
  const [exited, setExited] = useState(false);
  const userIdRef = useRef<HTMLInputElement>(null);
  const passwordRef = useRef<HTMLInputElement>(null);
  const pending = useRef<AbortController | null>(null);
  useEffect(() => () => pending.current?.abort(), []);

  /** MOVE -1 TO <field>L: put the cursor on the field the message is about. */
  function fail(text: string, field: 'USERID' | 'PASSWD') {
    setMessage(text);
    setErrorField(field);
    (field === 'USERID' ? userIdRef : passwordRef).current?.focus();
  }

  /** @cobol COSGN00C PROCESS-ENTER-KEY */
  async function processEnterKey() {
    if (busy) return;
    if (isBlank(userId)) return fail(MSG_ENTER_USER_ID, 'USERID');
    if (isBlank(password)) return fail(MSG_ENTER_PASSWORD, 'PASSWD');
    setBusy(true);
    try {
      await readUserSecFile();
    } finally {
      setBusy(false);
    }
  }

  /** @cobol COSGN00C READ-USER-SEC-FILE */
  async function readUserSecFile() {
    // MOVE FUNCTION UPPER-CASE(USERIDI) TO WS-USER-ID. The password goes as typed: auth-service folds it only
    // for migrated USRSEC rows (ADR-0008, d-password-case).
    const body = { userId: userId.toUpperCase(), password };
    const controller = new AbortController();
    pending.current = controller;
    let result;
    try {
      result = await authApi.POST('/api/v1/auth/signon', { body, signal: controller.signal });
    } catch {
      if (controller.signal.aborted) return;
      return fail(MSG_UNABLE_TO_VERIFY, 'USERID');
    } finally {
      if (pending.current === controller) pending.current = null;
    }
    if (controller.signal.aborted) return;
    if (result.data) {
      let user;
      try {
        user = signIn(result.data.token);
      } catch {
        return fail(MSG_UNABLE_TO_VERIFY, 'USERID');
      }
      navigate(homeRoute(user.userType), { replace: true });
      return;
    }
    const envelope = isErrorEnvelope(result.error) ? result.error : null;
    if (envelope?.code === 'SIGNON_FAILED' || envelope?.code === 'VALIDATION') {
      // ADR-0007: the message belongs to fieldErrors[0], which gets the cursor.
      return fail(envelope.message, envelope.fieldErrors?.[0]?.field === 'password' ? 'PASSWD' : 'USERID');
    }
    fail(MSG_UNABLE_TO_VERIFY, 'USERID');
  }

  /** @cobol COSGN00C MAIN-PARA WHEN DFHPF3 → SEND-PLAIN-TEXT */
  function exit() {
    pending.current?.abort();
    signOut();
    setExited(true);
  }

  if (exited) {
    return (
      <main className={styles.plainText}>
        <p role="status">{THANK_YOU_MESSAGE.trimEnd()}</p>
        <button type="button" onClick={() => { setExited(false); setMessage(''); setPassword(''); }}>
          Sign on again
        </button>
      </main>
    );
  }

  return (
    <BmsScreen
      tranId={screen.tranId}
      program={screen.program}
      title={screen.title}
      onEnter={processEnterKey}
      enterLabel="Sign-on"
      pfKeys={[{ key: 'F3', label: 'Exit', action: exit }]}
      message={message}
      onInvalidKey={(m) => { setMessage(m); setErrorField(null); }}
    >
      <p className={styles.intro}>This is a Credit Card Demo Application for Mainframe Modernization</p>
      <p className={styles.intro}>Type your User ID and Password, then press ENTER:</p>
      <div className={styles.fields}>
        <BmsField ref={userIdRef} field={COSGN0A.fields.USERID} value={userId} onChange={setUserId} hint="(8 Char)" error={errorField === 'USERID'} />
        <BmsField ref={passwordRef} field={COSGN0A.fields.PASSWD} value={password} onChange={setPassword} hint="(8 Char)" error={errorField === 'PASSWD'} />
      </div>
    </BmsScreen>
  );
}
