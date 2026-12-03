import type { FormEvent, KeyboardEvent, ReactNode } from 'react';
import { MessageLine } from './MessageLine';
import { PfKeyBar } from './PfKeyBar';
import { INVALID_KEY_MESSAGE, usePfKeys, type PfKeyBinding } from './pfKeys';
import { ScreenHeader } from './ScreenHeader';
import styles from './Screen.module.css';

interface Props {
  tranId: string;
  program: string;
  title: string;
  /** ENTER (DFHENTER). Omit when the screen's EVALUATE EIBAID has no ENTER branch. */
  onEnter?: () => void;
  enterLabel?: string;
  pfKeys: readonly PfKeyBinding[];
  message: string;
  messageIsError?: boolean;
  /** Called with CCDA-MSG-INVALID-KEY when an unbound key is pressed (EVALUATE EIBAID WHEN OTHER). */
  onInvalidKey?: (message: string) => void;
  children?: ReactNode;
}

/** Layout shared by every BMS-derived screen: COTTL01Y header, map body, message line, PF-key bar. */
export function BmsScreen({ tranId, program, title, onEnter, enterLabel = 'Submit', pfKeys, message, messageIsError = true, onInvalidKey, children }: Props) {
  const bindings: PfKeyBinding[] = onEnter ? [{ key: 'ENTER', label: enterLabel, action: onEnter }, ...pfKeys] : [...pfKeys];
  usePfKeys(bindings, onInvalidKey ? () => onInvalidKey(INVALID_KEY_MESSAGE) : undefined);

  function submit(event: FormEvent) {
    event.preventDefault();
    if (onEnter) onEnter();
    else onInvalidKey?.(INVALID_KEY_MESSAGE);
  }

  // Implicit submission needs a submit button or a single field; screens without ENTER have neither.
  function onKeyDown(event: KeyboardEvent<HTMLFormElement>) {
    if (event.key !== 'Enter' || event.nativeEvent.isComposing || !(event.target instanceof HTMLInputElement)) return;
    event.preventDefault();
    event.currentTarget.requestSubmit();
  }

  return (
    <main className={styles.screen} data-program={program}>
      <ScreenHeader tranId={tranId} program={program} title={title} />
      <form className={styles.body} onSubmit={submit} onKeyDown={onKeyDown} noValidate>
        {children}
        <MessageLine message={message} error={messageIsError} />
        <PfKeyBar bindings={bindings} />
      </form>
    </main>
  );
}
