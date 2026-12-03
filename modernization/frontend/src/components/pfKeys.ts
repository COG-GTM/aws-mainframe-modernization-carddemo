import { useEffect, useRef } from 'react';

/** 3270 attention keys a screen can bind. ENTER is the form submit; PF1-PF12 are F1-F12. */
export type PfKey = 'ENTER' | 'F1' | 'F2' | 'F3' | 'F4' | 'F5' | 'F6' | 'F7' | 'F8' | 'F9' | 'F10' | 'F11' | 'F12';

export interface PfKeyBinding {
  key: PfKey;
  label: string;
  action: () => void;
  disabled?: boolean;
}

/** CSMSG01Y CCDA-MSG-INVALID-KEY: what every program's `EVALUATE EIBAID ... WHEN OTHER` shows. */
export const INVALID_KEY_MESSAGE = 'Invalid key pressed. Please see below...';

const FUNCTION_KEY = /^F([1-9]|1[0-2])$/;

/**
 * Binds F1-F12 to the screen's `EVALUATE EIBAID` branches. An unbound function key runs `onInvalidKey`,
 * as `WHEN OTHER` does. ENTER inside the form is left to its submit; ENTER with no focus runs the ENTER binding.
 */
export function usePfKeys(bindings: readonly PfKeyBinding[], onInvalidKey?: () => void): void {
  const latest = useRef({ bindings, onInvalidKey });
  latest.current = { bindings, onInvalidKey };

  useEffect(() => {
    function onKeyDown(event: KeyboardEvent) {
      // ENTER with nothing focused still is an attention key; inside a field the form submit handles it.
      if (event.key === 'Enter' && !event.isComposing && (event.target === document.body || event.target === document.documentElement)) {
        event.preventDefault();
        const enter = latest.current.bindings.find((b) => b.key === 'ENTER');
        if (enter && !enter.disabled) enter.action();
        else latest.current.onInvalidKey?.();
        return;
      }
      if (!FUNCTION_KEY.test(event.key) || event.altKey || event.ctrlKey || event.metaKey) return;
      event.preventDefault();
      const binding = latest.current.bindings.find((b) => b.key === event.key);
      if (binding && !binding.disabled) binding.action();
      else latest.current.onInvalidKey?.();
    }
    window.addEventListener('keydown', onKeyDown);
    return () => window.removeEventListener('keydown', onKeyDown);
  }, []);
}
