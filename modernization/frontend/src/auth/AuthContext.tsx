import { useCallback, useEffect, useMemo, useState, type ReactNode } from 'react';
import { setUnauthorizedHandler } from '../api/client';
import { AuthContext } from './context';
import { clearToken, decodeToken, readToken, storeToken, type SessionUser } from './token';

export function AuthProvider({ children }: { children: ReactNode }) {
  const [user, setUser] = useState<SessionUser | null>(() => {
    const token = readToken();
    return token ? decodeToken(token) : null;
  });

  const signOut = useCallback(() => {
    clearToken();
    setUser(null);
  }, []);

  const signIn = useCallback((token: string) => {
    const decoded = decodeToken(token);
    if (!decoded) throw new Error('Malformed session token');
    storeToken(token);
    setUser(decoded);
    return decoded;
  }, []);

  useEffect(() => {
    setUnauthorizedHandler(signOut);
    return () => setUnauthorizedHandler(null);
  }, [signOut]);

  useEffect(() => {
    if (!user) return;
    const timer = window.setTimeout(signOut, Math.max(0, user.expiresAt - Date.now()));
    return () => window.clearTimeout(timer);
  }, [user, signOut]);

  const value = useMemo(() => ({ user, signIn, signOut }), [user, signIn, signOut]);
  return <AuthContext.Provider value={value}>{children}</AuthContext.Provider>;
}
