import { createContext, useContext } from 'react';
import type { SessionUser } from './token';

export interface AuthState {
  user: SessionUser | null;
  signIn: (token: string) => SessionUser;
  signOut: () => void;
}

export const AuthContext = createContext<AuthState | null>(null);

export function useAuth(): AuthState {
  const ctx = useContext(AuthContext);
  if (!ctx) throw new Error('useAuth must be used inside AuthProvider');
  return ctx;
}
