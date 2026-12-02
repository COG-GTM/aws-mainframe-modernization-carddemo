/**
 * Session token storage (ADR-0005/0008): the COMMAREA's CDEMO-USER-ID and CDEMO-USER-TYPE become JWT claims.
 * The browser only decodes the claims to drive navigation; services verify the signature.
 */
export type UserType = 'A' | 'U';

export interface SessionUser {
  userId: string;
  userType: UserType;
  expiresAt: number;
}

const STORAGE_KEY = 'carddemo.session-token';

function decodeBase64Url(part: string): string {
  const base64 = part.replace(/-/g, '+').replace(/_/g, '/');
  const padded = base64 + '='.repeat((4 - (base64.length % 4)) % 4);
  return atob(padded);
}

export function decodeToken(token: string): SessionUser | null {
  const parts = token.split('.');
  if (parts.length !== 3 || !parts[1]) return null;
  try {
    const claims = JSON.parse(decodeBase64Url(parts[1])) as { sub?: unknown; typ?: unknown; exp?: unknown };
    if (typeof claims.sub !== 'string' || (claims.typ !== 'A' && claims.typ !== 'U') || typeof claims.exp !== 'number') {
      return null;
    }
    return { userId: claims.sub, userType: claims.typ, expiresAt: claims.exp * 1000 };
  } catch {
    return null;
  }
}

export function isExpired(user: SessionUser, now = Date.now()): boolean {
  return user.expiresAt <= now;
}

export function readToken(): string | null {
  const token = sessionStorage.getItem(STORAGE_KEY);
  if (!token) return null;
  const user = decodeToken(token);
  if (!user || isExpired(user)) {
    sessionStorage.removeItem(STORAGE_KEY);
    return null;
  }
  return token;
}

export function storeToken(token: string): void {
  sessionStorage.setItem(STORAGE_KEY, token);
}

export function clearToken(): void {
  sessionStorage.removeItem(STORAGE_KEY);
}
