/** Unsigned test JWT with CardDemo claims (the browser never verifies signatures). */
export function fakeToken(sub: string, typ: 'A' | 'U', expSecondsFromNow = 3600): string {
  const enc = (o: object) => btoa(JSON.stringify(o)).replace(/=+$/, '').replace(/\+/g, '-').replace(/\//g, '_');
  return `${enc({ alg: 'none', typ: 'JWT' })}.${enc({ sub, typ, tv: 1, exp: Math.floor(Date.now() / 1000) + expSecondsFromNow })}.sig`;
}
