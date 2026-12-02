import { clearToken, decodeToken, readToken, storeToken } from './token';
import { fakeToken } from '../test/tokens';

describe('session token', () => {
  it('decodes user id and type claims', () => {
    expect(decodeToken(fakeToken('ADMIN001', 'A'))).toMatchObject({ userId: 'ADMIN001', userType: 'A' });
  });

  it('rejects malformed tokens and unknown user types', () => {
    expect(decodeToken('nope')).toBeNull();
    expect(decodeToken(fakeToken('X', 'Z' as 'A'))).toBeNull();
  });

  it('drops expired tokens on read', () => {
    storeToken(fakeToken('USER0001', 'U', -10));
    expect(readToken()).toBeNull();
    expect(sessionStorage.length).toBe(0);
  });

  it('stores and clears', () => {
    const t = fakeToken('USER0001', 'U');
    storeToken(t);
    expect(readToken()).toBe(t);
    clearToken();
    expect(readToken()).toBeNull();
  });
});
