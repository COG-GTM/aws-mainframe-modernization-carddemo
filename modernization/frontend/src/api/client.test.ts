import { authMiddleware, setUnauthorizedHandler } from './client';
import { storeToken } from '../auth/token';
import { fakeToken } from '../test/tokens';

const call = (request: Request) =>
  authMiddleware.onRequest!({ request, schemaPath: '', params: {}, id: '1', options: {} as never }) as Request;

describe('authMiddleware', () => {
  it('adds the bearer token when signed on', () => {
    const t = fakeToken('USER0001', 'U');
    storeToken(t);
    expect(call(new Request('http://x/api/v1/menus/main')).headers.get('Authorization')).toBe(`Bearer ${t}`);
  });

  it('sends no header when signed off', () => {
    expect(call(new Request('http://x/api/v1/auth/signon')).headers.get('Authorization')).toBeNull();
  });

  it('signs out on 401 NOTAUTH', async () => {
    const handler = vi.fn();
    setUnauthorizedHandler(handler);
    const response = new Response(JSON.stringify({ status: 401, code: 'NOTAUTH', message: 'x' }), { status: 401 });
    await authMiddleware.onResponse!({ response, request: new Request('http://x'), schemaPath: '', params: {}, id: '1', options: {} as never });
    expect(handler).toHaveBeenCalledOnce();
  });
});
