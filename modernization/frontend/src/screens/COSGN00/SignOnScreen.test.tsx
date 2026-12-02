import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { createMemoryRouter } from 'react-router-dom';
import { App } from '../../App';
import { routes } from '../../routes';
import { fakeToken } from '../../test/tokens';
import { MSG_ENTER_PASSWORD, MSG_ENTER_USER_ID, MSG_UNABLE_TO_VERIFY } from './SignOnScreen';

function renderAt(path = '/signon') {
  const router = createMemoryRouter(routes, { initialEntries: [path] });
  render(<App router={router} />);
  return router;
}

function mockFetch(status: number, body: unknown) {
  return vi.spyOn(globalThis, 'fetch').mockResolvedValue(
    new Response(JSON.stringify(body), { status, headers: { 'Content-Type': 'application/json' } }),
  );
}

afterEach(() => vi.restoreAllMocks());

describe('COSGN00C', () => {
  it('PROCESS-ENTER-KEY: user id first, then password', async () => {
    renderAt();
    await userEvent.keyboard('{Enter}');
    expect(screen.getByTestId('message-line')).toHaveTextContent(MSG_ENTER_USER_ID);
    expect(screen.getByLabelText('User ID')).toHaveFocus();
    await userEvent.type(screen.getByLabelText('User ID'), 'admin001{Enter}');
    expect(screen.getByTestId('message-line')).toHaveTextContent(MSG_ENTER_PASSWORD);
    expect(screen.getByLabelText('Password')).toHaveFocus();
  });

  it('READ-USER-SEC-FILE: upper-cases the user id (password as typed) and XCTLs admins to COADM01C', async () => {
    const fetch = mockFetch(200, { token: fakeToken('ADMIN001', 'A'), userId: 'ADMIN001', userType: 'A', expiresAt: '2030-01-01T00:00:00Z' });
    const router = renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'admin001');
    await userEvent.type(screen.getByLabelText('Password'), 'password{Enter}');
    await waitFor(() => expect(router.state.location.pathname).toBe('/admin'));
    const request = fetch.mock.calls[0]![0] as Request;
    expect(await request.json()).toEqual({ userId: 'ADMIN001', password: 'password' });
  });

  it('READ-USER-SEC-FILE: regular users go to COMEN01C', async () => {
    mockFetch(200, { token: fakeToken('USER0001', 'U'), userId: 'USER0001', userType: 'U', expiresAt: '2030-01-01T00:00:00Z' });
    const router = renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'password{Enter}');
    await waitFor(() => expect(router.state.location.pathname).toBe('/menu'));
  });

  it('READ-USER-SEC-FILE: wrong password puts the cursor on PASSWD', async () => {
    mockFetch(401, { status: 401, code: 'SIGNON_FAILED', message: 'Wrong Password. Try again ...', fieldErrors: [{ field: 'password', message: 'Wrong Password. Try again ...' }] });
    renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'bad{Enter}');
    expect(await screen.findByText('Wrong Password. Try again ...')).toBeInTheDocument();
    expect(screen.getByLabelText('Password')).toHaveFocus();
  });

  it('puts the cursor on the first field error', async () => {
    mockFetch(400, { status: 400, code: 'VALIDATION', message: 'Please enter User ID ...', fieldErrors: [{ field: 'userId', message: 'Please enter User ID ...' }, { field: 'password', message: 'Please enter Password ...' }] });
    renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'bad{Enter}');
    expect(await screen.findByText('Please enter User ID ...')).toBeInTheDocument();
    expect(screen.getByLabelText('User ID')).toHaveFocus();
  });

  it('READ-USER-SEC-FILE WHEN OTHER: unable to verify', async () => {
    vi.spyOn(globalThis, 'fetch').mockRejectedValue(new TypeError('network'));
    renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'x{Enter}');
    expect(await screen.findByText(MSG_UNABLE_TO_VERIFY)).toBeInTheDocument();
  });

  it('READ-USER-SEC-FILE: an unreadable token is treated as unable to verify', async () => {
    mockFetch(200, { token: 'not-a-jwt', userId: 'USER0001', userType: 'U', expiresAt: '2030-01-01T00:00:00Z' });
    renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'x{Enter}');
    expect(await screen.findByText(MSG_UNABLE_TO_VERIFY)).toBeInTheDocument();
  });

  it('MAIN-PARA: F3 sends the thank-you text, other keys are invalid', async () => {
    renderAt();
    await userEvent.keyboard('{F5}');
    expect(screen.getByTestId('message-line')).toHaveTextContent('Invalid key pressed. Please see below...');
    await userEvent.keyboard('{F3}');
    expect(screen.getByText('Thank you for using CardDemo application...')).toBeInTheDocument();
  });

  it('MAIN-PARA: F3 while a sign-on is pending cancels it', async () => {
    let resolve!: (r: Response) => void;
    vi.spyOn(globalThis, 'fetch').mockReturnValue(new Promise<Response>((r) => (resolve = r)));
    const router = renderAt();
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'x{Enter}');
    await userEvent.keyboard('{F3}');
    resolve(new Response(JSON.stringify({ token: fakeToken('USER0001', 'U'), userId: 'USER0001', userType: 'U', expiresAt: '2030-01-01T00:00:00Z' }), { status: 200, headers: { 'Content-Type': 'application/json' } }));
    await new Promise((r) => setTimeout(r, 20));
    expect(router.state.location.pathname).toBe('/signon');
    expect(sessionStorage.length).toBe(0);
    expect(screen.getByText('Thank you for using CardDemo application...')).toBeInTheDocument();
  });

  it('leaving the screen while a sign-on is pending cancels it', async () => {
    let resolve!: (r: Response) => void;
    const fetchSpy = vi.spyOn(globalThis, 'fetch').mockReturnValue(new Promise<Response>((r) => (resolve = r)));
    const { unmount } = render(<App router={createMemoryRouter(routes, { initialEntries: ['/signon'] })} />);
    await userEvent.type(screen.getByLabelText('User ID'), 'user0001');
    await userEvent.type(screen.getByLabelText('Password'), 'x{Enter}');
    expect(fetchSpy).toHaveBeenCalledOnce();
    const request = fetchSpy.mock.calls[0]?.[0] as Request;
    expect(request.signal.aborted).toBe(false);
    unmount();
    expect(request.signal.aborted).toBe(true);
    resolve(new Response(JSON.stringify({ token: fakeToken('USER0001', 'U'), userId: 'USER0001', userType: 'U', expiresAt: '2030-01-01T00:00:00Z' }), { status: 200, headers: { 'Content-Type': 'application/json' } }));
    await new Promise((r) => setTimeout(r, 20));
    expect(sessionStorage.length).toBe(0);
  });

  it('guards role-restricted routes', () => {
    sessionStorage.setItem('carddemo.session-token', fakeToken('USER0001', 'U'));
    const router = renderAt('/admin/users');
    expect(router.state.location.pathname).toBe('/menu');
  });
});
