import { expect, test, type Page } from '@playwright/test';

/**
 * Smoke: COSGN00C sign-on flow in a real browser. auth-service is stubbed at the network layer so the
 * test runs before the backend exists; the Compose e2e job serves the same build through nginx.
 */

function token(sub: string, typ: 'A' | 'U') {
  const enc = (o: object) => Buffer.from(JSON.stringify(o)).toString('base64url');
  return `${enc({ alg: 'none' })}.${enc({ sub, typ, tv: 1, exp: Math.floor(Date.now() / 1000) + 3600 })}.sig`;
}

async function stubSignon(page: Page) {
  await page.route('**/api/v1/auth/signon', async (route) => {
    const { userId, password } = route.request().postDataJSON() as { userId: string; password: string };
    // A migrated USRSEC row: auth-service compares it case-folded (ADR-0008).
    if (userId === 'ADMIN001' && password.toUpperCase() === 'PASSWORD') {
      await route.fulfill({ json: { token: token(userId, 'A'), userId, userType: 'A', expiresAt: '2030-01-01T00:00:00Z' } });
    } else {
      await route.fulfill({
        status: 401,
        contentType: 'application/problem+json',
        body: JSON.stringify({ status: 401, code: 'SIGNON_FAILED', message: 'Wrong Password. Try again ...', fieldErrors: [{ field: 'password', message: 'Wrong Password. Try again ...' }] }),
      });
    }
  });
}

test('COSGN00C sign-on: validation, PF keys, sign-on and F3 back out', async ({ page }) => {
  await stubSignon(page);
  await page.goto('/');
  await expect(page).toHaveURL(/\/signon$/);
  await expect(page.getByTestId('tran-id')).toHaveText('CC00');
  await expect(page.getByTestId('program')).toHaveText('COSGN00C');
  const userId = page.getByLabel('User ID');
  await expect(userId).toBeFocused();
  await expect(userId).toHaveAttribute('maxlength', '8');

  // PROCESS-ENTER-KEY edits, in COBOL order.
  await page.keyboard.press('Enter');
  await expect(page.getByTestId('message-line')).toHaveText('Please enter User ID ...');
  await userId.fill('admin001');
  await page.keyboard.press('Enter');
  await expect(page.getByTestId('message-line')).toHaveText('Please enter Password ...');
  await expect(page.getByLabel('Password')).toBeFocused();

  // EVALUATE EIBAID WHEN OTHER.
  await page.keyboard.press('F7');
  await expect(page.getByTestId('message-line')).toHaveText('Invalid key pressed. Please see below...');

  // READ-USER-SEC-FILE: wrong password, then an admin XCTLs to COADM01C.
  await page.getByLabel('Password').fill('nope');
  await page.getByRole('button', { name: /Sign-on/ }).click();
  await expect(page.getByTestId('message-line')).toHaveText('Wrong Password. Try again ...');
  await page.getByLabel('Password').fill('password');
  await page.keyboard.press('Enter');
  await expect(page).toHaveURL(/\/admin$/);
  await expect(page.getByTestId('program')).toHaveText('COADM01C');

  // COADM01C DFHPF3 returns to the sign-on screen and ends the session.
  await page.keyboard.press('F3');
  await expect(page).toHaveURL(/\/signon$/);
  await page.goto('/admin');
  await expect(page).toHaveURL(/\/signon$/);

  // COSGN00C DFHPF3: SEND-PLAIN-TEXT.
  await page.getByRole('button', { name: /F3 Exit/ }).click();
  await expect(page.getByText('Thank you for using CardDemo application...')).toBeVisible();
});
