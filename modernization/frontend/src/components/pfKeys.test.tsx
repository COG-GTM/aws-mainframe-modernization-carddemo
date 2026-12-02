import { fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { BmsScreen } from './BmsScreen';
import { INVALID_KEY_MESSAGE } from './pfKeys';

function setup(onEnter?: () => void) {
  const prev = vi.fn();
  const next = vi.fn();
  const back = vi.fn();
  const invalid = vi.fn();
  render(
    <BmsScreen
      tranId="CT00"
      program="COTRN00C"
      title="List Transactions"
      onEnter={onEnter}
      pfKeys={[
        { key: 'F3', label: 'Back', action: back },
        { key: 'F7', label: 'Backward', action: prev },
        { key: 'F8', label: 'Forward', action: next },
      ]}
      message=""
      onInvalidKey={invalid}
    >
      <input aria-label="Search" />
      <input aria-label="Other" readOnly />
    </BmsScreen>,
  );
  return { prev, next, back, invalid };
}

describe('PF keys (EVALUATE EIBAID)', () => {
  it('maps F3, F7 and F8 to their branches from the keyboard', () => {
    const { prev, next, back } = setup();
    fireEvent.keyDown(window, { key: 'F7' });
    fireEvent.keyDown(window, { key: 'F8' });
    fireEvent.keyDown(window, { key: 'F3' });
    expect(prev).toHaveBeenCalledOnce();
    expect(next).toHaveBeenCalledOnce();
    expect(back).toHaveBeenCalledOnce();
  });

  it('exposes the same keys as buttons', async () => {
    const { next } = setup();
    await userEvent.click(screen.getByRole('button', { name: /F8 Forward/ }));
    expect(next).toHaveBeenCalledOnce();
  });

  it('runs WHEN OTHER for an unbound key', () => {
    const { invalid } = setup();
    fireEvent.keyDown(window, { key: 'F5' });
    expect(invalid).toHaveBeenCalledWith(INVALID_KEY_MESSAGE);
  });

  it('submits ENTER from a field', async () => {
    const enter = vi.fn();
    setup(enter);
    await userEvent.type(screen.getByLabelText('Search'), 'x{Enter}');
    expect(enter).toHaveBeenCalledOnce();
  });

  it('runs ENTER when nothing has focus', () => {
    const onEnter = vi.fn();
    const { invalid } = setup(onEnter);
    fireEvent.keyDown(document.body, { key: 'Enter' });
    expect(onEnter).toHaveBeenCalledOnce();
    expect(invalid).not.toHaveBeenCalled();
  });

  it('runs WHEN OTHER for ENTER with no focus and no DFHENTER branch', () => {
    const { invalid } = setup();
    fireEvent.keyDown(document.body, { key: 'Enter' });
    expect(invalid).toHaveBeenCalledOnce();
  });

  it('treats ENTER as invalid when the program has no DFHENTER branch', async () => {
    const { invalid } = setup();
    await userEvent.type(screen.getByLabelText('Search'), '{Enter}');
    expect(invalid).toHaveBeenCalledWith(INVALID_KEY_MESSAGE);
  });
});
