import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useState } from 'react';
import { BmsField } from './BmsField';
import type { BmsField as Def } from '../bms/types';
import { COSGN0A, COTRN2A } from '../bms/generated';

function Harness({ field }: { field: Def }) {
  const [v, setV] = useState('');
  return <BmsField field={field} value={v} onChange={setV} />;
}

describe('BmsField (DFHMDF attributes)', () => {
  it('labels the input from the map caption and enforces LENGTH', async () => {
    render(<Harness field={COSGN0A.fields.USERID} />);
    const input = screen.getByLabelText('User ID');
    await userEvent.type(input, 'ADMIN0012345');
    expect(input).toHaveValue('ADMIN001');
    expect(input).toHaveAttribute('maxlength', '8');
  });

  it('masks DRK fields', () => {
    render(<Harness field={COSGN0A.fields.PASSWD} />);
    expect(screen.getByLabelText('Password')).toHaveAttribute('type', 'password');
  });

  it('filters non-numeric input on NUM fields', async () => {
    const field: Def = { ...COSGN0A.fields.USERID, name: 'AMT', label: 'Amount', numeric: true, length: 6 };
    render(<Harness field={field} />);
    await userEvent.type(screen.getByLabelText('Amount'), '1a2.b5-9');
    expect(screen.getByLabelText('Amount')).toHaveValue('12.5-9');
  });

  it('renders protected fields read-only and out of the tab order', () => {
    const field = COTRN2A.fields.ERRMSG;
    render(<BmsField field={field} value="x" onChange={() => {}} label="Message" />);
    const input = screen.getByLabelText('Message');
    expect(input).toHaveAttribute('readonly');
    expect(input).toHaveAttribute('tabindex', '-1');
  });
});
