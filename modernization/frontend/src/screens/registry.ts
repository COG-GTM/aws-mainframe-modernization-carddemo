import type { BmsMap } from '../bms/types';
import * as maps from '../bms/generated';
import type { UserType } from '../auth/token';

export interface ScreenDef {
  mapset: string;
  map: BmsMap;
  tranId: string;
  program: string;
  route: string;
  roles: readonly UserType[];
  title: string;
  /** Where the program's DFHPF3 branch XCTLs to (CDEMO-FROM-PROGRAM fallback). */
  back: string;
}

const USER_ROLES = ['U', 'A'] as const;
const ADMIN = ['A'] as const;

/** architecture.md section 7: screens → routes. Transaction ids are each program's WS-TRANID / LIT-THISTRANID. */
export const SCREENS: readonly ScreenDef[] = [
  { mapset: 'COSGN00', map: maps.COSGN0A, tranId: 'CC00', program: 'COSGN00C', route: '/signon', roles: [], title: 'Sign-on', back: '/signon' },
  { mapset: 'COMEN01', map: maps.COMEN1A, tranId: 'CM00', program: 'COMEN01C', route: '/menu', roles: USER_ROLES, title: 'Main Menu', back: '/signon' },
  { mapset: 'COADM01', map: maps.COADM1A, tranId: 'CA00', program: 'COADM01C', route: '/admin', roles: ADMIN, title: 'Admin Menu', back: '/signon' },
  { mapset: 'COACTVW', map: maps.CACTVWA, tranId: 'CAVW', program: 'COACTVWC', route: '/accounts/view', roles: USER_ROLES, title: 'View Account', back: '/menu' },
  { mapset: 'COACTUP', map: maps.CACTUPA, tranId: 'CAUP', program: 'COACTUPC', route: '/accounts/update', roles: USER_ROLES, title: 'Update Account', back: '/menu' },
  { mapset: 'COCRDLI', map: maps.CCRDLIA, tranId: 'CCLI', program: 'COCRDLIC', route: '/cards', roles: USER_ROLES, title: 'List Credit Cards', back: '/menu' },
  { mapset: 'COCRDSL', map: maps.CCRDSLA, tranId: 'CCDL', program: 'COCRDSLC', route: '/cards/view', roles: USER_ROLES, title: 'View Credit Card Detail', back: '/menu' },
  { mapset: 'COCRDUP', map: maps.CCRDUPA, tranId: 'CCUP', program: 'COCRDUPC', route: '/cards/update', roles: USER_ROLES, title: 'Update Credit Card Details', back: '/menu' },
  { mapset: 'COTRN00', map: maps.COTRN0A, tranId: 'CT00', program: 'COTRN00C', route: '/transactions', roles: USER_ROLES, title: 'List Transactions', back: '/menu' },
  { mapset: 'COTRN01', map: maps.COTRN1A, tranId: 'CT01', program: 'COTRN01C', route: '/transactions/view', roles: USER_ROLES, title: 'View Transaction', back: '/menu' },
  { mapset: 'COTRN02', map: maps.COTRN2A, tranId: 'CT02', program: 'COTRN02C', route: '/transactions/new', roles: USER_ROLES, title: 'Add Transaction', back: '/menu' },
  { mapset: 'CORPT00', map: maps.CORPT0A, tranId: 'CR00', program: 'CORPT00C', route: '/reports/transactions', roles: USER_ROLES, title: 'Transaction Reports', back: '/menu' },
  { mapset: 'COBIL00', map: maps.COBIL0A, tranId: 'CB00', program: 'COBIL00C', route: '/bill-payment', roles: USER_ROLES, title: 'Bill Payment', back: '/menu' },
  { mapset: 'COUSR00', map: maps.COUSR0A, tranId: 'CU00', program: 'COUSR00C', route: '/admin/users', roles: ADMIN, title: 'List Users', back: '/admin' },
  { mapset: 'COUSR01', map: maps.COUSR1A, tranId: 'CU01', program: 'COUSR01C', route: '/admin/users/new', roles: ADMIN, title: 'Add User', back: '/admin' },
  { mapset: 'COUSR02', map: maps.COUSR2A, tranId: 'CU02', program: 'COUSR02C', route: '/admin/users/update', roles: ADMIN, title: 'Update User', back: '/admin' },
  { mapset: 'COUSR03', map: maps.COUSR3A, tranId: 'CU03', program: 'COUSR03C', route: '/admin/users/delete', roles: ADMIN, title: 'Delete User', back: '/admin' },
];

export function screenFor(mapset: string): ScreenDef {
  const screen = SCREENS.find((s) => s.mapset === mapset);
  if (!screen) throw new Error(`No screen registered for mapset ${mapset}`);
  return screen;
}
