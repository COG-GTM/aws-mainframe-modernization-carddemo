import type { UserType } from './token';

/** COSGN00C READ-USER-SEC-FILE: admins XCTL to COADM01C, everyone else to COMEN01C. */
export function homeRoute(userType: UserType): string {
  return userType === 'A' ? '/admin' : '/menu';
}
