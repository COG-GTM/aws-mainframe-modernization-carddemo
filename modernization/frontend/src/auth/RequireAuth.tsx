import { Navigate, Outlet, useLocation } from 'react-router-dom';
import { useAuth } from './context';
import { homeRoute } from './home';
import type { UserType } from './token';

/** Client-side guard only; roles are enforced by the services (ADR-0008). */
export function RequireAuth({ roles }: { roles: readonly UserType[] }) {
  const { user } = useAuth();
  const location = useLocation();
  if (!user) return <Navigate to="/signon" replace state={{ from: location.pathname }} />;
  if (!roles.includes(user.userType)) return <Navigate to={homeRoute(user.userType)} replace />;
  return <Outlet />;
}
