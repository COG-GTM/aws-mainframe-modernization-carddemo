import { Navigate } from 'react-router-dom';
import { useAuth } from '../auth/context';
import { homeRoute } from '../auth/home';

/** Entry: TRANSID CC00 starts at COSGN00C; a live session resumes at its menu. */
export function Home() {
  const { user } = useAuth();
  return <Navigate to={user ? homeRoute(user.userType) : '/signon'} replace />;
}
