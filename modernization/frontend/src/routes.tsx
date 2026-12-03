import type { RouteObject } from 'react-router-dom';
import { RequireAuth } from './auth/RequireAuth';
import { Home } from './screens/Home';
import { SignOnScreen } from './screens/COSGN00/SignOnScreen';
import { PendingScreen } from './screens/PendingScreen';
import { SCREENS } from './screens/registry';

const protectedScreens = SCREENS.filter((s) => s.roles.length > 0);
const roleGroups = [...new Set(protectedScreens.map((s) => s.roles.join('')))];

export const routes: RouteObject[] = [
  { path: '/', element: <Home /> },
  { path: '/signon', element: <SignOnScreen /> },
  ...roleGroups.map((group) => ({
    element: <RequireAuth roles={protectedScreens.find((s) => s.roles.join('') === group)!.roles} />,
    children: protectedScreens
      .filter((s) => s.roles.join('') === group)
      .map((s) => ({ path: s.route, element: <PendingScreen key={s.mapset} screen={s} /> })),
  })),
  { path: '*', element: <Home /> },
];
