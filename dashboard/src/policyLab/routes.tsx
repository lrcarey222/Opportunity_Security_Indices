// Lab routes: internal prototypes with a place but no top-level tab (shell/modules.ts places 'lab' nowhere, so
// no tab is current). The view is a lazy chunk; this file is in the entry and imports nothing else from the lab.
//   /lab/policy-strength   Industrial Policy Strength prototype (PolicyLabView)
//   /lab/policy-module     Policy against strategy: pilot AIB Explorer module, sandbox for review (../policyModule)
//   /lab/cost-evidence     Published production costs against China, batteries and solar (../costLab)

import { Navigate, type RouteObject } from 'react-router';

const view = (load: () => Promise<{ default: React.ComponentType }>) => async () => ({ Component: (await load()).default });

export const labRoute: RouteObject = {
  path: 'lab',
  children: [
    { path: 'policy-strength', lazy: view(() => import('./PolicyLabView.tsx')) },
    { path: 'policy-module', lazy: view(() => import('../policyModule/PolicyModuleView.tsx')) },
    { path: 'cost-evidence', lazy: view(() => import('../costLab/CostLabView.tsx')) },
    { path: '*', element: <Navigate to="/lab/policy-strength" replace /> },
    { index: true, element: <Navigate to="/lab/policy-strength" replace /> },
  ],
};
