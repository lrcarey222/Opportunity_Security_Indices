// Labels shared by the change notes, kept apart from their components so a page can import them without loading the
// notes' code (which is lazy: changes/lazy.tsx).

import { stageDisplay } from '../lib/stages.ts';

/** "Batteries · Cell Manufacturing" */
export const nodeLabel = (c: { tech: string; stage: string }): string => `${c.tech} · ${stageDisplay(c.stage)}`;
