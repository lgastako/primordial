// See check.mjs.

import { checkIn } from './check.mjs';
import { launch } from './chromium.mjs';

checkIn('Chromium', () => launch(process.env.CHROMIUM));
