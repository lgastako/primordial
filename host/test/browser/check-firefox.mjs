// See check.mjs.

import { checkIn } from './check.mjs';
import { launch } from './firefox.mjs';

checkIn('Firefox', () => launch(process.env.FIREFOX));
