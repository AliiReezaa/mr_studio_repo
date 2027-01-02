'use strict';
// t_p8_gw_3.js: Phase 8, F55: MR-APSS of a pair is ended in the middle.
const K = require('./gw_kill.js'), { P } = K;
P.B.run('t_p8_gw_3', { 'T-2282': 7 }, async (t) => {
  let a = await K.start(t), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part('T-2282', async () => { await K.pair(t, p, a); await K.killed(t, p, a, 'T-2282', 'mrapss', 'mrapss_start', 'apss', 20000); });
});
