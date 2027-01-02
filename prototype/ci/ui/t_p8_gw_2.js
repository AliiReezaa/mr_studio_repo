'use strict';
// t_p8_gw_2.js: Phase 8, F54: CAUSE of a pair is ended in the middle.
const K = require('./gw_kill.js'), { P } = K;
P.B.run('t_p8_gw_2', { 'T-2281': 7 }, async (t) => {
  let a = await K.start(t), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part('T-2281', async () => { await K.pair(t, p, a); await K.killed(t, p, a, 'T-2281', 'cause', 'cause_start', 'cause', 20000); });
});
