# Bundled fonts

MR Studio ships the two typefaces of its interface, so the window sends no request to an outside host for them (Round 119, I-165).

- Inter (https://github.com/rsms/inter), Copyright (c) 2016 The Inter Project Authors; licence: Inter-OFL.txt.
- JetBrains Mono (https://github.com/JetBrains/JetBrainsMono), Copyright 2020 The JetBrains Mono Project Authors; licence: JetBrainsMono-OFL.txt.

Both are under the SIL Open Font License, Version 1.1. The files are the woff2 files that Google Fonts served on 14 December 2026 for
https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@400;500&display=swap
(variable fonts, one file per character subset, used for every weight). Being variable fonts, the files hold every weight of
the family, not only the weights the interface uses; they are kept as served, so the window looks exactly as before. The font
versions are those written in each file's name table (Inter 4.001, git 66647c0bb; JetBrains Mono 2.211). fonts.css holds the rules of that stylesheet unchanged except
for the file addresses. The licence texts are those of the two projects' repositories on the same day.

| File | Font version (name table) and Google Fonts release | Source URL | SHA256 |
|---|---|---|---|
| inter-cyrillic-ext.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa2JL7W0Q5n-wU.woff2 | 5c1368cd7e58bef125af1148b03939442a276e2d030c1482bd4515bd85f09e00 |
| inter-cyrillic.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa0ZL7W0Q5n-wU.woff2 | b79dfca183e19e3577c90b4add05baa6a75716d5e58bf61af6630a7412f57602 |
| inter-greek-ext.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa2ZL7W0Q5n-wU.woff2 | 5f0b6a188c6e7e0be0dae66440ebf35e9d2bb44975c087ca94031d43a97dbdbc |
| inter-greek.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa1pL7W0Q5n-wU.woff2 | 1932849ebef7791733ea0d5c776682404405972ca981bb307652585224b8d3c0 |
| inter-latin-ext.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa25L7W0Q5n-wU.woff2 | 67278d9f80ca49fbd23c1be15a0e541eb8fd4480ef4b48a4594ee48cf181039b |
| inter-latin.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa1ZL7W0Q5nw.woff2 | b7d69bafd0704aab5f420a560e89d7d1d9794670d298c0f9c643313cc15fbe38 |
| inter-vietnamese.woff2 | Inter 4.001 (git 66647c0bb), Google Fonts v21 | https://fonts.gstatic.com/s/inter/v21/UcC73FwrK3iLTeHuS_nVMrMxCp50SjIa2pL7W0Q5n-wU.woff2 | aa031584c23259a29684cd3a10827d44864fbcf3e1d60752e967ae296752a0dc |
| jetbrains-mono-cyrillic-ext.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPx3cwgknk-6nFg.woff2 | 9343de2ca5d9549f792e7962375af8efb0f320c7643bfd36c884b5a30e5c396f |
| jetbrains-mono-cyrillic.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPxTcwgknk-6nFg.woff2 | 4995a9a43ac659ec32fcd8b463755cd6a07b31a6e6b3894a6a153b661cf490e2 |
| jetbrains-mono-greek.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPxPcwgknk-6nFg.woff2 | 49c3da6c9a2b279b0f1f860f5cfb1f5dc38d88a5c7be9c9b1837bbc4e3db6111 |
| jetbrains-mono-latin-ext.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPx7cwgknk-6nFg.woff2 | 9c38cb2d0d2d93c1ee6e21fa78db76f13ea7e15e15cc64214c7ca89b6aaa35c4 |
| jetbrains-mono-latin.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPxDcwgknk-4.woff2 | 2c32b9b3ee358c119e210f6f5195f9bd34894d78a785ff2e95d60e718e400af4 |
| jetbrains-mono-vietnamese.woff2 | JetBrains Mono 2.211, Google Fonts v24 | https://fonts.gstatic.com/s/jetbrainsmono/v24/tDbv2o-flEEny0FZhsfKu5WU4zr3E_BX0PnT8RD8yKwBNntkaToggR7BYRbKPx_cwgknk-6nFg.woff2 | d44eb1936043a56038eb02dd70b243f379bef65783f94ec12f277550720411f1 |
