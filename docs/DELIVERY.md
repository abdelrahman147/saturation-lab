# Delivery: how we show the DDoS Saturation Lab

One app, three ways to open it. Use the first one on the day.

| Mode | How | Internet | Use it for |
|---|---|---|---|
| **Desktop app** (default) | double-click `Saturation Lab` (or `run_desktop.bat`) | not needed | the presentation |
| **Class website (LAN)** | `run_lan.bat` | same Wi-Fi only | Class battle on classmates' phones |
| **Public website** | `deploy/deploy_shinyapps.R` | yes | a link for the professor to open later |

## 0. Installer (any Windows PC, nothing else needed)

`dist\SaturationLab-Setup.exe` is one file that installs the lab on any Windows 10 or 11 PC. It carries its own copy of R and every package, so the PC needs no R, no internet and no admin rights.

1. Copy `SaturationLab-Setup.exe` to the PC (USB stick is fine) and double-click it.
2. Windows may say "Windows protected your PC", because the file is not code-signed. Click **More info > Run anyway**.
3. Click **Yes** to install. It unpacks for a minute or two, then asks whether to open the lab.
4. Start it later from the **Saturation Lab** icon on the Desktop or in the Start menu.

It installs into `%LOCALAPPDATA%\Programs\SaturationLab`. To remove it: Settings > Apps > Installed apps > DDoS Saturation Lab > Uninstall. To rebuild the installer after changing the app: `powershell -ExecutionPolicy Bypass -File installer\build_installer.ps1` (a few minutes; it uses IExpress, which ships with Windows).

## 1. Desktop app (offline, the default)

- Double-click **Saturation Lab** in the project folder. To get it on the Desktop, right-click `desktop\install_shortcut.ps1` and choose Run with PowerShell.
- A cream window with Boyle appears straight away, then the lab opens inside the same window. No browser bars, no console.
- Closing the window stops the app. Nothing is left running.
- It needs no internet. We checked every tab with all outside addresses blocked, fonts included (see "Offline proof" below).
- If R packages are missing (a new computer), the first start installs them and takes 5 to 15 minutes. Do this at home, not in the room.
- `run_desktop.bat` does the same with a console window, which is handy if something goes wrong. Logs are in `%LOCALAPPDATA%\SaturationLab\app-error.log`.
- `run_app.bat` is the old way: it opens a normal browser tab.

## 2. Class website on the LAN (the Class battle)

1. Connect the laptop and the phones to the same Wi-Fi (or turn on a phone hotspot and join it from the laptop).
2. Run `run_lan.bat`. It prints an address like `http://192.168.1.9:4321`.
3. Classmates type that address into their phone browser and join the battle.
4. The first time, Windows asks about the firewall. Click **Allow access** for private networks. If someone clicked Cancel, open Windows Security > Firewall > Allow an app, and tick Rscript for Private.
5. University and guest Wi-Fi often block device-to-device traffic. If phones cannot connect, use a phone hotspot.

The LAN site works with no internet too, as long as the devices can see each other.

## 3. Public website (shinyapps.io)

Do this once, ahead of time, from your own account. We never handle your token.

1. Make a free account at shinyapps.io. Open Account > Tokens > Show, and copy the `rsconnect::setAccountInfo(...)` line.
2. Run that line once in R. It saves the token on your computer.
3. Check what will be uploaded: `Rscript deploy/deploy_shinyapps.R --dry-run`
4. Deploy: `Rscript deploy/deploy_shinyapps.R`. The first build installs every package on the server and can take 10 minutes or more.

What is uploaded: `app.R`, `R/`, `www/`, `artifacts/lab.rds`, `data/`, `scripts/`, `README.md` and `renv.lock`. What is never uploaded: `.Renviron`, `.env*`, `tests/`, `docs/`, `desktop/`, `deploy/`, `cache/`, `outputs/` and scratch folders. The script stops if any of them gets into the list.

Limits to know about: the free plan sleeps when idle, so the first visit after a pause is slow, and it has a monthly hour cap. Open the link yourself five minutes before the professor does. We have not deployed it, so the first deploy may need a fix (most likely a package version on the server). Do it a day early.

### The AI key on the public site

- The key is **never** put in the files. The public site works without it: the analyst, the tutor and Ask-AI fall back to their offline answers.
- To turn AI on for the public site, set `ANTHROPIC_API_KEY` (or `LAB_LLM_BASE_URL`, `LAB_LLM_API_KEY`, `LAB_LLM_MODEL`) as an **environment variable on the shinyapps.io application**, in the dashboard (Applications > your app > Settings). If your dashboard does not show environment variables, run `Rscript deploy/deploy_shinyapps.R --ai-from-env` with the key set in your own R session; it is sent to the server's settings and not put in the upload. We could not check which of the two your plan offers.
- Anyone with the link can use the AI and spend your credit. Put a spending limit on the key, and remove it after the presentation.

## 4. Pre-flight checklist (presentation laptop)

Start **10 minutes early**.

- [ ] Plug in the charger. Close other apps. Turn off notifications.
- [ ] Double-click **Saturation Lab**. The splash shows, then the lab. Wait for the Home page.
- [ ] Open every tab once (Home, Course map, Study, Defend, Attack console, Live attack, AI analyst, Regression basics, Model lab, Classical toolkit, Diagnostics, Drivers, Little's law, Selection, Logistic, Research, Data). Each one draws its charts the first time it is opened, so do it now, not in front of the class.
- [ ] Press Play the attack replay once and check the Live attack tab moves.
- [ ] **AI key test (online only):** with the key set, open the AI analyst, ask "Why is the server slow right now?" and check the answer is labelled with the model name, not "offline". If it says offline, the key is missing or there is no internet. The app still works.
- [ ] **Airplane-mode test:** turn on airplane mode, close the app, start it again, open three tabs, ask the analyst a question. You should see the offline label and no errors. Then turn airplane mode off.
- [ ] If you will run the Class battle: run `run_lan.bat` once now, accept the firewall prompt, and open the printed address on your own phone.
- [ ] Keep `run_desktop.bat` on the Desktop too, as a fallback with a console.
- [ ] Have the public link open in a second browser tab as a last-resort backup.

## Offline proof

`tests/testthat/test-offline.R` repeats the checks:

```
Rscript -e 'testthat::test_file("tests/testthat/test-offline.R")'
LAB_OFFLINE_BROWSER=1 Rscript -e 'testthat::test_file("tests/testthat/test-offline.R")'   # also loads every tab in Edge with the internet blocked
```

- It scans `www/`, `R/` and `app.R` for any font, script, style or image loaded from a web address. Documentation links and the AI and web-search endpoints are allowed, because they are online-only by design.
- With `LAB_OFFLINE_BROWSER=1` it starts the app, opens each tab in headless Edge with every outside host blocked, and fails on any request that leaves localhost, any failed local request, any console error, or a font that does not load.
- It also checks that, with no AI key, the analyst, the tutor and Ask-AI answer offline.

If the scan fails after someone adds a font or a library, the message names the file and line.
