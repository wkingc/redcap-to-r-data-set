# Overview

This is the code used to create the tutorial at <a href="https://www.kingcopeland.com/redcap-to-r-data-set/" target="_blank">https://www.kingcopeland.com/redcap-to-r-data-set/</a>.

## Development container

With Docker running and the Dev Containers extension installed in VS Code,
open this folder and run **Dev Containers: Reopen in Container** from the
Command Palette. The container includes R 4.6.2 and Quarto 1.5.57. On creation,
it restores the packages in `renv.lock` into a container-local library.
The first restore can take several minutes while R compiles packages.
A Docker volume caches the compiled packages across rebuilds.

- **View HTML** — Right-click `index.html` or another HTML file in the
  Explorer and select **Show Preview** from Microsoft Live Preview.
- **Use Codex** — Open the Codex sidebar or run `codex` in the container
  terminal and sign in when prompted.
- **Rebuild the tutorial** — After package restoration finishes, run
  `sh render.sh` in the container terminal. This replaces `index.html`.
