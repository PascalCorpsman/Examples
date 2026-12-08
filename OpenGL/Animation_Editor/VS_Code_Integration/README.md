# Animation Editor for VS Code

This folder connects VS Code Copilot to the standalone Animation Editor.
It contains the [MCP configuration](.vscode/mcp.json) and the
[Animation Editor agent skill](.github/skills/animation-editor/SKILL.md).

## Get started

1. Start a build of the Animation Editor with MCP support from its
   application directory. Run `./project1 -mcp` on Linux or
   `.\project1.exe -mcp` in Windows PowerShell. Keep the editor running.
   The default port is `8001`; if it is occupied, add `-port <port>`
   with a free port from `1` to `65535`.
2. Open this entire folder in VS Code, including the hidden `.vscode` and
   `.github` directories. If using an existing workspace, merge the server
   entry into its `.vscode/mcp.json` and copy the `animation-editor` skill folder
   into its `.github/skills/` directory.
3. Run **MCP: List Servers** in the VS Code Command Palette and start
   **Lokaler animation-editor Server**. The bundled URL is
   `http://127.0.0.1:8001/mcp`; change the port in the MCP configuration
   if you started the editor on a different port. The server listens only
   on loopback, so the bundled configuration assumes a local connection.
4. Start a new Copilot chat in Agent mode and try:
   `/animation-editor Inspect the current animation and summarize its angle ranges.`

## What MCP can do

Copilot can inspect or reset the current animation, import a PNG sprite
sheet, configure frame grids and windows, append derived angle ranges,
set the document's angle offset, and build OpenGL previews. Provide the
grid and angle mapping separately; they are not inferred from the PNG.

PNG import and `.ani` export require a client that can pass the complete
encoded data without copying it through chat. If the client cannot do
that, load the PNG or save the `.ani` in the editor itself. Use the
editor GUI to open an existing `.ani`, save on the editor host, or adjust
the preview angle slider. An MCP export delivers a snapshot to the
client; it does not save the editor document or clear unsaved changes.

## Connection troubleshooting

- If the editor reports **MCP server not started**, check whether another
  instance is already listening on the selected port. The application
  remains usable without MCP.
- If `get_animation` reports `ready: false`, wait for the editor to
  initialize and retry.
- `/mcp` accepts HTTP `POST`, not browser navigation (`GET` returns 405).
  The Animation Editor accepts requests without an `Origin` header and
  rejects requests with an `Origin` header (403).
