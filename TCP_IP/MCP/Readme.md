# MCP server demo

This application demonstrates [umcp.pas](../umcp.pas), a Model Context Protocol (MCP) server that provides tools to LLM clients via JSON-RPC over HTTP. It simulates a smart home whose devices can be listed and switched through MCP or by clicking their icons in the application.

![MCP smart home demo](preview.png)

## Features

- Visual smart home with rooms, lights and other simulated devices.
- List rooms, device IDs and current states as text and structured JSON.
- Switch individual devices on or off, with state changes shown in the application.
- Display active connections and the number of tool calls.

## MCP tools

| Tool | Arguments | Description |
| --- | --- | --- |
| `get_home_devices` | None | Returns all rooms and devices, including their IDs and current states. |
| `set_device_state` | `device_id` (string), `state` (boolean) | Turns a device on (`true`) or off (`false`). Use an ID returned by `get_home_devices`. |

## Dependencies

Build with Lazarus / Free Pascal. Apart from the standard Lazarus libraries, the demo only needs:

- [Lnet](https://github.com/almindor/lnet), including the `lnetvisual` package.
- Units included in this repository: [umcp.pas](../umcp.pas), [urest.pas](../urest.pas), [uJSON.pas](../../data_control/uJSON.pas) and [uncommenter.pas](../../data_control/uncommenter.pas).

No additional MCP library is required.

## Usage

1. Install the `lnetvisual` package in Lazarus and open [MCP_demo.lpi](MCP_demo.lpi).
2. If Lazarus reports missing units, correct the old `DatenSteuerung` paths in the project inspector to `../../data_control`. The unit search paths must include `..` and `../../data_control`.
3. Build and run the application. The server starts automatically on port `8000`.
4. Connect an MCP client supporting HTTP to `http://localhost:8000/mcp`.
5. Ask the client to list the home devices, then switch a device on or off. Devices can also be toggled directly in the application.

## Testing with VS Code

Start the demo locally and keep it running. Open a local workspace in VS Code with GitHub Copilot enabled.

### Copilot configuration

Create a `.mcp.json` file in the root of the workspace opened in VS Code:

```json
{
  "mcpServers": {
    "mcpHomeDemo": {
      "type": "http",
      "url": "http://localhost:8000/mcp",
      "tools": ["get_home_devices", "set_device_state"]
    }
  }
}
```

If the file already exists, add only the `mcpHomeDemo` entry to its `mcpServers` object instead of replacing the existing configuration.

### Existing VS Code configurations

For setups using the older, editor-managed `.vscode/mcp.json` format, use this configuration instead:

```json
{
  "servers": {
    "mcpHomeDemo": {
      "type": "http",
      "url": "http://localhost:8000/mcp"
    }
  }
}
```

Use only one of these configurations. The top-level keys differ: `mcpServers` in `.mcp.json`, but `servers` in `.vscode/mcp.json`. See the [VS Code MCP configuration reference](https://code.visualstudio.com/docs/agents/reference/mcp-configuration) for details.

### Try the tools

1. Open Copilot Chat and select a tool-capable agent session. For the native `.mcp.json` configuration, select **Copilot** as the session target.
2. Run **MCP: List Servers** from the Command Palette (`Ctrl+Shift+P`) and select `mcpHomeDemo`. Start or enable it if needed, and review any trust prompts for this local demo.
3. Make sure `get_home_devices` and `set_device_state` are available to the agent.
4. Ask: "Use mcpHomeDemo's get_home_devices tool to list all rooms and devices."
5. Then ask: "Use mcpHomeDemo's set_device_state tool to turn device 0_0 on." Review and approve the tool call when prompted.
6. Check the actual tool results in chat and the demo window: the kitchen ceiling light should turn on and the request counter should increase. Ask to turn the same device off to test the reverse action.

The HTTP configuration connects to the already running application; it does not launch the executable. If the connection fails, check that the demo is running on port `8000` and inspect the server output in VS Code. Use a local VS Code session for this example: in Remote SSH, WSL or a Dev Container, `localhost` may refer to a different environment.

## Limitations

This is a demo with simulated devices, not a connection to real smart home hardware. The MCP implementation currently supports initialization, tool listing and tool calls. Resources, prompts and tool list change notifications are not implemented.