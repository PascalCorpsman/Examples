---
name: animation-editor
description: Connect to the standalone Animation Editor through MCP, inspect or reset animations, import PNG sprite sheets, configure angle ranges and frames, build OpenGL previews, and export .ani files to the client.
---

# Animation Editor

Use the MCP server for the standalone Animation Editor, not the animation dialog inside GFX Creator. GFX Creator exports PNG sprite sheets; the standalone editor packages them as `.ani` files.

## Connect

1. Discover `get_animation` and call it with `{}` before starting or rebuilding anything. Reuse a running instance. If it returns `ready: false`, wait for the editor to initialize and retry.
2. If the editor is not running, ask the user to start it with `-mcp` from the application directory: `./project1 -mcp` on Linux or `.\project1.exe -mcp` in Windows PowerShell.
3. The default endpoint is `http://127.0.0.1:8001/mcp`. If the user starts the editor with `-port <port>`, the VS Code MCP entry must use the same port. If the editor is running but the tool is unavailable, ask the user to connect or reconnect the matching server in VS Code. Do not start a second instance on an occupied port. Verify access with `get_animation` and use the live tool schema for any operation.

## Inspect the document

- `get_animation` is read-only. When ready, it reports `changed`, `angle_offset`, and ordered `ranges` with stored angle bounds, sheet dimensions when available, the subrectangle, alpha, and frame grid, offset, count, size, and timing.
- Range indices and frame offsets are zero-based. A derived range shares the texture of its `source_index`, the nearest preceding non-derived range. A `source_index` of `-1` means no such source exists.
- Call `get_animation` again after the user reports a manual change. The editor does not push change notifications. After a manual image load, read `sheet_width` and `sheet_height` from the target range rather than inferring them from the frame size.

## Reset and load a sheet

- `new_animation` with `{}` starts a blank animation unless the current one has unsaved edits. Pass `{"discard_unsaved_changes":true}` only after the user explicitly authorizes discarding those edits. The GUI's **File > New** asks for confirmation when there are unsaved edits.
- `import_sprite_sheet` accepts `index` (use `0` just after a reset) and `png_base64` (standard Base64 of the PNG bytes, without a URI prefix). The current limits are 4 MiB compressed and 16,777,216 pixels. A path cannot be substituted for bytes. Do not paste large payloads into model text; if the available client tools cannot pass the complete bytes, ask the user to load the PNG manually and then read the result with `get_animation`.
- An import updates the image pane, not the OpenGL preview. The initial subrectangle covers the whole sheet; the final frame grid and angle mapping are separate steps. Import targets a source range and currently refuses replacements that would affect derived ranges. Both mutation tools return updated state on success.

## Configure and preview angle ranges

- `configure_range` takes `index`, `frame_offset`, and `frame_count`. To set a source range's grid, supply both `frames_per_row` (columns) and `frames_per_col` (rows); render dimensions are recalculated from the subrectangle. Omit both grid fields to retain the current grid. A source change invalidates its and its derived ranges' preview data; a derived frame-window change invalidates only that range's preview data.
- `build_preview` takes `index` and creates OpenGL data for that range. Build the source before its derived ranges. The `preview_built` field reports whether OpenGL data exists, not whether it reflects subsequent manual edits. Rebuild after a manual change before judging the result.
- `append_derived_range` takes `frame_offset`. It appends a range using the preceding source's sheet, frame count, grid, and timing, and redistributes all angle ranges. Build the new range's preview separately.
- `set_angle_offset` takes `degrees` (−360 through 360) and changes the document offset, not the frame offset or the preview angle slider. Read back the resulting state after configuration or manual edits.
- Obtain the frame grid, frame windows, and angle mapping from the user or the sprite sheet's layout metadata. The PNG alone does not describe how frames map to angles.
- The preview angle slider and saving on the editor host are not available via MCP. Do not modify source files to work around missing editor tools or assume a path is accessible from another host.

## Export an `.ani` to the client

1. Call `export_animation` with `{}`. The result contains an `export_id`, total `byte_count`, `chunk_size` in decoded bytes, and a `suggested_filename`. This takes a snapshot without saving on the editor host or clearing unsaved changes.
2. Use a client that can consume the MCP results directly. Call `read_animation_export` with the ID and byte `offset` starting at zero. Decode each `data_base64` block separately, verify its ID, offset, and decoded `byte_count`, and advance by that decoded byte count. The last chunk can be shorter. Do not copy Base64 through model text.
3. Check the total length before writing to the user-selected client path. Do not overwrite without permission. Report success only after writing the complete `.ani`, not the JSON or the encoded blocks.

One snapshot of up to 32 MiB is available per server. A new export supersedes it, and reads expire five minutes after creation. If it expires or is superseded, restart from offset zero with a new ID; do not append data from a new snapshot to a partial download.
