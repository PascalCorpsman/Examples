# Animation Editor

This application utilize uopengl_animation.pas to create .ani files which than can be loaded and used in OpenGL applications.

The editor can also be controlled by MCP (Model Context Protocol) clients; see [MCP support](#mcp-support).

![](preview.png)

## What is a .ani file?
A .ani file is the file container for a TOpenGL_Animation class. 

## What features has TOpenGL_Animation 
TOpenGL_Animation provides a "angle" dependant rendering of images (2D-Animation). If you for example want to write a game with a player character that is able to move into multiple directions. You need to provide a animation for "walk left", "walk right","walk up" and "walk down" (and maybe a lot more). Each animation could consist of multiple images which are typically rendered each after each in a looping order. TOpenGL_Animation collects all these capabilities into on single class. 

All you need to do is:
* create a instance of TOpenGL_Animation 
* load the preconfigured .ani file 
* call the .render function. 

All Timings and image loopings are automatically handled by TOpenGL_Animation.

# How to use Animation Editor
1. First you need the image that you want to create a animation of. Typically the image consists of a sequence of images copied together in a row and column style (each sub image need to have the same width and height, but it is not necessary to have the same count of subimages). This could look like the following image. <br>
![](example.png) <br>
Animation Editor supports .bmp and .png files. If you use the "animation uses transparency" flag. This means in .bmp images the color RGB(255,0,255) will be rendered fully transparent. If you want "soft" transparency you need to use .png files and its alpha channel.
2. Next you need to specify the grid of subimages per image. In case of the example there are 10 "Frames per row" and 8 "Frames per col". The Renderwith and Renderheight are automatically calculated.
3. Adjust the "Time per frame" value as needed.
4. Create as many sprites needed to render the animation (a sprite is a angle range). In the example image above there are 8 angle ranges, so there are 8 sprites needed. In order to save disk space, use the "derived" flag that shows up starting at the second sprites. All already entered values are now automatically "derived" into the new ceated sprite.
5. Set the Frameoffset and Framecount values for each sprite. In the Example Framecount is 10 for all sprites. By clicking with the left mouse button onto the correct position of the preview image the calculated subimage index is filled into the Frameoffset field. Repeat this steps for all sprites (by clicking with the right mouse button the Framecount value will be filles out, but keep in mind that there is a offset of 1 as index is 0 based so you need to add 1 by hand). <br>Here is how this looks like for sprite 8: <br>
![](example8.png) <br>
6. After setting up all needed parameters click the "Create OpenGL preview" button for each sprite (or save and reload the .ani file). In the preview area below you should now see your animation beeing rendered. By using the preview angle slider you should be able to see the "red" line rotating and the numbers beeing scrolled through.
7. When comparing the red arrow which is shown on the right side of the preview area, you see that there is one last step that needs to be done. Adjust the "Angle Offset" value from 0 to 22.5 (= (360 / 8) / 2) to get a better visual experience (to see why this is needed set the preview angle to 337 degree with and without the correction value and look what happens if you increase preview angle up to 359).
8. Store the .ani file and we are finished.

# MCP support

The standalone Animation Editor includes an optional MCP server using JSON-RPC over HTTP. Start the built application from its application directory and keep it running:

* Linux: `./project1 -mcp`
* Windows PowerShell: `.\project1.exe -mcp`

MCP is disabled by default. With `-mcp`, the server listens only on `127.0.0.1`, at `http://127.0.0.1:8001/mcp`. To choose another free port, add `-port <port>` (1-65535), for example `./project1 -mcp -port 8002`, and change the client's URL to match.

For VS Code Copilot, follow the [VS Code integration guide](VS_Code_Integration/README.md). The integration folder provides a ready-to-use MCP configuration and an `animation-editor` agent skill.

## Available tools

| Tool | Description |
| --- | --- |
| `get_animation` | Read editor readiness and the current animation settings. |
| `new_animation` | Reset the current animation, with an explicit option to discard unsaved changes. |
| `import_sprite_sheet` | Import a Base64-encoded PNG sprite sheet into a source range. |
| `configure_range` | Set the frame offset/count and optionally the source range's frame grid. |
| `append_derived_range` | Add a derived angle range sharing the preceding source texture. |
| `build_preview` | Build the OpenGL preview for a range. |
| `set_angle_offset` | Set the document's angle offset in degrees. |
| `export_animation` | Create an `.ani` snapshot and return its export metadata. |
| `read_animation_export` | Read the snapshot as Base64-encoded chunks. |

Call `get_animation` first; if it reports `ready: false`, wait for initialization and retry. Range indices and frame offsets are zero-based. Importing an image does not build the OpenGL preview: call `build_preview` for the source range before its derived ranges.

PNG import and `.ani` export require a client that transfers the encoded bytes directly. An MCP export does not save on the editor host or clear unsaved changes. Use the editor GUI to open existing `.ani` files, save locally or adjust the preview angle slider.
