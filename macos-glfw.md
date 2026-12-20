# macOS GLFW, AWT, and the resolution setup screen

Notes for later. The resolution setup screen is optional: the game can start without it.

## Current launch

On macOS, `game!` skips the Swing resolution screen and starts the game window at scale 3, windowed.

That screen still exists in `src/cdq/core.clj` as `resolution-setup-frame`. Windows and Linux still use it. The game itself does not depend on it.

macOS launch currently uses the default GLFW library and `-XstartOnFirstThread` (`project.clj`, `deps.edn` `:run`).

## Why the Swing screen and the game conflict on macOS

macOS requires Cocoa/AppKit windowing on the process first thread.

- GLFW expects that first thread for window creation and `glfwPollEvents`. LWJGL therefore wants `-XstartOnFirstThread`.
- AWT/Swing also binds to AppKit on that same first thread.

If both run in one process with the default GLFW build, they fight over AppKit. In this port that showed up as:

- the setup screen freezing or failing to close
- `glfwPollEvents` blocking forever
- a black game window, 0 FPS, custom cursor still visible

Hiding or disposing the Swing frame did not fix it. AWT stays initialized for the rest of the process. Even an AWT desktop-size query, with no visible setup window, was enough to start Java2D and freeze the GLFW loop.

LWJGL's documented position is that default GLFW windows and the GLFW event loop are incompatible with AWT/Swing or JavaFX on macOS.

## `glfw_async`

LWJGL 3.3.1 added a second macOS GLFW build, `libglfw_async.dylib`. This project's LWJGL 3.4.3 `natives-macos` jar already contains it, next to `libglfw.dylib`.

Enable it before any GLFW call:

```java
Configuration.GLFW_LIBRARY_NAME.set("glfw_async");
```

The matching system property is `org.lwjgl.glfw.libname=glfw_async`.

`glfw_async` sends Cocoa calls to the main thread and waits for them to finish. GLFW can then be called from another thread, and AWT can keep the AppKit thread.

LWJGL requirements:

- Initialize the other toolkit first, for example `Toolkit.getDefaultToolkit()`, before `glfwInit`.
- Do not use `-XstartOnFirstThread` with this mode, so AWT can own the first thread.

Official docs: [org.lwjgl.glfw](https://javadoc.lwjgl.org/org/lwjgl/glfw/package-summary.html), [LWJGL 3.3.1 notes](https://github.com/LWJGL/lwjgl3/blob/master/doc/notes/3.3.1.md).

### Advantages

- Same-process Swing resolution screen becomes possible on macOS.
- The JVM no longer needs `-XstartOnFirstThread`.
- Useful when the app must also run AWT, Swing, or JavaFX.

### Disadvantages

- GLFW Cocoa calls hop to the main thread and block until they return. That adds latency to `glfwPollEvents`, window creation, cursor changes, and similar calls.
- The game loop shares AppKit with Swing.
- Early `glfw_async` builds had real bugs: `glfwWaitEvents` not dispatched, `glfwSetInputMode` crashes, `dispatch_sync` deadlocks. Later LWJGL releases fixed several of those.
- Remaining reports are mostly about window resize: the window may stop redrawing while dragged, or the process can crash in native GL/Metal code. libGDX/Spine saw resize crashes with `glfw_async`. CDQ's game window is currently non-resizable, which avoids that case.

### Stability and recommendation

LWJGL still documents standard GLFW plus `-XstartOnFirstThread` as the normal macOS path. `glfw_async` is the escape hatch for apps that cannot live with that limitation.

For CDQ, `glfw_async` is a plausible later experiment if the old Swing screen should return in the same process. It is still a compatibility mode, with more moving parts than keeping the game on the first thread and leaving AWT out of that process.

## Other ways to keep a resolution picker

- Keep starting the game without the setup screen, as macOS does now.
- Show the Swing screen in a separate process, then start the game process with the chosen scale and `-XstartOnFirstThread`.
- Draw the picker with GLFW/Slick in the game process, with no AWT.
- Try `glfw_async` later if same-process Swing is worth the tradeoff.
