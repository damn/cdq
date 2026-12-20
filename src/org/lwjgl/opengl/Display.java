package org.lwjgl.opengl;

import java.awt.GraphicsEnvironment;
import java.nio.ByteBuffer;
import java.nio.DoubleBuffer;
import java.nio.IntBuffer;
import java.util.ArrayList;
import java.util.List;

import org.lwjgl.BufferUtils;
import org.lwjgl.LWJGLException;
import org.lwjgl.glfw.GLFW;
import org.lwjgl.glfw.GLFWCharCallback;
import org.lwjgl.glfw.GLFWCursorPosCallback;
import org.lwjgl.glfw.GLFWErrorCallback;
import org.lwjgl.glfw.GLFWImage;
import org.lwjgl.glfw.GLFWKeyCallback;
import org.lwjgl.glfw.GLFWMouseButtonCallback;
import org.lwjgl.glfw.GLFWScrollCallback;
import org.lwjgl.glfw.GLFWVidMode;
import org.lwjgl.input.Keyboard;
import org.lwjgl.input.Mouse;
import org.lwjgl.system.MemoryStack;

public final class Display {
	private static boolean glfwReady;
	private static long window;
	private static DisplayMode requestedMode = new DisplayMode(640, 480);
	private static DisplayMode currentMode = requestedMode;
	private static boolean fullscreen;
	private static boolean vsync;
	private static boolean closeRequested;
	private static String title = "Game";
	private static ByteBuffer[] pendingIcons;
	private static long lastSyncTime = System.nanoTime();

	private static GLFWErrorCallback errorCallback;
	private static GLFWKeyCallback keyCallback;
	private static GLFWCharCallback charCallback;
	private static GLFWMouseButtonCallback mouseButtonCallback;
	private static GLFWCursorPosCallback cursorPosCallback;
	private static GLFWScrollCallback scrollCallback;
	private static org.lwjgl.glfw.GLFWWindowCloseCallback closeCallback;

	private Display() {
	}

	public static synchronized void ensureGlfw() {
		if (glfwReady) {
			return;
		}
		errorCallback = GLFWErrorCallback.createPrint(System.err);
		GLFW.glfwSetErrorCallback(errorCallback);
		if (!GLFW.glfwInit()) {
			throw new IllegalStateException("Unable to initialize GLFW");
		}
		glfwReady = true;
	}

	public static DisplayMode[] getAvailableDisplayModes() throws LWJGLException {
		if (!glfwReady) {
			if (isMac()) {
				return new DisplayMode[] { new DisplayMode(1440, 900, 32, 60) };
			}
			return awtDisplayModes();
		}
		long monitor = GLFW.glfwGetPrimaryMonitor();
		GLFWVidMode.Buffer modes = GLFW.glfwGetVideoModes(monitor);
		if (modes == null) {
			throw new LWJGLException("No GLFW video modes available");
		}
		List unique = new ArrayList();
		for (int i = 0; i < modes.limit(); i++) {
			GLFWVidMode mode = modes.get(i);
			DisplayMode displayMode = new DisplayMode(mode.width(), mode.height(), mode.redBits() + mode.greenBits() + mode.blueBits(), mode.refreshRate());
			boolean seen = false;
			for (int j = 0; j < unique.size(); j++) {
				DisplayMode existing = (DisplayMode) unique.get(j);
				if (existing.getWidth() == displayMode.getWidth() && existing.getHeight() == displayMode.getHeight()) {
					seen = true;
					break;
				}
			}
			if (!seen) {
				unique.add(displayMode);
			}
		}
		return (DisplayMode[]) unique.toArray(new DisplayMode[unique.size()]);
	}

	public static DisplayMode getDesktopDisplayMode() {
		if (!glfwReady) {
			if (isMac()) {
				return new DisplayMode(1440, 900, 32, 60);
			}
			return awtDesktopDisplayMode();
		}
		GLFWVidMode mode = GLFW.glfwGetVideoMode(GLFW.glfwGetPrimaryMonitor());
		if (mode == null) {
			return new DisplayMode(1024, 768, 32, 60);
		}
		return new DisplayMode(mode.width(), mode.height(), mode.redBits() + mode.greenBits() + mode.blueBits(), mode.refreshRate());
	}

	private static DisplayMode[] awtDisplayModes() throws LWJGLException {
		try {
			java.awt.DisplayMode[] modes = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice().getDisplayModes();
			List unique = new ArrayList();
			for (int i = 0; i < modes.length; i++) {
				java.awt.DisplayMode mode = modes[i];
				int bpp = mode.getBitDepth();
				if (bpp == java.awt.DisplayMode.BIT_DEPTH_MULTI || bpp <= 0) {
					bpp = 32;
				}
				int freq = mode.getRefreshRate();
				if (freq == java.awt.DisplayMode.REFRESH_RATE_UNKNOWN || freq <= 0) {
					freq = 60;
				}
				DisplayMode displayMode = new DisplayMode(mode.getWidth(), mode.getHeight(), bpp, freq);
				boolean seen = false;
				for (int j = 0; j < unique.size(); j++) {
					DisplayMode existing = (DisplayMode) unique.get(j);
					if (existing.getWidth() == displayMode.getWidth() && existing.getHeight() == displayMode.getHeight()) {
						seen = true;
						break;
					}
				}
				if (!seen) {
					unique.add(displayMode);
				}
			}
			if (unique.isEmpty()) {
				unique.add(awtDesktopDisplayMode());
			}
			return (DisplayMode[]) unique.toArray(new DisplayMode[unique.size()]);
		} catch (Throwable t) {
			throw new LWJGLException("No AWT display modes available", t);
		}
	}

	private static DisplayMode awtDesktopDisplayMode() {
		try {
			java.awt.DisplayMode mode = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice().getDisplayMode();
			int bpp = mode.getBitDepth();
			if (bpp == java.awt.DisplayMode.BIT_DEPTH_MULTI || bpp <= 0) {
				bpp = 32;
			}
			int freq = mode.getRefreshRate();
			if (freq == java.awt.DisplayMode.REFRESH_RATE_UNKNOWN || freq <= 0) {
				freq = 60;
			}
			return new DisplayMode(mode.getWidth(), mode.getHeight(), bpp, freq);
		} catch (Throwable t) {
			return new DisplayMode(1024, 768, 32, 60);
		}
	}

	public static DisplayMode getDisplayMode() {
		if (window != 0L) {
			return currentMode;
		}
		if (requestedMode != null) {
			return requestedMode;
		}
		return getDesktopDisplayMode();
	}

	public static void setDisplayMode(DisplayMode mode) throws LWJGLException {
		requestedMode = mode;
		if (window != 0L) {
			applyMode();
		}
	}

	public static void setFullscreen(boolean fs) throws LWJGLException {
		fullscreen = fs;
		if (window != 0L) {
			applyMode();
		}
	}

	public static boolean isFullscreen() {
		return fullscreen;
	}

	public static void setTitle(String newTitle) {
		title = newTitle == null ? "" : newTitle;
		if (window != 0L) {
			GLFW.glfwSetWindowTitle(window, title);
		}
	}

	public static String getTitle() {
		return title;
	}

	public static void create() throws LWJGLException {
		create(new PixelFormat());
	}

	public static void create(PixelFormat format) throws LWJGLException {
		create(format, null);
	}

	public static void create(PixelFormat format, Drawable sharedDrawable) throws LWJGLException {
		ensureGlfw();
		if (window != 0L) {
			destroyWindowOnly();
		}

		GLFW.glfwDefaultWindowHints();
		GLFW.glfwWindowHint(GLFW.GLFW_VISIBLE, GLFW.GLFW_TRUE);
		GLFW.glfwWindowHint(GLFW.GLFW_RESIZABLE, GLFW.GLFW_FALSE);
		GLFW.glfwWindowHint(GLFW.GLFW_COCOA_RETINA_FRAMEBUFFER, GLFW.GLFW_FALSE);
		GLFW.glfwWindowHint(GLFW.GLFW_OPENGL_FORWARD_COMPAT, GLFW.GLFW_FALSE);
		if (isMac()) {
			GLFW.glfwWindowHint(GLFW.GLFW_CONTEXT_VERSION_MAJOR, 2);
			GLFW.glfwWindowHint(GLFW.GLFW_CONTEXT_VERSION_MINOR, 1);
			GLFW.glfwWindowHint(GLFW.GLFW_OPENGL_PROFILE, GLFW.GLFW_OPENGL_ANY_PROFILE);
		} else {
			GLFW.glfwWindowHint(GLFW.GLFW_OPENGL_PROFILE, GLFW.GLFW_OPENGL_COMPAT_PROFILE);
		}
		if (format != null) {
			if (format.getAlphaBits() > 0) {
				GLFW.glfwWindowHint(GLFW.GLFW_ALPHA_BITS, format.getAlphaBits());
			}
			if (format.getDepthBits() > 0) {
				GLFW.glfwWindowHint(GLFW.GLFW_DEPTH_BITS, format.getDepthBits());
			}
			if (format.getStencilBits() > 0) {
				GLFW.glfwWindowHint(GLFW.GLFW_STENCIL_BITS, format.getStencilBits());
			}
			if (format.getSamples() > 0) {
				GLFW.glfwWindowHint(GLFW.GLFW_SAMPLES, format.getSamples());
			}
		}

		int width = requestedMode.getWidth();
		int height = requestedMode.getHeight();
		long monitor = fullscreen ? GLFW.glfwGetPrimaryMonitor() : 0L;
		window = GLFW.glfwCreateWindow(width, height, title, monitor, 0L);
		if (window == 0L) {
			throw new LWJGLException("Failed to create the GLFW window");
		}

		GLFW.glfwMakeContextCurrent(window);
		GLFW.glfwSwapInterval(vsync ? 1 : 0);
		GL.createCapabilities();
		installCallbacks();
		Keyboard.create();
		Mouse.create();
		closeRequested = false;
		currentMode = new DisplayMode(width, height, 32, requestedMode.getFrequency());
		if (pendingIcons != null) {
			setIcon(pendingIcons);
		}
		updateMousePosition();
		GLFW.glfwShowWindow(window);
		GLFW.glfwFocusWindow(window);
	}

	public static boolean isCreated() {
		return window != 0L;
	}

	public static boolean isCloseRequested() {
		return closeRequested || (window != 0L && GLFW.glfwWindowShouldClose(window));
	}

	public static boolean isVisible() {
		return window != 0L && GLFW.glfwGetWindowAttrib(window, GLFW.GLFW_VISIBLE) == GLFW.GLFW_TRUE;
	}

	public static boolean isActive() {
		return window != 0L && GLFW.glfwGetWindowAttrib(window, GLFW.GLFW_FOCUSED) == GLFW.GLFW_TRUE;
	}

	public static void update() {
		if (window == 0L) {
			return;
		}
		GLFW.glfwPollEvents();
		updateMousePosition();
		GLFW.glfwSwapBuffers(window);
		if (GLFW.glfwWindowShouldClose(window)) {
			closeRequested = true;
		}
	}

	public static void processMessages() {
		if (window != 0L) {
			GLFW.glfwPollEvents();
			updateMousePosition();
		}
	}

	public static void sync(int fps) {
		if (fps <= 0) {
			return;
		}
		long period = 1000000000L / fps;
		long now = System.nanoTime();
		long sleep = period - (now - lastSyncTime);
		if (sleep > 0L) {
			try {
				Thread.sleep(sleep / 1000000L, (int) (sleep % 1000000L));
			} catch (InterruptedException ignored) {
			}
		}
		lastSyncTime = System.nanoTime();
	}

	public static void setVSyncEnabled(boolean enabled) {
		vsync = enabled;
		if (window != 0L) {
			GLFW.glfwSwapInterval(enabled ? 1 : 0);
		}
	}

	public static void setParent(java.awt.Canvas parent) throws LWJGLException {
		throw new LWJGLException("Embedded AWT canvases are not supported on the LWJGL 3 backend");
	}

	public static void makeCurrent() throws LWJGLException {
		if (window == 0L) {
			throw new LWJGLException("Display is not created");
		}
		GLFW.glfwMakeContextCurrent(window);
	}

	public static void destroy() {
		destroyWindowOnly();
		Keyboard.destroy();
		Mouse.destroy();
		closeRequested = false;
	}

	public static int setIcon(ByteBuffer[] buffers) {
		pendingIcons = buffers;
		if (window == 0L || buffers == null || buffers.length == 0) {
			return 0;
		}
		if (isMac()) {
			return 0;
		}
		try (MemoryStack stack = MemoryStack.stackPush()) {
			GLFWImage.Buffer icons = GLFWImage.malloc(buffers.length, stack);
			ByteBuffer[] copies = new ByteBuffer[buffers.length];
			for (int i = 0; i < buffers.length; i++) {
				ByteBuffer src = buffers[i].duplicate();
				src.rewind();
				int pixels = src.remaining() / 4;
				int size = (int) Math.round(Math.sqrt(pixels));
				if (size * size * 4 != src.remaining()) {
					size = 16;
					if (i == 1) {
						size = 32;
					}
				}
				copies[i] = BufferUtils.createByteBuffer(src.remaining());
				copies[i].put(src);
				copies[i].flip();
				icons.position(i);
				icons.width(size);
				icons.height(size);
				icons.pixels(copies[i]);
			}
			icons.position(0);
			GLFW.glfwSetWindowIcon(window, icons);
		} catch (Throwable t) {
			t.printStackTrace();
			return 0;
		}
		return buffers.length;
	}

	public static int getWidth() {
		return currentMode.getWidth();
	}

	public static int getHeight() {
		return currentMode.getHeight();
	}

	public static long getWindow() {
		return window;
	}

	public static String getClipboard() {
		if (window == 0L) {
			return null;
		}
		return GLFW.glfwGetClipboardString(window);
	}

	public static void updateMousePosition() {
		if (window == 0L) {
			return;
		}
		DoubleBuffer x = BufferUtils.createDoubleBuffer(1);
		DoubleBuffer y = BufferUtils.createDoubleBuffer(1);
		GLFW.glfwGetCursorPos(window, x, y);
		IntBuffer width = BufferUtils.createIntBuffer(1);
		IntBuffer height = BufferUtils.createIntBuffer(1);
		GLFW.glfwGetWindowSize(window, width, height);
		Mouse.setPositionFromGlfw(x.get(0), y.get(0), height.get(0));
	}

	private static void applyMode() throws LWJGLException {
		int width = requestedMode.getWidth();
		int height = requestedMode.getHeight();
		if (fullscreen) {
			GLFWVidMode desktop = GLFW.glfwGetVideoMode(GLFW.glfwGetPrimaryMonitor());
			int refresh = desktop == null ? 60 : desktop.refreshRate();
			GLFW.glfwSetWindowMonitor(window, GLFW.glfwGetPrimaryMonitor(), 0, 0, width, height, refresh);
		} else {
			GLFW.glfwSetWindowMonitor(window, 0L, 80, 80, width, height, 0);
		}
		currentMode = new DisplayMode(width, height, 32, requestedMode.getFrequency());
	}

	private static void installCallbacks() {
		keyCallback = new GLFWKeyCallback() {
			public void invoke(long win, int key, int scancode, int action, int mods) {
				Keyboard.onKey(key, action);
			}
		};
		charCallback = new GLFWCharCallback() {
			public void invoke(long win, int codepoint) {
				Keyboard.onChar(codepoint);
			}
		};
		mouseButtonCallback = new GLFWMouseButtonCallback() {
			public void invoke(long win, int button, int action, int mods) {
				Mouse.onButton(button, action);
			}
		};
		cursorPosCallback = new GLFWCursorPosCallback() {
			public void invoke(long win, double xpos, double ypos) {
				IntBuffer height = BufferUtils.createIntBuffer(1);
				IntBuffer width = BufferUtils.createIntBuffer(1);
				GLFW.glfwGetWindowSize(win, width, height);
				Mouse.setPositionFromGlfw(xpos, ypos, height.get(0));
			}
		};
		scrollCallback = new GLFWScrollCallback() {
			public void invoke(long win, double xoffset, double yoffset) {
				Mouse.onScroll(yoffset);
			}
		};
		GLFW.glfwSetKeyCallback(window, keyCallback);
		GLFW.glfwSetCharCallback(window, charCallback);
		GLFW.glfwSetMouseButtonCallback(window, mouseButtonCallback);
		GLFW.glfwSetCursorPosCallback(window, cursorPosCallback);
		GLFW.glfwSetScrollCallback(window, scrollCallback);
		closeCallback = new org.lwjgl.glfw.GLFWWindowCloseCallback() {
			public void invoke(long win) {
				closeRequested = true;
			}
		};
		GLFW.glfwSetWindowCloseCallback(window, closeCallback);
	}

	private static void destroyWindowOnly() {
		if (window != 0L) {
			GLFW.glfwDestroyWindow(window);
			window = 0L;
		}
		freeCallback(keyCallback);
		freeCallback(charCallback);
		freeCallback(mouseButtonCallback);
		freeCallback(cursorPosCallback);
		freeCallback(scrollCallback);
		freeCallback(closeCallback);
		keyCallback = null;
		charCallback = null;
		mouseButtonCallback = null;
		cursorPosCallback = null;
		scrollCallback = null;
		closeCallback = null;
	}

	private static void freeCallback(org.lwjgl.system.Callback callback) {
		if (callback != null) {
			callback.free();
		}
	}

	private static boolean isMac() {
		String os = System.getProperty("os.name", "");
		return os.startsWith("Mac") || os.startsWith("Darwin");
	}
}
