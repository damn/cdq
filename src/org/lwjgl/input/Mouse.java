package org.lwjgl.input;

import java.util.ArrayDeque;

import org.lwjgl.LWJGLException;
import org.lwjgl.glfw.GLFW;
import org.lwjgl.opengl.Display;

public final class Mouse {
	private static final ArrayDeque events = new ArrayDeque();
	private static boolean created;
	private static boolean grabbed;
	private static Cursor currentCursor;
	private static int x;
	private static int y;
	private static int dx;
	private static int dy;
	private static int dwheel;
	private static final boolean[] buttons = new boolean[8];
	private static Event current;
	private static int lastGlfwX;
	private static int lastGlfwY;
	private static boolean hasLastPos;

	private Mouse() {
	}

	public static void create() {
		created = true;
	}

	public static boolean isCreated() {
		return created;
	}

	public static void destroy() {
		created = false;
		events.clear();
		current = null;
		grabbed = false;
		hasLastPos = false;
	}

	public static void poll() {
		Display.updateMousePosition();
	}

	public static boolean isButtonDown(int button) {
		return button >= 0 && button < buttons.length && buttons[button];
	}

	public static boolean next() {
		current = (Event) events.poll();
		return current != null;
	}

	public static int getEventButton() {
		return current == null ? -1 : current.button;
	}

	public static boolean getEventButtonState() {
		return current != null && current.pressed;
	}

	public static int getEventDX() {
		return current == null ? 0 : current.dx;
	}

	public static int getEventDY() {
		return current == null ? 0 : current.dy;
	}

	public static int getEventX() {
		return current == null ? x : current.x;
	}

	public static int getEventY() {
		return current == null ? y : current.y;
	}

	public static int getEventDWheel() {
		return current == null ? 0 : current.dwheel;
	}

	public static int getX() {
		return x;
	}

	public static int getY() {
		return y;
	}

	public static int getDX() {
		int value = dx;
		dx = 0;
		return value;
	}

	public static int getDY() {
		int value = dy;
		dy = 0;
		return value;
	}

	public static int getDWheel() {
		int value = dwheel;
		dwheel = 0;
		return value;
	}

	public static int getButtonCount() {
		return 3;
	}

	public static boolean hasWheel() {
		return true;
	}

	public static boolean isGrabbed() {
		return grabbed;
	}

	public static void setGrabbed(boolean grab) {
		grabbed = grab;
		long window = Display.getWindow();
		if (window != 0L) {
			GLFW.glfwSetInputMode(window, GLFW.GLFW_CURSOR, grab ? GLFW.GLFW_CURSOR_DISABLED : GLFW.GLFW_CURSOR_NORMAL);
		}
	}

	public static Cursor setNativeCursor(Cursor cursor) throws LWJGLException {
		Cursor previous = currentCursor;
		currentCursor = cursor;
		long window = Display.getWindow();
		if (window != 0L) {
			GLFW.glfwSetCursor(window, cursor == null ? 0L : cursor.getHandle());
		}
		return previous;
	}

	public static Cursor getNativeCursor() {
		return currentCursor;
	}

	public static void setPositionFromGlfw(double glfwX, double glfwY, int windowHeight) {
		int newX = (int) glfwX;
		int newY = windowHeight - (int) glfwY;
		int ndx = hasLastPos ? newX - x : 0;
		int ndy = hasLastPos ? newY - y : 0;
		x = newX;
		y = newY;
		dx += ndx;
		dy += ndy;
		lastGlfwX = (int) glfwX;
		lastGlfwY = (int) glfwY;
		hasLastPos = true;
		if (ndx != 0 || ndy != 0) {
			events.add(Event.move(x, y, ndx, ndy));
		}
	}

	public static void onButton(int button, int action) {
		boolean pressed = action != GLFW.GLFW_RELEASE;
		if (button >= 0 && button < buttons.length) {
			buttons[button] = pressed;
		}
		events.add(Event.button(button, pressed, x, y));
	}

	public static void onScroll(double yoffset) {
		int wheel = (int) Math.round(yoffset * 120.0);
		if (wheel == 0 && yoffset != 0.0) {
			wheel = yoffset > 0 ? 1 : -1;
		}
		dwheel += wheel;
		events.add(Event.wheel(x, y, wheel));
	}

	private static final class Event {
		final int button;
		final boolean pressed;
		final int x;
		final int y;
		final int dx;
		final int dy;
		final int dwheel;

		private Event(int button, boolean pressed, int x, int y, int dx, int dy, int dwheel) {
			this.button = button;
			this.pressed = pressed;
			this.x = x;
			this.y = y;
			this.dx = dx;
			this.dy = dy;
			this.dwheel = dwheel;
		}

		static Event button(int button, boolean pressed, int x, int y) {
			return new Event(button, pressed, x, y, 0, 0, 0);
		}

		static Event move(int x, int y, int dx, int dy) {
			return new Event(-1, false, x, y, dx, dy, 0);
		}

		static Event wheel(int x, int y, int dwheel) {
			return new Event(-1, false, x, y, 0, 0, dwheel);
		}
	}
}
