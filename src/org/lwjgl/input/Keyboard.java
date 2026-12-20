package org.lwjgl.input;

import java.util.ArrayDeque;
import java.util.HashMap;
import java.util.Map;

import org.lwjgl.glfw.GLFW;

public final class Keyboard {
	public static final int KEYBOARD_SIZE = 256;

	public static final int KEY_NONE = 0x00;
	public static final int KEY_ESCAPE = 0x01;
	public static final int KEY_1 = 0x02;
	public static final int KEY_2 = 0x03;
	public static final int KEY_3 = 0x04;
	public static final int KEY_4 = 0x05;
	public static final int KEY_5 = 0x06;
	public static final int KEY_6 = 0x07;
	public static final int KEY_7 = 0x08;
	public static final int KEY_8 = 0x09;
	public static final int KEY_9 = 0x0A;
	public static final int KEY_0 = 0x0B;
	public static final int KEY_MINUS = 0x0C;
	public static final int KEY_EQUALS = 0x0D;
	public static final int KEY_BACK = 0x0E;
	public static final int KEY_TAB = 0x0F;
	public static final int KEY_Q = 0x10;
	public static final int KEY_W = 0x11;
	public static final int KEY_E = 0x12;
	public static final int KEY_R = 0x13;
	public static final int KEY_T = 0x14;
	public static final int KEY_Y = 0x15;
	public static final int KEY_U = 0x16;
	public static final int KEY_I = 0x17;
	public static final int KEY_O = 0x18;
	public static final int KEY_P = 0x19;
	public static final int KEY_LBRACKET = 0x1A;
	public static final int KEY_RBRACKET = 0x1B;
	public static final int KEY_RETURN = 0x1C;
	public static final int KEY_LCONTROL = 0x1D;
	public static final int KEY_A = 0x1E;
	public static final int KEY_S = 0x1F;
	public static final int KEY_D = 0x20;
	public static final int KEY_F = 0x21;
	public static final int KEY_G = 0x22;
	public static final int KEY_H = 0x23;
	public static final int KEY_J = 0x24;
	public static final int KEY_K = 0x25;
	public static final int KEY_L = 0x26;
	public static final int KEY_SEMICOLON = 0x27;
	public static final int KEY_APOSTROPHE = 0x28;
	public static final int KEY_GRAVE = 0x29;
	public static final int KEY_LSHIFT = 0x2A;
	public static final int KEY_BACKSLASH = 0x2B;
	public static final int KEY_Z = 0x2C;
	public static final int KEY_X = 0x2D;
	public static final int KEY_C = 0x2E;
	public static final int KEY_V = 0x2F;
	public static final int KEY_B = 0x30;
	public static final int KEY_N = 0x31;
	public static final int KEY_M = 0x32;
	public static final int KEY_COMMA = 0x33;
	public static final int KEY_PERIOD = 0x34;
	public static final int KEY_SLASH = 0x35;
	public static final int KEY_RSHIFT = 0x36;
	public static final int KEY_MULTIPLY = 0x37;
	public static final int KEY_LMENU = 0x38;
	public static final int KEY_SPACE = 0x39;
	public static final int KEY_CAPITAL = 0x3A;
	public static final int KEY_F1 = 0x3B;
	public static final int KEY_F2 = 0x3C;
	public static final int KEY_F3 = 0x3D;
	public static final int KEY_F4 = 0x3E;
	public static final int KEY_F5 = 0x3F;
	public static final int KEY_F6 = 0x40;
	public static final int KEY_F7 = 0x41;
	public static final int KEY_F8 = 0x42;
	public static final int KEY_F9 = 0x43;
	public static final int KEY_F10 = 0x44;
	public static final int KEY_NUMLOCK = 0x45;
	public static final int KEY_SCROLL = 0x46;
	public static final int KEY_NUMPAD7 = 0x47;
	public static final int KEY_NUMPAD8 = 0x48;
	public static final int KEY_NUMPAD9 = 0x49;
	public static final int KEY_SUBTRACT = 0x4A;
	public static final int KEY_NUMPAD4 = 0x4B;
	public static final int KEY_NUMPAD5 = 0x4C;
	public static final int KEY_NUMPAD6 = 0x4D;
	public static final int KEY_ADD = 0x4E;
	public static final int KEY_NUMPAD1 = 0x4F;
	public static final int KEY_NUMPAD2 = 0x50;
	public static final int KEY_NUMPAD3 = 0x51;
	public static final int KEY_NUMPAD0 = 0x52;
	public static final int KEY_DECIMAL = 0x53;
	public static final int KEY_F11 = 0x57;
	public static final int KEY_F12 = 0x58;
	public static final int KEY_F13 = 0x64;
	public static final int KEY_F14 = 0x65;
	public static final int KEY_F15 = 0x66;
	public static final int KEY_NUMPADENTER = 0x9C;
	public static final int KEY_RCONTROL = 0x9D;
	public static final int KEY_DIVIDE = 0xB5;
	public static final int KEY_SYSRQ = 0xB7;
	public static final int KEY_RMENU = 0xB8;
	public static final int KEY_PAUSE = 0xC5;
	public static final int KEY_HOME = 0xC7;
	public static final int KEY_UP = 0xC8;
	public static final int KEY_PRIOR = 0xC9;
	public static final int KEY_LEFT = 0xCB;
	public static final int KEY_RIGHT = 0xCD;
	public static final int KEY_END = 0xCF;
	public static final int KEY_DOWN = 0xD0;
	public static final int KEY_NEXT = 0xD1;
	public static final int KEY_INSERT = 0xD2;
	public static final int KEY_DELETE = 0xD3;
	public static final int KEY_LMETA = 0xDB;
	public static final int KEY_LWIN = 0xDB;
	public static final int KEY_RMETA = 0xDC;
	public static final int KEY_RWIN = 0xDC;
	public static final int KEY_APPS = 0xDD;

	private static final boolean[] down = new boolean[KEYBOARD_SIZE];
	private static final ArrayDeque events = new ArrayDeque();
	private static final Map glfwToKey = new HashMap();
	private static final Map keyNames = new HashMap();
	private static boolean created;
	private static boolean repeatEnabled;
	private static Event current;
	private static char pendingChar;

	static {
		map(GLFW.GLFW_KEY_ESCAPE, KEY_ESCAPE, "ESCAPE");
		map(GLFW.GLFW_KEY_1, KEY_1, "1");
		map(GLFW.GLFW_KEY_2, KEY_2, "2");
		map(GLFW.GLFW_KEY_3, KEY_3, "3");
		map(GLFW.GLFW_KEY_4, KEY_4, "4");
		map(GLFW.GLFW_KEY_5, KEY_5, "5");
		map(GLFW.GLFW_KEY_6, KEY_6, "6");
		map(GLFW.GLFW_KEY_7, KEY_7, "7");
		map(GLFW.GLFW_KEY_8, KEY_8, "8");
		map(GLFW.GLFW_KEY_9, KEY_9, "9");
		map(GLFW.GLFW_KEY_0, KEY_0, "0");
		map(GLFW.GLFW_KEY_MINUS, KEY_MINUS, "MINUS");
		map(GLFW.GLFW_KEY_EQUAL, KEY_EQUALS, "EQUALS");
		map(GLFW.GLFW_KEY_BACKSPACE, KEY_BACK, "BACK");
		map(GLFW.GLFW_KEY_TAB, KEY_TAB, "TAB");
		map(GLFW.GLFW_KEY_Q, KEY_Q, "Q");
		map(GLFW.GLFW_KEY_W, KEY_W, "W");
		map(GLFW.GLFW_KEY_E, KEY_E, "E");
		map(GLFW.GLFW_KEY_R, KEY_R, "R");
		map(GLFW.GLFW_KEY_T, KEY_T, "T");
		map(GLFW.GLFW_KEY_Y, KEY_Y, "Y");
		map(GLFW.GLFW_KEY_U, KEY_U, "U");
		map(GLFW.GLFW_KEY_I, KEY_I, "I");
		map(GLFW.GLFW_KEY_O, KEY_O, "O");
		map(GLFW.GLFW_KEY_P, KEY_P, "P");
		map(GLFW.GLFW_KEY_LEFT_BRACKET, KEY_LBRACKET, "LBRACKET");
		map(GLFW.GLFW_KEY_RIGHT_BRACKET, KEY_RBRACKET, "RBRACKET");
		map(GLFW.GLFW_KEY_ENTER, KEY_RETURN, "RETURN");
		map(GLFW.GLFW_KEY_LEFT_CONTROL, KEY_LCONTROL, "LCONTROL");
		map(GLFW.GLFW_KEY_A, KEY_A, "A");
		map(GLFW.GLFW_KEY_S, KEY_S, "S");
		map(GLFW.GLFW_KEY_D, KEY_D, "D");
		map(GLFW.GLFW_KEY_F, KEY_F, "F");
		map(GLFW.GLFW_KEY_G, KEY_G, "G");
		map(GLFW.GLFW_KEY_H, KEY_H, "H");
		map(GLFW.GLFW_KEY_J, KEY_J, "J");
		map(GLFW.GLFW_KEY_K, KEY_K, "K");
		map(GLFW.GLFW_KEY_L, KEY_L, "L");
		map(GLFW.GLFW_KEY_SEMICOLON, KEY_SEMICOLON, "SEMICOLON");
		map(GLFW.GLFW_KEY_APOSTROPHE, KEY_APOSTROPHE, "APOSTROPHE");
		map(GLFW.GLFW_KEY_GRAVE_ACCENT, KEY_GRAVE, "GRAVE");
		map(GLFW.GLFW_KEY_LEFT_SHIFT, KEY_LSHIFT, "LSHIFT");
		map(GLFW.GLFW_KEY_BACKSLASH, KEY_BACKSLASH, "BACKSLASH");
		map(GLFW.GLFW_KEY_Z, KEY_Z, "Z");
		map(GLFW.GLFW_KEY_X, KEY_X, "X");
		map(GLFW.GLFW_KEY_C, KEY_C, "C");
		map(GLFW.GLFW_KEY_V, KEY_V, "V");
		map(GLFW.GLFW_KEY_B, KEY_B, "B");
		map(GLFW.GLFW_KEY_N, KEY_N, "N");
		map(GLFW.GLFW_KEY_M, KEY_M, "M");
		map(GLFW.GLFW_KEY_COMMA, KEY_COMMA, "COMMA");
		map(GLFW.GLFW_KEY_PERIOD, KEY_PERIOD, "PERIOD");
		map(GLFW.GLFW_KEY_SLASH, KEY_SLASH, "SLASH");
		map(GLFW.GLFW_KEY_RIGHT_SHIFT, KEY_RSHIFT, "RSHIFT");
		map(GLFW.GLFW_KEY_KP_MULTIPLY, KEY_MULTIPLY, "MULTIPLY");
		map(GLFW.GLFW_KEY_LEFT_ALT, KEY_LMENU, "LMENU");
		map(GLFW.GLFW_KEY_SPACE, KEY_SPACE, "SPACE");
		map(GLFW.GLFW_KEY_CAPS_LOCK, KEY_CAPITAL, "CAPITAL");
		map(GLFW.GLFW_KEY_F1, KEY_F1, "F1");
		map(GLFW.GLFW_KEY_F2, KEY_F2, "F2");
		map(GLFW.GLFW_KEY_F3, KEY_F3, "F3");
		map(GLFW.GLFW_KEY_F4, KEY_F4, "F4");
		map(GLFW.GLFW_KEY_F5, KEY_F5, "F5");
		map(GLFW.GLFW_KEY_F6, KEY_F6, "F6");
		map(GLFW.GLFW_KEY_F7, KEY_F7, "F7");
		map(GLFW.GLFW_KEY_F8, KEY_F8, "F8");
		map(GLFW.GLFW_KEY_F9, KEY_F9, "F9");
		map(GLFW.GLFW_KEY_F10, KEY_F10, "F10");
		map(GLFW.GLFW_KEY_NUM_LOCK, KEY_NUMLOCK, "NUMLOCK");
		map(GLFW.GLFW_KEY_SCROLL_LOCK, KEY_SCROLL, "SCROLL");
		map(GLFW.GLFW_KEY_KP_7, KEY_NUMPAD7, "NUMPAD7");
		map(GLFW.GLFW_KEY_KP_8, KEY_NUMPAD8, "NUMPAD8");
		map(GLFW.GLFW_KEY_KP_9, KEY_NUMPAD9, "NUMPAD9");
		map(GLFW.GLFW_KEY_KP_SUBTRACT, KEY_SUBTRACT, "SUBTRACT");
		map(GLFW.GLFW_KEY_KP_4, KEY_NUMPAD4, "NUMPAD4");
		map(GLFW.GLFW_KEY_KP_5, KEY_NUMPAD5, "NUMPAD5");
		map(GLFW.GLFW_KEY_KP_6, KEY_NUMPAD6, "NUMPAD6");
		map(GLFW.GLFW_KEY_KP_ADD, KEY_ADD, "ADD");
		map(GLFW.GLFW_KEY_KP_1, KEY_NUMPAD1, "NUMPAD1");
		map(GLFW.GLFW_KEY_KP_2, KEY_NUMPAD2, "NUMPAD2");
		map(GLFW.GLFW_KEY_KP_3, KEY_NUMPAD3, "NUMPAD3");
		map(GLFW.GLFW_KEY_KP_0, KEY_NUMPAD0, "NUMPAD0");
		map(GLFW.GLFW_KEY_KP_DECIMAL, KEY_DECIMAL, "DECIMAL");
		map(GLFW.GLFW_KEY_F11, KEY_F11, "F11");
		map(GLFW.GLFW_KEY_F12, KEY_F12, "F12");
		map(GLFW.GLFW_KEY_F13, KEY_F13, "F13");
		map(GLFW.GLFW_KEY_F14, KEY_F14, "F14");
		map(GLFW.GLFW_KEY_F15, KEY_F15, "F15");
		map(GLFW.GLFW_KEY_KP_ENTER, KEY_NUMPADENTER, "NUMPADENTER");
		map(GLFW.GLFW_KEY_RIGHT_CONTROL, KEY_RCONTROL, "RCONTROL");
		map(GLFW.GLFW_KEY_KP_DIVIDE, KEY_DIVIDE, "DIVIDE");
		map(GLFW.GLFW_KEY_PRINT_SCREEN, KEY_SYSRQ, "SYSRQ");
		map(GLFW.GLFW_KEY_RIGHT_ALT, KEY_RMENU, "RMENU");
		map(GLFW.GLFW_KEY_PAUSE, KEY_PAUSE, "PAUSE");
		map(GLFW.GLFW_KEY_HOME, KEY_HOME, "HOME");
		map(GLFW.GLFW_KEY_UP, KEY_UP, "UP");
		map(GLFW.GLFW_KEY_PAGE_UP, KEY_PRIOR, "PRIOR");
		map(GLFW.GLFW_KEY_LEFT, KEY_LEFT, "LEFT");
		map(GLFW.GLFW_KEY_RIGHT, KEY_RIGHT, "RIGHT");
		map(GLFW.GLFW_KEY_END, KEY_END, "END");
		map(GLFW.GLFW_KEY_DOWN, KEY_DOWN, "DOWN");
		map(GLFW.GLFW_KEY_PAGE_DOWN, KEY_NEXT, "NEXT");
		map(GLFW.GLFW_KEY_INSERT, KEY_INSERT, "INSERT");
		map(GLFW.GLFW_KEY_DELETE, KEY_DELETE, "DELETE");
		map(GLFW.GLFW_KEY_LEFT_SUPER, KEY_LMETA, "LMETA");
		map(GLFW.GLFW_KEY_RIGHT_SUPER, KEY_RMETA, "RMETA");
		map(GLFW.GLFW_KEY_MENU, KEY_APPS, "APPS");
	}

	private Keyboard() {
	}

	private static void map(int glfwKey, int lwjglKey, String name) {
		glfwToKey.put(Integer.valueOf(glfwKey), Integer.valueOf(lwjglKey));
		keyNames.put(Integer.valueOf(lwjglKey), name);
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
		for (int i = 0; i < down.length; i++) {
			down[i] = false;
		}
	}

	public static void poll() {
	}

	public static boolean isKeyDown(int key) {
		return key >= 0 && key < down.length && down[key];
	}

	public static String getKeyName(int key) {
		String name = (String) keyNames.get(Integer.valueOf(key));
		return name == null ? "NONE" : name;
	}

	public static boolean next() {
		current = (Event) events.poll();
		return current != null;
	}

	public static int getEventKey() {
		return current == null ? KEY_NONE : current.key;
	}

	public static boolean getEventKeyState() {
		return current != null && current.pressed;
	}

	public static char getEventCharacter() {
		return current == null ? 0 : current.character;
	}

	public static void enableRepeatEvents(boolean enable) {
		repeatEnabled = enable;
	}

	public static boolean areRepeatEventsEnabled() {
		return repeatEnabled;
	}

	public static void onChar(int codepoint) {
		pendingChar = (char) codepoint;
		if (!events.isEmpty()) {
			Event last = (Event) events.peekLast();
			if (last.pressed && last.character == 0) {
				last.character = pendingChar;
			}
		}
	}

	public static void onKey(int glfwKey, int action) {
		Integer mapped = (Integer) glfwToKey.get(Integer.valueOf(glfwKey));
		if (mapped == null) {
			return;
		}
		int key = mapped.intValue();
		boolean pressed = action != GLFW.GLFW_RELEASE;
		if (action == GLFW.GLFW_REPEAT && !repeatEnabled) {
			return;
		}
		if (key >= 0 && key < down.length) {
			down[key] = pressed;
		}
		char character = 0;
		if (pressed) {
			character = pendingChar;
			pendingChar = 0;
		}
		events.add(new Event(key, pressed, character));
	}

	private static final class Event {
		final int key;
		final boolean pressed;
		char character;

		Event(int key, boolean pressed, char character) {
			this.key = key;
			this.pressed = pressed;
			this.character = character;
		}
	}
}
