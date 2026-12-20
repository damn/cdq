package org.lwjgl.input;

import org.lwjgl.LWJGLException;

public final class Controllers {
	private static boolean created;

	private Controllers() {
	}

	public static void create() throws LWJGLException {
		created = true;
	}

	public static Controller getController(int index) {
		return null;
	}

	public static int getControllerCount() {
		return 0;
	}

	public static void poll() {
	}

	public static boolean isCreated() {
		return created;
	}

	public static void destroy() {
		created = false;
	}
}
