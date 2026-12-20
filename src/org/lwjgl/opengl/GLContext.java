package org.lwjgl.opengl;

public final class GLContext {
	private GLContext() {
	}

	public static GLCapabilities getCapabilities() {
		GLCapabilities caps = GL.getCapabilities();
		if (caps == null) {
			caps = GL.createCapabilities();
		}
		return caps;
	}
}
