package org.lwjgl.input;

import java.nio.ByteBuffer;
import java.nio.IntBuffer;

import org.lwjgl.BufferUtils;
import org.lwjgl.LWJGLException;
import org.lwjgl.glfw.GLFW;
import org.lwjgl.glfw.GLFWImage;
import org.lwjgl.opengl.Display;

public class Cursor {
	public static final int CURSOR_ONE_BIT_TRANSPARENCY = 1;
	public static final int CURSOR_8_BIT_ALPHA = 2;
	public static final int CURSOR_ANIMATION = 4;

	private final long handle;
	private final ByteBuffer pixels;

	public Cursor(int width, int height, int xHotspot, int yHotspot, int numImages, IntBuffer images, IntBuffer delays) throws LWJGLException {
		if (images == null) {
			throw new LWJGLException("Cursor image data is missing");
		}
		Display.ensureGlfw();
		this.pixels = BufferUtils.createByteBuffer(width * height * 4);
		IntBuffer src = images.duplicate();
		src.rewind();
		// CursorLoader stores OpenGL bottom-up rows; GLFW wants the top row first.
		for (int y = 0; y < height; y++) {
			int srcY = height - 1 - y;
			for (int x = 0; x < width; x++) {
				int index = srcY * width + x;
				int argb = index < src.remaining() ? src.get(index) : 0;
				pixels.put((byte) ((argb >> 16) & 0xFF));
				pixels.put((byte) ((argb >> 8) & 0xFF));
				pixels.put((byte) (argb & 0xFF));
				pixels.put((byte) ((argb >> 24) & 0xFF));
			}
		}
		pixels.flip();

		int glfwX = xHotspot;
		int glfwY = yHotspot;
		if (glfwX < 0) {
			glfwX = 0;
		}
		if (glfwY < 0) {
			glfwY = 0;
		}
		if (glfwX >= width) {
			glfwX = width - 1;
		}
		if (glfwY >= height) {
			glfwY = height - 1;
		}

		GLFWImage image = GLFWImage.malloc();
		try {
			image.set(width, height, pixels);
			this.handle = GLFW.glfwCreateCursor(image, glfwX, glfwY);
		} finally {
			image.free();
		}
		if (this.handle == 0L) {
			throw new LWJGLException("Failed to create GLFW cursor");
		}
	}

	public static int getMinCursorSize() {
		return 1;
	}

	public static int getMaxCursorSize() {
		return 256;
	}

	public static int getCapabilities() {
		return CURSOR_8_BIT_ALPHA;
	}

	long getHandle() {
		return handle;
	}

	public void destroy() {
		if (handle != 0L) {
			GLFW.glfwDestroyCursor(handle);
		}
	}
}
