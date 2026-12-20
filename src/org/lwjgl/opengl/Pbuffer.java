package org.lwjgl.opengl;

import org.lwjgl.LWJGLException;

public final class Pbuffer implements Drawable {
	public static final int PBUFFER_SUPPORTED = 1;
	public static final int RENDER_TEXTURE_SUPPORTED = 2;
	public static final int FRONT_LEFT_BUFFER = 0;

	public Pbuffer(int width, int height, PixelFormat pixelFormat, Drawable sharedDrawable) throws LWJGLException {
		throw new LWJGLException("Pbuffers are not used on the LWJGL 3 backend");
	}

	public Pbuffer(int width, int height, PixelFormat pixelFormat, RenderTexture renderTexture, Drawable sharedDrawable) throws LWJGLException {
		throw new LWJGLException("Pbuffers are not used on the LWJGL 3 backend");
	}

	public static int getCapabilities() {
		return 0;
	}

	public boolean isBufferLost() {
		return false;
	}

	public void bindTexImage(int buffer) {
	}

	public void releaseTexImage(int buffer) {
	}

	public void makeCurrent() {
	}

	public void releaseContext() {
	}

	public boolean isCurrent() {
		return false;
	}

	public void destroy() {
	}
}
