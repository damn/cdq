package org.lwjgl.opengl;

public final class PixelFormat {
	private final int bpp;
	private final int alpha;
	private final int depth;
	private final int stencil;
	private final int samples;

	public PixelFormat() {
		this(0, 8, 0, 0);
	}

	public PixelFormat(int alpha, int depth, int stencil) {
		this(0, alpha, depth, stencil);
	}

	public PixelFormat(int alpha, int depth, int stencil, int samples) {
		this(0, alpha, depth, stencil, samples);
	}

	public PixelFormat(int bpp, int alpha, int depth, int stencil, int samples) {
		this.bpp = bpp;
		this.alpha = alpha;
		this.depth = depth;
		this.stencil = stencil;
		this.samples = samples;
	}

	public PixelFormat(int bpp, int alpha, int depth, int stencil, int samples, int aux, int accumBpp, int accumAlpha, boolean stereo) {
		this(bpp, alpha, depth, stencil, samples);
	}

	public int getBitsPerPixel() {
		return bpp;
	}

	public int getAlphaBits() {
		return alpha;
	}

	public int getDepthBits() {
		return depth;
	}

	public int getStencilBits() {
		return stencil;
	}

	public int getSamples() {
		return samples;
	}
}
