package org.lwjgl.openal;

import org.lwjgl.LWJGLException;

public final class ALBackend {
	private static long device;
	private static long context;
	private static boolean created;

	private ALBackend() {
	}

	public static synchronized void create() throws LWJGLException {
		if (created) {
			return;
		}
		device = ALC10.alcOpenDevice((java.nio.ByteBuffer) null);
		if (device == 0L) {
			throw new LWJGLException("Failed to open the OpenAL device");
		}
		ALC.createCapabilities(device);
		context = ALC10.alcCreateContext(device, (java.nio.IntBuffer) null);
		if (context == 0L) {
			ALC10.alcCloseDevice(device);
			device = 0L;
			throw new LWJGLException("Failed to create the OpenAL context");
		}
		if (!ALC10.alcMakeContextCurrent(context)) {
			ALC10.alcDestroyContext(context);
			ALC10.alcCloseDevice(device);
			context = 0L;
			device = 0L;
			throw new LWJGLException("Failed to make the OpenAL context current");
		}
		AL.createCapabilities(ALC.getCapabilities());
		created = true;
	}

	public static synchronized void destroy() {
		if (!created) {
			return;
		}
		ALC10.alcMakeContextCurrent(0L);
		if (context != 0L) {
			ALC10.alcDestroyContext(context);
			context = 0L;
		}
		if (device != 0L) {
			ALC10.alcCloseDevice(device);
			device = 0L;
		}
		ALC.destroy();
		created = false;
	}

	public static boolean isCreated() {
		return created;
	}
}
