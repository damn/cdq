package org.lwjgl.openal;

public class OpenALException extends RuntimeException {
	public OpenALException() {
		super();
	}

	public OpenALException(int errorCode) {
		super("OpenAL error: " + errorCode);
	}

	public OpenALException(String message) {
		super(message);
	}

	public OpenALException(String message, Throwable cause) {
		super(message, cause);
	}

	public OpenALException(Throwable cause) {
		super(cause);
	}
}
