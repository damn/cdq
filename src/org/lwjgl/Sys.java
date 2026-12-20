package org.lwjgl;

import java.awt.Toolkit;
import java.awt.datatransfer.DataFlavor;

import org.lwjgl.opengl.Display;

public final class Sys {
	private Sys() {
	}

	public static String getVersion() {
		return "3.4.3-compat";
	}

	public static void initialize() {
	}

	public static boolean is64Bit() {
		return true;
	}

	public static long getTimerResolution() {
		return 1000000000L;
	}

	public static long getTime() {
		return System.nanoTime();
	}

	public static void alert(String title, String message) {
		System.err.println(title + ": " + message);
	}

	public static boolean openURL(String url) {
		return false;
	}

	public static String getClipboard() {
		String glfw = Display.getClipboard();
		if (glfw != null) {
			return glfw;
		}
		try {
			Object data = Toolkit.getDefaultToolkit().getSystemClipboard().getData(DataFlavor.stringFlavor);
			return data == null ? "" : data.toString();
		} catch (Throwable t) {
			return "";
		}
	}
}
