package org.lwjgl.input;

public interface Controller {
	String getName();

	int getIndex();

	int getButtonCount();

	String getButtonName(int index);

	boolean isButtonPressed(int index);

	void poll();

	float getPovX();

	float getPovY();

	int getAxisCount();

	String getAxisName(int index);

	float getAxisValue(int index);

	float getXAxisValue();

	float getYAxisValue();
}
