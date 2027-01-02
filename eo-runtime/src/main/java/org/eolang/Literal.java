/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;

/**
 * Literals, the way from Java data to an EO object.
 *
 * @since 0.78.0
 */
public final class Literal {

    /**
     * Ctor.
     */
    private Literal() {
    }

    /**
     * Make a number, which decorates bytes, which decorate raw data.
     *
     * @param value The value
     * @return The number
     */
    public static Phi number(final double value) {
        return Phi.Φ.take("number").with(
            0,
            Literal.bytes(ByteBuffer.allocate(Double.BYTES).putDouble(value).array())
        );
    }

    /**
     * Make a text, which decorates its bytes in UTF-8.
     *
     * @param value The value
     * @return The text
     */
    public static Phi text(final String value) {
        return Phi.Φ.take("string").with(
            0, Literal.bytes(value.getBytes(StandardCharsets.UTF_8))
        );
    }

    /**
     * Make bytes, which decorate raw data.
     *
     * @param data The data
     * @return The bytes
     */
    public static Phi bytes(final byte... data) {
        return Phi.Φ.take("bytes").with(0, new PhData(data));
    }

    /**
     * Make a boolean.
     *
     * @param value The value
     * @return The object {@code true} or the object {@code false}
     */
    public static Phi bool(final boolean value) {
        final Phi result;
        if (value) {
            result = Phi.Φ.take("true");
        } else {
            result = Phi.Φ.take("false");
        }
        return result;
    }
}
