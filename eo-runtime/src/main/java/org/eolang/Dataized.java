/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.StandardCharsets;

/**
 * Dataization, the way from an EO object to Java data.
 *
 * <p>It takes the bytes the computation ends with. If it ends with a terminator,
 * this is the place where the program finally fails.</p>
 *
 * @since 0.1
 */
public final class Dataized {

    /**
     * Ctor.
     */
    private Dataized() {
    }

    /**
     * Dataize the object to bytes.
     *
     * @param phi The object
     * @return The bytes
     */
    public static byte[] bytes(final Phi phi) {
        final Phi end = Normalized.phi(phi);
        if (!(end instanceof PhData data)) {
            throw ((PhTerminator) end).failure();
        }
        return data.bytes();
    }

    /**
     * Dataize the object to a number.
     *
     * @param phi The object
     * @return The number
     */
    public static double number(final Phi phi) {
        final byte[] bytes = Dataized.bytes(phi);
        if (bytes.length != Double.BYTES) {
            throw new ExFailure(
                "Can't make a number of %d bytes, exactly %d are required",
                bytes.length, Double.BYTES
            );
        }
        return ByteBuffer.wrap(bytes).getDouble();
    }

    /**
     * Dataize the object to a text.
     *
     * @param phi The object
     * @return The text
     */
    public static String text(final Phi phi) {
        final byte[] bytes = Dataized.bytes(phi);
        try {
            return StandardCharsets.UTF_8.newDecoder()
                .decode(ByteBuffer.wrap(bytes))
                .toString();
        } catch (final CharacterCodingException ex) {
            throw new ExFailure(
                "Can't make a text of %d bytes, they are not valid UTF-8", bytes.length
            );
        }
    }

    /**
     * Dataize the object to a boolean.
     *
     * @param phi The object
     * @return True if the byte is {@code FF-}, false if it is {@code 00-}
     */
    public static boolean bool(final Phi phi) {
        final byte[] bytes = Dataized.bytes(phi);
        if (bytes.length != 1) {
            throw new ExFailure(
                "Can't make a boolean of %d bytes, exactly 1 is required", bytes.length
            );
        }
        if (bytes[0] != 0 && bytes[0] != -1) {
            throw new ExFailure(
                "Can't make a boolean of the byte %02X-, only FF- and 00- are booleans",
                bytes[0]
            );
        }
        return bytes[0] == -1;
    }
}
