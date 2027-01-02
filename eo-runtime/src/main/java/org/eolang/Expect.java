/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.StandardCharsets;

/**
 * What an atom expects of its arguments, and the failures it gives when they
 * are something else.
 *
 * <p>The subject says what the argument is, such as "the 'size' attribute",
 * and the message of a failure starts with it. If the argument is a terminated
 * computation, its own failure goes through untouched, because it knows better
 * what went wrong.</p>
 *
 * @since 0.41.0
 */
public final class Expect {

    /**
     * The biggest number below which a double still counts in whole steps.
     */
    private static final double EDGE = 9_007_199_254_740_992.0d;

    /**
     * Ctor.
     */
    private Expect() {
    }

    /**
     * A number.
     *
     * @param subject What the argument is, for the failure
     * @param phi The argument
     * @return The number
     */
    public static double number(final String subject, final Phi phi) {
        final byte[] bytes = Dataized.bytes(phi);
        if (bytes.length != Double.BYTES) {
            throw new ExFailure("%s must be a number", subject);
        }
        return ByteBuffer.wrap(bytes).getDouble();
    }

    /**
     * A text.
     *
     * @param subject What the argument is, for the failure
     * @param phi The argument
     * @return The text
     */
    public static String text(final String subject, final Phi phi) {
        final byte[] bytes = Dataized.bytes(phi);
        try {
            return StandardCharsets.UTF_8.newDecoder()
                .decode(ByteBuffer.wrap(bytes))
                .toString();
        } catch (final CharacterCodingException ex) {
            throw new ExFailure("%s must be a text", subject);
        }
    }

    /**
     * A whole number that fits into the {@code int} of Java and of C.
     *
     * @param subject What the argument is, for the failure
     * @param phi The argument
     * @return The number
     */
    public static int integer(final String subject, final Phi phi) {
        return Expect.integer(subject, Expect.number(subject, phi));
    }

    /**
     * A whole number that is not negative, such as a size or an offset.
     *
     * @param subject What the argument is, for the failure
     * @param phi The argument
     * @return The number
     */
    public static int natural(final String subject, final Phi phi) {
        return Expect.natural(subject, Expect.number(subject, phi));
    }

    /**
     * A handle that the operating system gave out, such as a socket.
     *
     * <p>A number that is not a whole one names no handle at all. If 2.5 was
     * turned into 2, it would be a handle of somebody else, and "nan" would be
     * zero, so they are refused (#8143). Past 2^53 the neighbours of a double
     * are more than one apart, so a handle read from there is not the one that
     * was written.</p>
     *
     * @param subject What the argument is, for the failure
     * @param phi The argument
     * @return The handle
     */
    public static long handle(final String subject, final Phi phi) {
        final double number = Expect.number(subject, phi);
        if (Double.isNaN(number) || Double.isInfinite(number)) {
            throw new ExFailure("%s (%s) must be finite", subject, number);
        }
        if (number % 1 != 0) {
            throw new ExFailure("%s (%s) must be an integer", subject, number);
        }
        if (Math.abs(number) > Expect.EDGE) {
            throw new ExFailure("%s (%s) must not exceed 2^53 in magnitude", subject, number);
        }
        return (long) number;
    }

    /**
     * A whole number that is not negative, when the number is known already.
     *
     * @param subject What the number is, for the failure
     * @param number The number
     * @return The same number
     */
    static int natural(final String subject, final double number) {
        final int whole = Expect.integer(subject, number);
        if (whole < 0) {
            throw new ExFailure("%s (%d) must be greater or equal to zero", subject, whole);
        }
        return whole;
    }

    private static int integer(final String subject, final double number) {
        if (number % 1 != 0) {
            throw new ExFailure("%s (%s) must be an integer", subject, number);
        }
        if (number < Integer.MIN_VALUE || number > Integer.MAX_VALUE) {
            throw new ExFailure("%s (%s) must fit into int range", subject, number);
        }
        return (int) number;
    }
}
