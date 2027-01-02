/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Operations on all bits of an array.
 *
 * <p>Atoms of {@code bytes} are among the hottest ones, and each of them gets
 * arrays of its own from {@link Dataized}. Thus, nothing is copied here:
 * the result takes the place of the first array.</p>
 *
 * @since 0.78.0
 */
final class Bits {

    /**
     * Ctor.
     */
    private Bits() {
    }

    /**
     * Turn every bit over.
     *
     * @param bytes The bytes, which change
     * @return The same array
     */
    static byte[] not(final byte[] bytes) {
        for (int index = 0; index < bytes.length; index += 1) {
            bytes[index] = (byte) ~bytes[index];
        }
        return bytes;
    }

    /**
     * Join two arrays with AND.
     *
     * @param first The first one, which changes
     * @param second The second one, of the same length
     * @return The first array
     */
    static byte[] and(final byte[] first, final byte[] second) {
        Bits.compare(first, second, "and");
        for (int index = 0; index < first.length; index += 1) {
            first[index] &= second[index];
        }
        return first;
    }

    /**
     * Join two arrays with OR.
     *
     * @param first The first one, which changes
     * @param second The second one, of the same length
     * @return The first array
     */
    static byte[] or(final byte[] first, final byte[] second) {
        Bits.compare(first, second, "or");
        for (int index = 0; index < first.length; index += 1) {
            first[index] |= second[index];
        }
        return first;
    }

    /**
     * Join two arrays with XOR.
     *
     * @param first The first one, which changes
     * @param second The second one, of the same length
     * @return The first array
     */
    static byte[] xor(final byte[] first, final byte[] second) {
        Bits.compare(first, second, "xor");
        for (int index = 0; index < first.length; index += 1) {
            first[index] ^= second[index];
        }
        return first;
    }

    /**
     * Shift all bits and fill the empty place with zeros.
     *
     * @param bytes The bytes, which change
     * @param bits How far to shift to the right, or to the left if it is negative
     * @return The same array
     */
    static byte[] shifted(final byte[] bytes, final int bits) {
        final long absolute = Math.abs((long) bits);
        final int mod = (int) (absolute % Byte.SIZE);
        final int offset = (int) (absolute / Byte.SIZE);
        if (bits < 0) {
            Bits.left(bytes, mod, offset);
        } else {
            Bits.right(bytes, mod, offset);
        }
        return bytes;
    }

    private static void compare(
        final byte[] first, final byte[] second, final String operation
    ) {
        if (first.length != second.length) {
            throw new ExFailure(
                "bytes.%s requires operands of the same length, got %d and %d",
                operation, first.length, second.length
            );
        }
    }

    private static void left(final byte[] bytes, final int mod, final int offset) {
        final byte carry = (byte) ((0x01 << mod) - 1);
        for (int index = 0; index < bytes.length; index += 1) {
            final int source = index + offset;
            if (source >= bytes.length) {
                bytes[index] = 0;
            } else {
                byte dst = (byte) (bytes[source] << mod);
                if (source + 1 < bytes.length) {
                    dst |= (byte) ((bytes[source + 1] & 0xFF) >>> (Byte.SIZE - mod) & carry);
                }
                bytes[index] = dst;
            }
        }
    }

    private static void right(final byte[] bytes, final int mod, final int offset) {
        final byte carry = (byte) (0xFF << (Byte.SIZE - mod));
        for (int index = bytes.length - 1; index >= 0; index -= 1) {
            final int source = index - offset;
            if (source < 0) {
                bytes[index] = 0;
            } else {
                byte dst = (byte) ((0xFF & bytes[source]) >>> mod);
                if (source - 1 >= 0) {
                    dst |= (byte) ((bytes[source - 1] & 0xFF) << (Byte.SIZE - mod) & carry);
                }
                bytes[index] = dst;
            }
        }
    }
}
