/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.util.Arrays;

/**
 * Bytes to be created from byte array only.
 *
 * @since 0.1.0
 */
@SuppressWarnings("PMD.GodClass")
final class BytesRaw implements Bytes {

    /**
     * Binary data.
     */
    private final byte[] data;

    /**
     * Ctor.
     *
     * @param data Data
     */
    BytesRaw(final byte[] data) {
        this.data = Arrays.copyOf(data, data.length);
    }

    @Override
    public Bytes not() {
        return new BytesOf(Bits.not(this.take()));
    }

    @Override
    public Bytes and(final Bytes other) {
        return new BytesOf(Bits.and(this.take(), other.take()));
    }

    @Override
    public Bytes or(final Bytes other) {
        return new BytesOf(Bits.or(this.take(), other.take()));
    }

    @Override
    public Bytes xor(final Bytes other) {
        return new BytesOf(Bits.xor(this.take(), other.take()));
    }

    @Override
    public Bytes shift(final int bits) {
        return new BytesOf(Bits.shifted(this.take(), bits));
    }

    @Override
    public Bytes sshift(final int bits) {
        if (bits < 0) {
            throw new ExFailure(
                "The left sshift (negative bits) is not yet supported"
            );
        }
        final byte[] bytes = this.shift(bits).take();
        if (bytes.length > 0 && this.take()[0] < 0) {
            for (int index = 0; index < bytes.length; index += 1) {
                final int zeros = BytesRaw.numberOfLeadingZeros(
                    bytes[index]
                );
                bytes[index] = (byte) (bytes[index] & 0xFF ^ (-1 << (Byte.SIZE - zeros)));
                if (zeros != Byte.SIZE) {
                    break;
                }
            }
        }
        return new BytesOf(bytes);
    }

    @Override
    public Double asNumber() {
        return this.asNumber(Double.class);
    }

    @Override
    public <T extends Number> T asNumber(final Class<T> type) {
        final byte[] ret = this.take();
        final Object res;
        final ByteBuffer buf = ByteBuffer.wrap(ret);
        if (Long.class.equals(type)) {
            res = BytesRaw.whenFit(buf, ret, Long.class, Long.BYTES).getLong();
        } else if (Integer.class.equals(type)) {
            res = BytesRaw.whenFit(buf, ret, Integer.class, Integer.BYTES).getInt();
        } else if (Double.class.equals(type)) {
            res = BytesRaw.whenFit(buf, ret, Double.class, Double.BYTES).getDouble();
        } else if (Short.class.equals(type)) {
            res = BytesRaw.whenFit(buf, ret, Short.class, Short.BYTES).getShort();
        } else {
            throw new ExFailure(
                "Can't convert %d bytes to \"%s\"",
                ret.length, type.getCanonicalName()
            );
        }
        return type.cast(res);
    }

    @Override
    public String asString() {
        final String result;
        if (this.data.length == 0) {
            result = "--";
        } else if (this.data.length == 1) {
            result = String.format("%02X-", this.data[0]);
        } else {
            final StringBuilder out = new StringBuilder(this.data.length * 3);
            for (final byte bte : this.data) {
                if (out.length() > 0) {
                    out.append('-');
                }
                out.append(String.format("%02X", bte));
            }
            result = out.toString();
        }
        return result;
    }

    @Override
    public byte[] take() {
        return Arrays.copyOf(this.data, this.data.length);
    }

    @Override
    public String toString() {
        return String.format("BytesOf{%s}", Arrays.toString(this.data));
    }

    @Override
    public boolean equals(final Object other) {
        final boolean result;
        if (this == other) {
            result = true;
        } else if (other instanceof Bytes bytes) {
            result = Arrays.equals(this.data, bytes.take());
        } else {
            result = false;
        }
        return result;
    }

    @Override
    public int hashCode() {
        return Arrays.hashCode(this.data);
    }

    private static byte numberOfLeadingZeros(final byte num) {
        final byte result;
        if (num == 0) {
            result = (byte) Byte.SIZE;
        } else if (num < 0) {
            result = (byte) 0;
        } else {
            int temp = num;
            int bts = Byte.SIZE - 1;
            if (temp >= 1 << 4) {
                bts -= 4;
                temp >>>= 4;
            }
            if (temp >= 1 << 2) {
                bts -= 2;
                temp >>>= 2;
            }
            result = (byte) (bts - (temp >>> 1));
        }
        return result;
    }

    private static ByteBuffer whenFit(
        final ByteBuffer buf, final byte[] bytes,
        final Class<?> type, final int expected
    ) {
        if (bytes.length != expected) {
            throw new ExFailure(
                "Can't convert %d bytes to %s, exactly %d bytes expected",
                bytes.length, type.getName(), expected
            );
        }
        return buf;
    }
}
