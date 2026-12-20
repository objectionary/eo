/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;

/**
 * A data container.
 *
 * @since 0.1
 */
@FunctionalInterface
public interface Data {

    /**
     * Take the data.
     *
     * @return The data
     */
    byte[] delta();

    /**
     * Makes a {@link Phi} out of a primitive Java object, like {@link String} or {@link Integer}.
     *
     * <p>This is more convenient than making EOstring, then making EObytes fill it up with data,
     * and then injecting bytes to string.
     * This class is used in Java tests mostly for the sake of brevity.
     * In auto-generated Java code we do:
     * {@code
     * Phi bytes = Phi.Φ.take("bytes");
     * Phi attached = new PhApplication(bytes, 0, new byte[] {...});
     * Phi str = Phi.Φ.take("string");
     * Phi applied = new PhApplication(str, 0, attached);
     * return applied;
     * }</p>
     *
     * <p>It never needs a receiver: data becomes one of the root objects — a
     * number, a string, a bytes, a tuple — and every one of them takes its
     * receiver from the package that handed it out.</p>
     *
     * @since 0.1
     */
    final class ToPhi implements Phi {

        /**
         * Numeric formation, loaded once when a literal is dispatched.
         */
        private static final Phi NUMBER = new PhLazy(() -> Phi.Φ.take("number"));

        /**
         * Phi object.
         */
        private final Phi object;

        /**
         * Known numeric receiver, or NaN for other objects.
         */
        private final double value;

        /**
         * Ctor.
         *
         * <p>The Java type is checked here so that unsupported data is rejected
         * at once. A finite number builds its EO object graph when an attribute
         * or its structure is needed.</p>
         *
         * @param obj Data
         */
        public ToPhi(final Object obj) {
            this(obj, Data.ToPhi.numeric(obj));
        }

        /**
         * Ctor.
         *
         * @param obj Data
         * @param val Numeric value
         */
        private ToPhi(final Object obj, final double val) {
            this(Data.ToPhi.toPhi(obj, val), val);
        }

        /**
         * Ctor.
         *
         * @param phi Converted data
         * @param val Numeric value
         */
        private ToPhi(final Phi phi, final double val) {
            this.object = phi;
            this.value = val;
        }

        @Override
        public Phi copy() {
            return this.object.copy();
        }

        @Override
        public boolean needsRho() {
            return false;
        }

        @Override
        public Phi take(final String name) {
            final Phi taken;
            if (Double.isFinite(this.value) && !Thread.currentThread().isInterrupted()) {
                taken = Data.ToPhi.NUMBER.literal(this.value, name, () -> this.object.take(name));
            } else {
                taken = this.object.take(name);
            }
            return taken;
        }

        @Override
        public void put(final int pos, final Phi obj) {
            this.object.put(pos, obj);
        }

        @Override
        public void put(final String name, final Phi obj) {
            this.object.put(name, obj);
        }

        @Override
        public String locator() {
            return this.object.locator();
        }

        @Override
        public String forma() {
            return this.object.forma();
        }

        @Override
        public byte[] delta() {
            return this.object.delta();
        }

        @Override
        public Phi normalized() {
            return this.object.normalized();
        }

        @Override
        public String φTerm() {
            return this.object.φTerm();
        }

        private static double numeric(final Object obj) {
            final double val;
            if (obj instanceof Number number) {
                val = number.doubleValue();
            } else {
                val = Double.NaN;
            }
            return val;
        }

        private static Phi toPhi(final Object obj, final double value) {
            if (obj == null) {
                throw new IllegalArgumentException("Cannot convert null data to Phi");
            }
            Phi phi;
            if (obj instanceof Boolean) {
                if (obj.equals(true)) {
                    phi = Phi.Φ.take("true");
                } else {
                    phi = Phi.Φ.take("false");
                }
            } else if (obj instanceof Phi[] elements) {
                Phi tuple = Phi.Φ.take("tuple").take("empty");
                int length = 0;
                for (final Phi element : elements) {
                    length += 1;
                    final Phi cell = Phi.Φ.take("tuple");
                    cell.put(0, tuple);
                    cell.put(1, element);
                    cell.put(2, new Data.ToPhi(length));
                    tuple = cell;
                }
                phi = tuple;
            } else if (obj instanceof byte[] bytes) {
                phi = Phi.Φ.take("bytes");
                final byte[] frozen = Arrays.copyOf(bytes, bytes.length);
                phi.put(0, new PhDefault(frozen));
                phi = new PhApplication(phi, frozen);
            } else if (obj instanceof Number) {
                phi = Data.ToPhi.number(value);
            } else if (obj instanceof String text) {
                phi = Phi.Φ.take("string");
                final Phi bts = Phi.Φ.take("bytes");
                final byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
                bts.put(0, new PhDefault(bytes));
                phi.put(0, bts);
                phi = new PhApplication(phi, bytes);
            } else {
                throw new ExFailure(
                    "Unknown type of data: %s",
                    obj.getClass().getCanonicalName()
                );
            }
            return phi;
        }

        private static Phi number(final double value) {
            final Phi phi;
            if (Double.isNaN(value)) {
                phi = Phi.Φ.take("nan");
            } else if (value == Double.POSITIVE_INFINITY) {
                phi = Phi.Φ.take("pinf");
            } else if (value == Double.NEGATIVE_INFINITY) {
                phi = Phi.Φ.take("ninf");
            } else {
                phi = new PhApplication(
                    () -> {
                        final Phi num = Phi.Φ.take("number");
                        final Phi bts = Phi.Φ.take("bytes");
                        bts.put(0, new PhDefault(new BytesOf(value).take()));
                        num.put(0, bts);
                        return num;
                    },
                    () -> ByteBuffer.allocate(Double.BYTES).putDouble(value).array()
                );
            }
            return phi;
        }
    }
}
