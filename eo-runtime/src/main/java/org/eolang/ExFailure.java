/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.google.errorprone.annotations.FormatMethod;
import java.util.function.Supplier;

/**
 * A failure that ends the dataization of an object.
 *
 * <p>Its text is made only when somebody reads it. An atom turns the failure
 * into a terminator, which {@code recovered} may drop without reading.</p>
 *
 * @since 0.21
 */
public final class ExFailure extends RuntimeException {

    /**
     * Serialization identifier.
     */
    private static final long serialVersionUID = 1L;

    /**
     * What went wrong, an empty text if nobody knows.
     */
    private final transient Supplier<String> what;

    /**
     * Ctor.
     *
     * @param format What went wrong, for {@link String#format(String, Object...)}
     * @param args Arguments for it
     */
    @FormatMethod
    public ExFailure(final String format, final Object... args) {
        this(() -> String.format(format, args));
    }

    /**
     * Ctor.
     *
     * @param what What went wrong, an empty text if nobody knows
     */
    ExFailure(final Supplier<String> what) {
        super();
        this.what = what;
    }

    @Override
    public String getMessage() {
        final String text = this.reason();
        final String message;
        if (text.isEmpty()) {
            message = "The ⊥ object is a terminated computation and cannot be used";
        } else {
            message = text;
        }
        return message;
    }

    /**
     * What went wrong.
     *
     * @return The text, empty if nobody knows
     */
    String reason() {
        return this.what.get();
    }
}
