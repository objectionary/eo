/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang.sys;

import org.eolang.ExFailure;
import org.eolang.Expect;
import org.eolang.Phi;

/**
 * A text that a C function can be given.
 *
 * <p>A C string ends at the first NUL byte, so text carrying one cannot
 * cross that boundary intact: the native side would silently read a
 * prefix of what EO handed over. Such text is refused here instead,
 * the way {@link Expect} refuses a size that no syscall could mean.</p>
 *
 * @since 0.57.0
 */
public final class Cstring {

    /**
     * What the text is, for the failure message.
     */
    private final String subject;

    /**
     * The object holding the text.
     */
    private final Phi origin;

    /**
     * Ctor.
     *
     * @param subject What the text is, for the failure message
     * @param phi The object holding the text
     */
    public Cstring(final String subject, final Phi phi) {
        this.subject = subject;
        this.origin = phi;
    }

    /**
     * Return it.
     *
     * @return The text
     */
    public String it() {
        final String text = Expect.text(this.subject, this.origin);
        if (text.indexOf('\0') >= 0) {
            throw new ExFailure(
                "%s (%s) must not contain the NUL character, since a C string ends there",
                this.subject, text
            );
        }
        return text;
    }
}
