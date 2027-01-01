/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Raw bytes, which every dataization ends with.
 *
 * @since 0.78.0
 */
public final class PhData implements Phi {

    /**
     * The bytes.
     */
    private final byte[] bytes;

    /**
     * Ctor.
     *
     * @param bytes The bytes
     */
    public PhData(final byte[] bytes) {
        this.bytes = bytes.clone();
    }

    @Override
    public Phi take(final String name) {
        return PhTerminator.absent(this, "raw bytes", name);
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return Voids.refused(pos, "raw bytes");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return Voids.refused(name, "raw bytes");
    }

    @Override
    public Phi get() {
        return this;
    }

    /**
     * The bytes.
     *
     * @return A copy of them
     */
    byte[] bytes() {
        return this.bytes.clone();
    }
}
