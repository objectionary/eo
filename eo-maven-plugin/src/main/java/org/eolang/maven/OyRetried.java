/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import java.io.IOException;
import java.time.Duration;
import org.cactoos.Input;
import org.cactoos.Scalar;
import org.cactoos.scalar.IoChecked;
import org.cactoos.scalar.Retry;

/**
 * Objectionary that tries again when its origin fails.
 *
 * <p>An objectionary on the network fails now and then: a server may be
 * busy, throttle the client, or keep it waiting for headers. Each check
 * and each download is tried a few times, with a pause between the
 * attempts. The pause is given from outside, so that a test may try
 * again at once instead of sleeping between attempts.</p>
 *
 * @since 0.64.0
 */
final class OyRetried implements Objectionary {

    /**
     * The origin.
     */
    private final Objectionary origin;

    /**
     * How many times to try, at most.
     */
    private final int attempts;

    /**
     * The pause between attempts.
     */
    private final Duration pause;

    /**
     * Ctor.
     *
     * @param origin The origin
     */
    OyRetried(final Objectionary origin) {
        this(origin, 3, Duration.ofSeconds(1L));
    }

    /**
     * The main constructor.
     *
     * @param origin The origin
     * @param attempts How many times to try, at most
     * @param pause The pause between attempts
     */
    OyRetried(final Objectionary origin, final int attempts, final Duration pause) {
        this.origin = origin;
        this.attempts = attempts;
        this.pause = pause;
    }

    @Override
    public Input get(final String name) throws IOException {
        final Input input = this.origin.get(name);
        return () -> this.retried(input::stream);
    }

    @Override
    public boolean contains(final String name) throws IOException {
        return this.retried(() -> this.origin.contains(name));
    }

    @Override
    public boolean isDirectory(final String name) throws IOException {
        return this.retried(() -> this.origin.isDirectory(name));
    }

    @Override
    public boolean isProgram(final String name) throws IOException {
        return this.retried(() -> this.origin.isProgram(name));
    }

    @Override
    public Iterable<String> children(final String pkg) throws IOException {
        return this.origin.children(pkg);
    }

    @Override
    public String toString() {
        return this.origin.toString();
    }

    private <T> T retried(final Scalar<T> action) throws IOException {
        return new IoChecked<>(new Retry<>(action, this.attempts, this.pause)).value();
    }
}
