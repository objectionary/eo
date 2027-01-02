/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.lang.reflect.Method;
import java.util.Optional;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.junit.jupiter.api.extension.AfterEachCallback;
import org.junit.jupiter.api.extension.ExtensionContext;
import org.junit.jupiter.api.extension.InvocationInterceptor;
import org.junit.jupiter.api.extension.ReflectiveInvocationContext;

/**
 * A limit on the memory a single test may take.
 *
 * <p>A test that allocates more than the {@code eo.maxmem} bytes granted to
 * it is terminated and reported as skipped, in the same way
 * {@link Deadline} deals with a test that outlives {@code eo.deadline}.
 * Without it, one greedy test takes the whole heap down with it and the
 * build ends with {@code OutOfMemoryError} in a test that did nothing
 * wrong, on a line that says nothing about who ate the memory.</p>
 *
 * <p>The limit is the number of bytes the test allocates, counted the only
 * way a shared heap allows it to be counted per test - see
 * {@link Consumed}. It is read from the {@link Budget} of the test, and from
 * the {@code eo.maxmem} system property when the test has none. Both
 * understand the suffixes of {@code -Xmx}: {@code 1G}, {@code 512M},
 * {@code 65536K}, or plain bytes. An empty value, or a zero, means no
 * limit at all and no watching either.</p>
 *
 * <p>JUnit doesn't wait for the thread of a test that is out of time: it
 * interrupts the thread and goes on at once. So the end of each test is the
 * place where the threads of its body are waited for, and the next test
 * starts when they are gone.</p>
 *
 * <p>It lives among the classes of the runtime rather than among its tests,
 * because every test the transpiler makes out of an {@code .eo} file asks
 * for it, wherever that test is compiled (#9074).</p>
 *
 * @since 0.75.0
 */
public final class Maxmem implements InvocationInterceptor, AfterEachCallback {

    /**
     * Where the guard of a running test is kept.
     */
    private static final ExtensionContext.Namespace SPACE =
        ExtensionContext.Namespace.create(Maxmem.class);

    /**
     * What a valid value of the property looks like.
     */
    private static final Pattern SIZE = Pattern.compile("(\\d+)\\s*([kKmMgG]?)[bB]?");

    /**
     * What the refusal of a value that is not a size of a long says.
     */
    private static final String MISREAD =
        "Can't understand '%s' as the value of eo.maxmem, try '1G' or '512M'";

    /**
     * How many bytes a test without a {@link Budget} may allocate, zero if
     * there is no limit.
     */
    private static final long LIMIT = Maxmem.limit(System.getProperty("eo.maxmem"));

    /**
     * Ctor.
     */
    public Maxmem() {
        // nothing
    }

    @Override
    public void interceptTestMethod(final Invocation<Void> invocation,
        final ReflectiveInvocationContext<Method> context,
        final ExtensionContext extension) throws Throwable {
        Maxmem.watched(context, extension).through(invocation);
    }

    @Override
    public void interceptTestTemplateMethod(final Invocation<Void> invocation,
        final ReflectiveInvocationContext<Method> context,
        final ExtensionContext extension) throws Throwable {
        Maxmem.watched(context, extension).through(invocation);
    }

    @Override
    public void afterEach(final ExtensionContext extension) throws InterruptedException {
        final Watched watched = extension.getStore(Maxmem.SPACE).get(
            Watched.class, Watched.class
        );
        if (watched != null) {
            watched.join();
        }
    }

    /**
     * How many bytes a test may allocate.
     *
     * @param test The method of the test
     * @return What its {@link Budget} says, or what the property says
     */
    static long budget(final Method test) {
        return Optional.ofNullable(test.getAnnotation(Budget.class))
            .map(budget -> Maxmem.limit(budget.value()))
            .orElse(Maxmem.LIMIT);
    }

    /**
     * How many bytes the property stands for.
     *
     * @param text What the property says, may be NULL or empty
     * @return Bytes a test may allocate, zero if there is no limit
     */
    static long limit(final String text) {
        final String trimmed;
        if (text == null) {
            trimmed = "";
        } else {
            trimmed = text.trim();
        }
        final long bytes;
        if (trimmed.isEmpty()) {
            bytes = 0L;
        } else {
            final Matcher matcher = Maxmem.SIZE.matcher(trimmed);
            if (!matcher.matches()) {
                throw new IllegalArgumentException(String.format(Maxmem.MISREAD, trimmed));
            }
            try {
                bytes = Math.multiplyExact(
                    Long.parseLong(matcher.group(1)), Maxmem.scale(matcher.group(2))
                );
            } catch (final ArithmeticException | NumberFormatException ex) {
                throw new IllegalArgumentException(String.format(Maxmem.MISREAD, trimmed), ex);
            }
        }
        return bytes;
    }

    private static Watched watched(final ReflectiveInvocationContext<Method> context,
        final ExtensionContext extension) {
        final Watched watched = new Watched(Maxmem.budget(context.getExecutable()));
        extension.getStore(Maxmem.SPACE).put(Watched.class, watched);
        return watched;
    }

    private static long scale(final String suffix) {
        long scale = 1L;
        if (!suffix.isEmpty()) {
            final int power = 1 + "kmg".indexOf(
                Character.toLowerCase(suffix.charAt(0))
            );
            for (int idx = 0; idx < power; ++idx) {
                scale *= 1024L;
            }
        }
        return scale;
    }
}
