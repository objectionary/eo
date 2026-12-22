/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Numbers of one dataization: objects made, attributes dispatched, and
 * atoms fired, by name, printed as one {@code name number} pair per line.
 *
 * <p>Once the outermost dataization of a thread succeeds, its numbers are
 * appended to the file, starting with {@code objects}. The dataizations its
 * atoms start add to the same numbers. Only {@link PhDefault} is counted as
 * an object, not its decorators.</p>
 *
 * @since 0.64.0
 * @todo #3489:60min Pass the counter to {@link PhDefault} through its
 *  constructors and let {@code to-java.xsl} generate them this way. Now it
 *  is found through the current thread, that is why neither the threads an
 *  atom starts nor the objects made before the dataization are counted.
 */
final class Tally {

    /**
     * Numbers of the dataization the current thread is busy with.
     */
    private static final ThreadLocal<Map<String, Long>> NUMBERS = new ThreadLocal<>();

    /**
     * Path of the file to append the numbers to, empty to count nothing.
     */
    private final String file;

    /**
     * Ctor.
     *
     * @param path Path of the file, empty to count nothing
     */
    Tally(final String path) {
        this.file = path;
    }

    /**
     * Dataize the object and append the numbers to the file.
     *
     * @param phi The object to dataize
     * @return The data
     */
    byte[] dataized(final Phi phi) {
        final byte[] data;
        if (this.file.isEmpty() || Tally.NUMBERS.get() != null) {
            data = phi.delta();
        } else {
            final Map<String, Long> numbers = new LinkedHashMap<>();
            numbers.put("objects", 0L);
            numbers.put("dispatches", 0L);
            Tally.NUMBERS.set(numbers);
            try {
                data = phi.delta();
            } finally {
                Tally.NUMBERS.remove();
            }
            this.append(numbers);
        }
        return data;
    }

    /**
     * Count one more event, if the current thread is being watched.
     *
     * @param event Name of the event, which is the forma for a fired atom
     */
    static void count(final String event) {
        final Map<String, Long> numbers = Tally.NUMBERS.get();
        if (numbers != null) {
            numbers.merge(event, 1L, Long::sum);
        }
    }

    private void append(final Map<String, Long> numbers) {
        try {
            Files.writeString(
                Paths.get(this.file),
                numbers.entrySet().stream()
                    .map(ent -> String.format("%s %d%n", ent.getKey(), ent.getValue()))
                    .collect(Collectors.joining()).replace("Φ.", "L_").replace('.', '_'),
                StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND
            );
        } catch (final IOException ex) {
            throw new UncheckedIOException(
                String.format("Failed to append the statistics to '%s'", this.file), ex
            );
        }
    }
}
