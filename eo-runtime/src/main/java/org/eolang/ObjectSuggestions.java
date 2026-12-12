/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.File;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Modifier;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.List;
import java.util.Optional;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Suggestions for a missing object on the Java classpath.
 *
 * @since 0.78.0
 */
final class ObjectSuggestions {

    /**
     * Class files in EO packages.
     */
    private static final Pattern CLASSES =
        Pattern.compile("org/eolang/(?:EO_[^/.]+/)*EO[^/.]+\\.class");

    /**
     * Escapes emitted by {@link Cleaned}.
     */
    private static final Pattern ESCAPES = Pattern.compile("\\$u(0[0-9A-F]{5}|10[0-9A-F]{4})");

    /**
     * Word separators in an EO name.
     */
    private final Pattern words = Pattern.compile("[.$-]");

    /**
     * Suffix for a lookup failure.
     *
     * @param fqn Missing object, including the global prefix
     * @return Formatted suggestions or an empty string
     */
    String forObject(final String fqn) {
        final String query = fqn.replaceFirst("^Φ\\.", "");
        final String leaf = query.substring(query.lastIndexOf('.') + 1);
        final List<String> terms = this.words.splitAsStream(query).toList();
        return Stream.of(System.getProperty("java.class.path", "").split(File.pathSeparator, -1))
            .flatMap(ObjectSuggestions::entries)
            .filter(entry -> ObjectSuggestions.CLASSES.matcher(entry).matches()).distinct()
            .map(ObjectSuggestions::object).flatMap(Optional::stream).sorted(
                Comparator.<String>comparingLong(
                    name -> -this.words.splitAsStream(name)
                        .distinct().filter(terms::contains).count()
                ).thenComparing(name -> !name.substring(name.lastIndexOf('.') + 1).contains(leaf))
                    .thenComparingInt(name -> ObjectSuggestions.distance(query, name))
                    .thenComparing(Comparator.naturalOrder())
            )
            .limit(5L).map(name -> String.format("%n  - %s", name))
            .reduce((first, next) -> first + next)
            .map(items -> String.format("%n%nDid you mean?%s", items))
            .orElse("");
    }

    private static Stream<String> entries(final String entry) {
        Stream<String> found = Stream.empty();
        try {
            final Path root = Path.of(entry);
            final Path pkg = root.resolve("org/eolang");
            if (Files.isDirectory(pkg)) {
                try (Stream<Path> files = Files.walk(pkg)) {
                    found = files.filter(Files::isRegularFile).map(root::relativize)
                        .map(path -> path.toString().replace(File.separatorChar, '/'))
                        .toList().stream();
                }
            } else if (Files.isRegularFile(root)) {
                try (JarFile jar = new JarFile(root.toFile())) {
                    found = jar.stream().map(JarEntry::getName).toList().stream();
                }
            }
        } catch (final IOException | UncheckedIOException
            | InvalidPathException | SecurityException ex) {
            System.getLogger(ObjectSuggestions.class.getName())
                .log(System.Logger.Level.DEBUG, String.format("Can't scan %s", entry), ex);
        }
        return found;
    }

    private static Optional<String> object(final String entry) {
        final String binary = entry.substring(0, entry.length() - 6).replace('/', '.');
        final int terminal = binary.lastIndexOf('.') + 1;
        final String name = ObjectSuggestions.ESCAPES.matcher(
            binary.substring("org.eolang.".length(), terminal).replaceAll("(^|\\.)EO_", "$1")
                .concat(binary.substring(terminal + 2)).replace('_', '-').replace('φ', '@')
        ).replaceAll(
            match -> Matcher.quoteReplacement(
                Character.toString(Integer.parseInt(match.group(1), 16))
            )
        ).replace("$EO", "$");
        Optional<String> result = Optional.empty();
        if (binary.equals(new JavaPath(name).toString())) {
            try {
                final Class<?> type = MethodHandles.lookup().findClass(binary);
                if (type.isAnnotationPresent(XmirObject.class) && Phi.class.isAssignableFrom(type)
                    && !Modifier.isAbstract(type.getModifiers())
                    && type.getConstructor().canAccess(null)) {
                    result = Optional.of(name);
                }
            } catch (final ReflectiveOperationException | LinkageError | SecurityException ex) {
                System.getLogger(ObjectSuggestions.class.getName())
                    .log(System.Logger.Level.DEBUG, String.format("Can't suggest %s", binary), ex);
            }
        }
        return result;
    }

    private static int distance(final String query, final String name) {
        final int[] row = new int[name.length() + 1];
        for (int col = 0; col < row.length; ++col) {
            row[col] = col;
        }
        for (int idx = 1; idx <= query.length(); ++idx) {
            int diagonal = row[0];
            row[0] = idx;
            for (int col = 1; col < row.length; ++col) {
                final int above = row[col];
                if (query.charAt(idx - 1) != name.charAt(col - 1)) {
                    diagonal = Math.min(Math.min(above, row[col - 1]), diagonal) + 1;
                }
                row[col] = diagonal;
                diagonal = above;
            }
        }
        return row[name.length()];
    }
}
