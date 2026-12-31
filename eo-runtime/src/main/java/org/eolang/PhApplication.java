/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import java.util.Objects;
import java.util.Optional;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * A attr-putting object.
 *
 * @since 0.1
 */
public final class PhApplication extends PhOnce {

    /**
     * Matcher of the whole body of a literal, like {@code 0->Φ.bytes(0->[D> 40-45])}
     * or {@code φ->Φ.bytes(0->[D> 40-45])} when its bytes are bound by name.
     *
     * <p>It is the shape the transpiler emits for a literal and nothing
     * else, so it is matched against the entire body rather than searched
     * for inside it: the rendered text of a {@code string} binding is its
     * own quoted text, and such text can spell a data block of its own
     * (#8292). Only well-formed byte pairs are accepted, the way
     * {@code PhDefault} prints them, so whatever matches here can be
     * parsed back into bytes.</p>
     */
    private static final Pattern DATA = Pattern.compile(
        "(?:0|φ)->Φ\\.bytes\\(0->\\[D> (--|[0-9A-F]{2}-|(?:[0-9A-F]{2}-)+[0-9A-F]{2})]\\)"
    );

    /**
     * The dashes that separate the hex pairs of a data block.
     */
    private static final Pattern DASHES = Pattern.compile("-");

    /**
     * Independent data, absent in regular applications.
     */
    private final Optional<Data> data;

    /**
     * Ctor.
     *
     * @param phi The object
     * @param binds The bindings to apply, in order
     */
    public PhApplication(final Phi phi, final Bind... binds) {
        this(
            () -> {
                final Phi copy = phi.copy();
                for (final Bind bind : binds) {
                    bind.attach(copy);
                }
                return copy;
            },
            Optional.of(() -> PhApplication.applied(phi, binds)),
            Optional.empty()
        );
    }

    /**
     * Ctor.
     *
     * @param phi The object
     * @param pos The position
     * @param attr The value
     */
    public PhApplication(final Phi phi, final int pos, final Phi attr) {
        this(phi, new Bind(pos, attr));
    }

    /**
     * Ctor.
     *
     * <p>It fills the void by its name, through a {@link Bind}, which puts
     * the mark in front of the name.</p>
     *
     * @param phi The object
     * @param name The name of the void, as the EO source spells it
     * @param attr The value
     */
    public PhApplication(final Phi phi, final String name, final Phi attr) {
        this(phi, new Bind(name, attr));
    }

    /**
     * Ctor with known data.
     *
     * @param phi The object graph
     * @param data The known bytes
     */
    public PhApplication(final Phi phi, final byte[] data) {
        this(() -> phi, new Snapshot(Objects.requireNonNull(data))::bytes);
    }

    /**
     * Ctor with independently computed data.
     *
     * @param phi Supplier of the ordinary object graph
     * @param data Equivalent data, returning fresh bytes on each read
     */
    public PhApplication(final Supplier<Phi> phi, final Data data) {
        this(phi, Optional.empty(), Optional.of(data));
    }

    /**
     * Ctor.
     *
     * @param sup Supplier of the wrapped object
     * @param phrase Supplier of the φ-term
     * @param data Independent data, if known
     */
    private PhApplication(
        final Supplier<Phi> sup, final Optional<Supplier<String>> phrase,
        final Optional<Data> data
    ) {
        super(sup, phrase);
        this.data = data;
    }

    @Override
    public Phi wrapped(final Supplier<Phi> sup, final Optional<Supplier<String>> phrase) {
        return new PhApplication(sup, phrase, this.data);
    }

    @Override
    public byte[] dataized() {
        final byte[] result;
        if (this.data.isEmpty()) {
            result = super.dataized();
        } else {
            if (Thread.currentThread().isInterrupted()) {
                throw new ExInterrupted(
                    "Can't dataize an application, because the thread was interrupted"
                );
            }
            result = this.data.get().delta();
        }
        return result;
    }

    private static String applied(final Phi phi, final Bind... binds) {
        final String head = phi.φTerm();
        final String body = PhApplication.body(binds);
        final Matcher data = PhApplication.DATA.matcher(body);
        final boolean literal = binds.length == 1 && binds[0].first() && data.matches();
        final Optional<String> printed;
        if (literal && "Φ.string".equals(head)) {
            printed = new Quoted(PhApplication.bytes(data.group(1))).get();
        } else if (literal && "Φ.number".equals(head)) {
            printed = new Numbered(PhApplication.bytes(data.group(1))).get();
        } else {
            printed = Optional.empty();
        }
        return printed.orElseGet(() -> String.format("%s(%s)", head, body));
    }

    private static String body(final Bind... binds) {
        final StringBuilder out = new StringBuilder();
        for (int idx = 0; idx < binds.length; ++idx) {
            if (idx > 0) {
                out.append(',');
            }
            out.append(binds[idx].φTerm());
        }
        return out.toString();
    }

    private static byte[] bytes(final String hex) {
        final String digits = PhApplication.DASHES.matcher(hex).replaceAll("");
        final byte[] bytes = new byte[digits.length() / 2];
        for (int idx = 0; idx < bytes.length; ++idx) {
            bytes[idx] = (byte) Integer.parseInt(digits.substring(idx * 2, idx * 2 + 2), 16);
        }
        return bytes;
    }
}
