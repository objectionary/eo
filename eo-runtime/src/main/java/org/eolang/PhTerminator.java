/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.StandardCharsets;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * A terminated computation, the {@code T} of EO.
 *
 * <p>It travels through a program as any other object and fails only when it
 * is dataized. It has no voids and no attributes. All it carries is a reason
 * for a human, a plain text that EO code can't read.</p>
 *
 * <p>An argument given directly, as in {@code T "a"}, is a reason, and the next
 * one is added after it. A dispatch seals the terminator: whatever comes later,
 * as in {@code T.plus 1}, was meant for another object and is ignored. So are the
 * bytes that are not a text, like the ones of a number, and another terminator
 * without a reason. The reason is calculated only when somebody reads the failure,
 * and then it is remembered.</p>
 *
 * @since 0.73.1
 */
public final class PhTerminator implements Phi {

    /**
     * The original, without a reason and ready to take one.
     */
    static final Phi ORIGINAL = new PhTerminator(() -> "", true, null, null);

    /**
     * The reason, an empty text if nobody gave it. The first reading replaces
     * it with the ready text.
     */
    private Supplier<String> reason;

    /**
     * Whether an argument is one more reason.
     */
    private final boolean open;

    /**
     * The object that lacks an attribute, or {@code null} if the reason is another one.
     */
    private final Phi host;

    /**
     * Name of the attribute the host lacks, or {@code null} if the reason is another one.
     */
    private final String missing;

    /**
     * Ctor.
     *
     * @param reason The reason, an empty text if nobody gave it
     * @param open Whether an argument is one more reason
     * @param host The object that lacks an attribute, or {@code null}
     * @param missing Name of the attribute the host lacks, or {@code null}
     */
    private PhTerminator(
        final Supplier<String> reason, final boolean open, final Phi host, final String missing
    ) {
        this.reason = reason;
        this.open = open;
        this.host = host;
        this.missing = missing;
    }

    /**
     * Make a terminator that adds everything given to it to its reason.
     *
     * @param format The reason, for {@link String#format(String, Object...)}
     * @param args Arguments for it
     * @return An open terminator
     */
    public static Phi open(final String format, final Object... args) {
        return new PhTerminator(() -> String.format(format, args), true, null, null);
    }

    /**
     * Make a terminator that keeps its reason whatever is given to it.
     *
     * @param format The reason, for {@link String#format(String, Object...)}
     * @param args Arguments for it
     * @return A sealed terminator
     */
    public static Phi sealed(final String format, final Object... args) {
        return PhTerminator.sealed(() -> String.format(format, args));
    }

    /**
     * Make a terminator that keeps its reason whatever is given to it.
     *
     * @param reason The reason, an empty text if nobody knows it
     * @return A sealed terminator
     */
    static Phi sealed(final Supplier<String> reason) {
        return new PhTerminator(reason, false, null, null);
    }

    /**
     * Make a terminator for an attribute that the object doesn't have.
     *
     * @param host The object
     * @param form Name of the object
     * @param name Name of the attribute
     * @return A sealed terminator
     */
    public static Phi absent(final Phi host, final String form, final String name) {
        return new PhTerminator(
            () -> String.format(
                "The attribute \"%s\" is not found in %s", name.replace("v🌵", ""), form
            ),
            false, host, name
        );
    }

    @Override
    public Phi take(final String name) {
        final Phi result;
        if (this.open) {
            result = new PhTerminator(this.reason, false, null, null);
        } else {
            result = this;
        }
        return result;
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        final Phi result;
        if (this.open) {
            result = new PhTerminator(this.extended(obj), true, null, null);
        } else {
            result = this;
        }
        return result;
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return this.with(0, obj);
    }

    @Override
    public Phi get() {
        return this;
    }

    /**
     * Whether the computation ended because the object lacks the attribute.
     *
     * @param phi The object
     * @param name Name of the attribute
     * @return True if this very object was asked for this very attribute
     */
    boolean lacks(final Phi phi, final String name) {
        return this.host == phi && name.equals(this.missing);
    }

    /**
     * The failure to throw on dataization.
     *
     * @return The failure, which asks for the reason when somebody reads it
     */
    ExFailure failure() {
        return new ExFailure(this::reason);
    }

    private String reason() {
        final String text = this.reason.get();
        this.reason = () -> text;
        return text;
    }

    private Supplier<String> extended(final Later obj) {
        final Supplier<String> before = this.reason;
        return () -> Stream.of(before.get(), PhTerminator.text(obj))
            .filter(part -> !part.isEmpty())
            .collect(Collectors.joining(": "));
    }

    private static String text(final Later obj) {
        String result;
        try {
            result = StandardCharsets.UTF_8.newDecoder()
                .decode(ByteBuffer.wrap(Dataized.bytes(obj.get())))
                .toString();
        } catch (final CharacterCodingException ex) {
            result = "";
        } catch (final ExFailure failure) {
            result = failure.reason();
        }
        if (result.indexOf('\0') >= 0) {
            result = "";
        }
        return result;
    }
}
