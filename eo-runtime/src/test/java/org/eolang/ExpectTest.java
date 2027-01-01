/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Random;
import java.util.UUID;
import java.util.function.BiFunction;
import java.util.stream.Stream;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link Expect}.
 *
 * @since 0.41.0
 */
@SuppressWarnings("PMD.TooManyMethods")
final class ExpectTest {

    @Test
    void takesNumber() {
        final double number = new Random().nextGaussian();
        MatcherAssert.assertThat(
            "the number was not the one that the object holds",
            Expect.number("the 'größe' attribute", Literal.number(number)),
            Matchers.equalTo(number)
        );
    }

    @Test
    void takesText() {
        final String text = String.format("straße %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "the text was not the one that the object holds",
            Expect.text("the 'größe' attribute", Literal.text(text)),
            Matchers.equalTo(text)
        );
    }

    @Test
    void refusesBytesThatAreNoText() {
        MatcherAssert.assertThat(
            "the bytes that are not UTF-8 were not refused",
            ExpectTest.failure(
                Expect::text, "the 'name' argument", new PhData(new byte[] {(byte) 0xC3})
            ),
            Matchers.equalTo("the 'name' argument must be a text")
        );
    }

    @ParameterizedTest
    @ValueSource(ints = {Integer.MIN_VALUE, -42, 0, 7, Integer.MAX_VALUE})
    void takesIntegerUpToEdges(final int number) {
        MatcherAssert.assertThat(
            "the whole number was not taken as it is",
            Expect.integer("the 'pid' attribute", Literal.number(number)),
            Matchers.equalTo(number)
        );
    }

    @Test
    void takesZeroAsNatural() {
        MatcherAssert.assertThat(
            "zero was not taken, though it is not negative",
            Expect.natural("the 'size' attribute", Literal.number(0)),
            Matchers.equalTo(0)
        );
    }

    @Test
    void takesHandleThatDoesNotFitIntoInt() {
        final long handle = (long) Integer.MAX_VALUE + new Random().nextInt(1000) + 1L;
        MatcherAssert.assertThat(
            "the handle was not taken as it is",
            Expect.handle("the socket", Literal.number(handle)),
            Matchers.equalTo(handle)
        );
    }

    @ParameterizedTest
    @MethodSource("refusals")
    void explainsWhyItRefuses(
        final BiFunction<String, Phi, Object> check, final Phi phi, final String message
    ) {
        MatcherAssert.assertThat(
            "the failure did not say what is wrong with the argument",
            ExpectTest.failure(check, "the 'ρ' attribute", phi),
            Matchers.equalTo(String.format("the 'ρ' attribute %s", message))
        );
    }

    @Test
    void keepsReasonOfTerminatedArgument() {
        final String reason = UUID.randomUUID().toString();
        MatcherAssert.assertThat(
            "the failure of the argument itself was lost",
            ExpectTest.failure(
                Expect::natural, "the 'size' attribute", PhTerminator.sealed("%s", reason)
            ),
            Matchers.equalTo(reason)
        );
    }

    private static Stream<Arguments> refusals() {
        return Stream.of(
            ExpectTest.refusal(Expect::number, Literal.bool(true), "must be a number"),
            ExpectTest.refusal(Expect::integer, Literal.bool(true), "must be a number"),
            ExpectTest.refusal(
                Expect::integer, Literal.number(42.23), "(42.23) must be an integer"
            ),
            ExpectTest.refusal(
                Expect::integer, Literal.number(1.0e15), "(1.0E15) must fit into int range"
            ),
            ExpectTest.refusal(
                Expect::natural, Literal.number(42.23), "(42.23) must be an integer"
            ),
            ExpectTest.refusal(
                Expect::natural, Literal.number(-42),
                "(-42) must be greater or equal to zero"
            ),
            ExpectTest.refusal(Expect::handle, Literal.number(2.5), "(2.5) must be an integer"),
            ExpectTest.refusal(
                Expect::handle, Literal.number(Double.NaN), "(NaN) must be finite"
            ),
            ExpectTest.refusal(
                Expect::handle, Literal.number(Double.POSITIVE_INFINITY),
                "(Infinity) must be finite"
            ),
            ExpectTest.refusal(
                Expect::handle, Literal.number(1.0e18),
                "(1.0E18) must not exceed 2^53 in magnitude"
            )
        );
    }

    private static Arguments refusal(
        final BiFunction<String, Phi, Object> check, final Phi phi, final String message
    ) {
        return Arguments.of(check, phi, message);
    }

    private static String failure(
        final BiFunction<String, Phi, Object> check, final String subject, final Phi phi
    ) {
        return Assertions.assertThrows(
            ExFailure.class,
            () -> check.apply(subject, phi),
            "the argument was not refused"
        ).getMessage();
    }
}
