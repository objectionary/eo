/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.stream.Stream;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link Data}.
 *
 * @since 0.1
 */
final class DataTest {

    @Test
    void dataizesALoweredNumericDispatchWithoutItsGraph() {
        Assumptions.assumeFalse(
            Boolean.getBoolean("eo.lower.bypass"), "Numeric dispatch requires lowering"
        );
        MatcherAssert.assertThat(
            "lowered dispatch must compute data without constructing the receiver",
            new Dataized(
                new PhLazy(() -> Phi.Φ.take("number")).literal(
                    0.5d, "sine", () -> {
                        throw new IllegalStateException("The graph was built");
                    }
                )
            ).asNumber(),
            Matchers.equalTo(0x1.EAEE8744B05Fp-2)
        );
    }

    @Test
    void takesAnAttributeOfALoweredNumericDispatchAfterDataization() {
        final Phi result = new Data.ToPhi(0.125d).take("sine");
        MatcherAssert.assertThat(
            "lowered dispatch lost its ordinary result attributes",
            -new Dataized(result).asNumber(),
            Matchers.equalTo(new Dataized(result.take("neg")).asNumber())
        );
    }

    @Test
    void dispatchesOnAnUnknownReceiver() {
        MatcherAssert.assertThat(
            "an unknown receiver must use its own attribute",
            new Dataized(
                new PhDefault(
                    new Attrs(
                        new Attr(
                            "sine", new AtComposite(new PhDefault(), self -> new Data.ToPhi(19))
                        )
                    )
                ).take("sine")
            ).asNumber(),
            Matchers.equalTo(19.0d)
        );
    }

    @ParameterizedTest
    @ValueSource(doubles = {-0.0d, 0.0d, -0.17d, 0.93d, 3.141_592_653_589_793d, 1.0e15d})
    void agreesWithTheOrdinaryNumericDispatch(final double value) {
        final Phi literal = new Data.ToPhi(value);
        MatcherAssert.assertThat(
            "the lowered data differs from the ordinary numeric dispatch",
            literal.take("sine").delta(),
            Matchers.equalTo(literal.copy().take("sine").delta())
        );
    }

    @Test
    void preservesFailureOfTheOrdinaryNumericDispatch() {
        Assertions.assertThrows(
            ExFailure.class, () -> new Data.ToPhi(1.1e15d).take("sine").delta(),
            "the lowered numeric dispatch lost its ordinary failure"
        );
    }

    @ParameterizedTest
    @CsvSource({"sine, -0.0, -0.0", "sine, 0.0, 0.0", "neg, 0.0, -0.0", "neg, -0.0, 0.0"})
    void preservesSignedZeroInLiteralDispatch(
        final String name, final double value, final double expected
    ) {
        MatcherAssert.assertThat(
            "the numeric literal dispatch changed the sign bit of zero",
            new Data.ToPhi(value).take(name).delta(),
            Matchers.equalTo(new BytesOf(expected).take())
        );
    }

    @ParameterizedTest
    @CsvSource({"degrees, 1.7976931348623157e308", "sine, 1.1e15"})
    void returnsOrdinaryDataWhenLiteralDispatchCannotCompute(
        final String name, final double value
    ) {
        final double expected = 19.25d;
        MatcherAssert.assertThat(
            "the numeric literal did not fall back to the ordinary data",
            new Dataized(
                Phi.Φ.take("number").literal(value, name, () -> new Data.ToPhi(expected))
            ).asNumber(),
            Matchers.equalTo(expected)
        );
    }

    @Test
    void rejectsShortBytesOfAnOrdinaryNumber() {
        Assertions.assertThrows(
            ExFailure.class,
            () -> new PhApplication(Phi.Φ.take("number"), 0, new Data.ToPhi(new byte[]{3, 7}))
                .take("neg").delta(),
            "an ordinary numeric dispatch read bytes of the wrong width"
        );
    }

    @Test
    void printsWholeNumberValueAsTerm() {
        MatcherAssert.assertThat(
            "Whole number must render as an integer φ-term, but it didnt",
            new Data.ToPhi(42L).φTerm(),
            Matchers.equalTo("42")
        );
    }

    @Test
    void doesNotNeedRho() {
        MatcherAssert.assertThat(
            "Data must arrive with its receiver in place, but it didnt",
            new Data.ToPhi("hello").needsRho(),
            Matchers.is(false)
        );
    }

    @Test
    void failsWhenObjectTypeIsUnknown() {
        Assertions.assertThrows(
            ExFailure.class,
            () -> new Data.ToPhi(new Object()),
            "converting an unsupported Java type was expected to fail with ExFailure"
        );
    }

    @Test
    void failsFastWhenDataIsNull() {
        Assertions.assertThrows(
            IllegalArgumentException.class,
            () -> new Data.ToPhi(null),
            "null data was converted instead of rejected"
        );
    }

    @Test
    void printsFractionalNumberValueAsTerm() {
        MatcherAssert.assertThat(
            "Fractional number must render with its decimals in φ-term, but it didnt",
            new Data.ToPhi(2.5d).φTerm(),
            Matchers.equalTo("2.5")
        );
    }

    @Test
    void wrapsAndDataizesOnlyFiniteValues() {
        MatcherAssert.assertThat(
            "finite values use literal wrappers",
            Stream.<Object>of(
                42L, "雪", new byte[] {1}, true, Double.NaN,
                Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY
            ).map(Data.ToPhi::new).map(Phi::copy).map(PhApplication.class::isInstance).toList(),
            Matchers.contains(true, true, true, false, false, false, false)
        );
    }

    @Test
    void dataizesKnownLiteralBytes() {
        MatcherAssert.assertThat(
            "known number and string bytes must remain exact",
            Stream.of(new Data.ToPhi(42.0d).delta(), new Data.ToPhi("雪").delta()).toList(),
            Matchers.contains(
                Matchers.equalTo(new BytesOf(42.0d).take()),
                Matchers.equalTo(new byte[] {(byte) 0xE9, (byte) 0x9B, (byte) 0xAA})
            )
        );
    }

    @Test
    void freezesByteInputForSnapshotAndOrigin() {
        final byte[] source = {1, 2, 3};
        final Phi data = new Data.ToPhi(source);
        source[0] = 9;
        data.delta()[1] = 9;
        MatcherAssert.assertThat(
            "literal input, returned, and origin bytes must remain frozen",
            Stream.of(data.delta(), data.take(Phi.PHI).delta()).toList(),
            Matchers.everyItem(Matchers.equalTo(new byte[] {1, 2, 3}))
        );
    }

    @Test
    void printsStringValueAsTerm() {
        MatcherAssert.assertThat(
            "String must render as a quoted value in φ-term, but it didnt",
            new Data.ToPhi("hello").φTerm(),
            Matchers.equalTo("\"hello\"")
        );
    }

    @Test
    void printsStringWithSpecialCharactersAsTerm() {
        MatcherAssert.assertThat(
            "String with quotes, backslashes and control chars must render escaped, but it didnt",
            new Data.ToPhi(String.format("a\"b\\c%cd%ce%cf", 0x09, 0x0D, 0x0A)).φTerm(),
            Matchers.equalTo("\"a\\\"b\\\\c\\td\\re\\nf\"")
        );
    }

    @Test
    void distinguishesDifferentNumbersInTerm() {
        MatcherAssert.assertThat(
            "Different numbers must produce different φ-terms, but they didnt",
            new Data.ToPhi(5L).φTerm(),
            Matchers.not(Matchers.equalTo(new Data.ToPhi(7L).φTerm()))
        );
    }

    @Test
    void producesEqualTermForEqualNumbers() {
        MatcherAssert.assertThat(
            "Equal numbers must produce equal φ-terms, but they didnt",
            new Data.ToPhi(5L).φTerm(),
            Matchers.equalTo(new Data.ToPhi(5L).φTerm())
        );
    }

    @Test
    void comparesVertex() {
        MatcherAssert.assertThat(
            "Hash codes of two Data.ToPhi instances with the same value should differ, but they didn't",
            new Data.ToPhi(42L).hashCode(),
            Matchers.not(
                Matchers.equalTo(
                    new Data.ToPhi(42L).hashCode()
                )
            )
        );
    }

    @Test
    void comparesVertexWithFormation() {
        MatcherAssert.assertThat(
            "Hash code of a formation should differ from the one of a data object, but it didn't",
            new PhDefault().hashCode(),
            Matchers.not(new Data.ToPhi(0L).hashCode())
        );
    }

    @ParameterizedTest
    @MethodSource("toPhiData")
    void comparesTwoDatas(final Object value, final String message) {
        MatcherAssert.assertThat(
            message,
            new Data.ToPhi(value),
            Matchers.not(Matchers.equalTo(new Data.ToPhi(value)))
        );
    }

    private static Stream<Arguments> toPhiData() {
        return Stream.of(
            Arguments.of(
                1L, "Data.ToPhi instances with the same long value should differ, but they didn't"
            ),
            Arguments.of(
                "Welcome",
                "Data.ToPhi instances with the same string value should differ, but they didn't"
            ),
            Arguments.of(
                2.18d,
                "Data.ToPhi instances with the same double value should differ, but they didn't"
            ),
            Arguments.of(
                new byte[]{(byte) 0x00, (byte) 0x1F},
                "Data.ToPhi instances with the same byte array value should differ, but they didn't"
            )
        );
    }
}
