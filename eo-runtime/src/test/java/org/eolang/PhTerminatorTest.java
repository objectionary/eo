/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.charset.StandardCharsets;
import java.util.Random;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link PhTerminator}.
 *
 * @since 0.78.0
 */
final class PhTerminatorTest {

    @Test
    void failsWithoutReason() {
        MatcherAssert.assertThat(
            "The failure without a reason did not say what happened",
            PhTerminatorTest.message(PhTerminator.ORIGINAL),
            Matchers.containsString("terminated computation")
        );
    }

    @Test
    void keepsPercentSignInReason() {
        final String reason = String.format("100%%d %s", PhTerminatorTest.random());
        MatcherAssert.assertThat(
            "The percent sign did not stay in the reason",
            PhTerminatorTest.message(PhTerminator.sealed("%s", reason)),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void takesReasonByPosition() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason given by position was not taken",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL.with(0, PhTerminatorTest.text(reason))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void takesReasonByName() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason given by name was not taken",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL.with("größe", PhTerminatorTest.text(reason))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void addsSecondReasonToFirstOne() {
        final String first = PhTerminatorTest.random();
        final String second = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The second reason was not added to the first one",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(first))
                    .with(0, PhTerminatorTest.text(second))
            ),
            Matchers.equalTo(String.format("%s: %s", first, second))
        );
    }

    @Test
    void addsReasonThatFailsItself() {
        final String first = PhTerminatorTest.random();
        final String second = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The first reason was not kept when the second one failed",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(first))
                    .with(0, PhTerminator.sealed("%s", second))
            ),
            Matchers.equalTo(String.format("%s: %s", first, second))
        );
    }

    @Test
    void addsNothingFromTerminatorWithoutReason() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The terminator without a reason did not leave the first reason alone",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(reason))
                    .with(1, PhTerminator.ORIGINAL)
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void addsNothingFromAtomThatFailsWithoutReason() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The atom that failed without a reason did not leave the first reason alone",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(reason))
                    .with(
                        1,
                        Literal.number(new Random().nextInt(1000))
                            .take("plus")
                            .with(0, PhTerminator.ORIGINAL)
                    )
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void takesNewReasonAfterAnotherOneWasGivenElsewhere() {
        final String second = PhTerminatorTest.random();
        PhTerminator.ORIGINAL.with(0, PhTerminatorTest.text(PhTerminatorTest.random()));
        MatcherAssert.assertThat(
            "The reason given in the second place was not used there",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL.with(0, PhTerminatorTest.text(second))
            ),
            Matchers.equalTo(second)
        );
    }

    @Test
    void addsNoNumberToReason() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The bytes of the number were not dropped from the reason",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(reason))
                    .with(0, Literal.number(new Random().nextInt(1000)))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void addsNoBrokenTextToReason() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The bytes that are not a text were not dropped from the reason",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(reason))
                    .with(0, new PhData(new byte[] {(byte) 0xFF}))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void addsReasonAtNextPosition() {
        final String first = PhTerminatorTest.random();
        final String second = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason at the second position was not added",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(first))
                    .with(1, PhTerminatorTest.text(second))
            ),
            Matchers.equalTo(String.format("%s: %s", first, second))
        );
    }

    @Test
    void staysSameAfterSecondDispatch() {
        final Phi first = PhTerminator.ORIGINAL.take("if");
        MatcherAssert.assertThat(
            "The attribute of the attribute was not the same terminator",
            first.take("größe"),
            Matchers.sameInstance(first)
        );
    }

    @Test
    void ignoresArgumentAfterDispatch() {
        MatcherAssert.assertThat(
            "The argument given after a dispatch was not ignored",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL.take("if").with(
                    0, PhTerminatorTest.text(PhTerminatorTest.random())
                )
            ),
            Matchers.equalTo(
                "The ⊥ object is a terminated computation and cannot be used"
            )
        );
    }

    @Test
    void addsNothingToReasonAfterDispatch() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason did not stay alone after a dispatch and an argument",
            PhTerminatorTest.message(
                PhTerminator.ORIGINAL
                    .with(0, PhTerminatorTest.text(reason))
                    .take("if")
                    .with(0, PhTerminatorTest.text(PhTerminatorTest.random()))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void keepsReasonAfterDispatch() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason was not kept after a dispatch",
            PhTerminatorTest.message(PhTerminator.sealed("%s", reason).take("if")),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void asksOwnerForReasonOnlyOnce() {
        final AtomicInteger asked = new AtomicInteger();
        final Phi terminator = PhTerminator.ORIGINAL.with(
            0, new Postponed(PhTerminatorTest.text(PhTerminatorTest.random()), asked)
        );
        PhTerminatorTest.message(terminator);
        PhTerminatorTest.message(terminator);
        MatcherAssert.assertThat(
            "The owner was not asked exactly once",
            asked.get(),
            Matchers.equalTo(1)
        );
    }

    @Test
    void leavesPostponedReasonsAloneUntilDataized() {
        final AtomicInteger asked = new AtomicInteger();
        final Later reason = new Postponed(
            PhTerminatorTest.text(PhTerminatorTest.random()), asked
        );
        PhTerminator.ORIGINAL.with(0, reason).with(0, reason).take("if");
        MatcherAssert.assertThat(
            "The postponed reasons were not left alone before dataization",
            asked.get(),
            Matchers.equalTo(0)
        );
    }

    @Test
    void keepsReasonFromArgumentByPosition() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason was not kept after an argument was given by position",
            PhTerminatorTest.message(
                PhTerminator.sealed("%s", reason).with(
                    0, PhTerminatorTest.text(PhTerminatorTest.random())
                )
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void keepsReasonFromArgumentByName() {
        final String reason = PhTerminatorTest.random();
        MatcherAssert.assertThat(
            "The reason was not kept after an argument was given by name",
            PhTerminatorTest.message(
                PhTerminator.sealed("%s", reason).with(
                    "größe", PhTerminatorTest.text(PhTerminatorTest.random())
                )
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void namesAbsentAttributeAndItsObject() {
        MatcherAssert.assertThat(
            "The reason did not name the attribute and the object without it",
            PhTerminatorTest.message(
                PhTerminator.absent(new PhData(new byte[0]), "straße", "größe")
            ),
            Matchers.equalTo("The attribute \"größe\" is not found in straße")
        );
    }

    @Test
    void namesAbsentVoidWithoutCactus() {
        MatcherAssert.assertThat(
            "The reason did not name the absent void the way it is written in EO",
            PhTerminatorTest.message(
                PhTerminator.absent(new PhData(new byte[0]), "straße", "v🌵größe")
            ),
            Matchers.equalTo("The attribute \"größe\" is not found in straße")
        );
    }

    @Test
    void addsNothingToAbsenceOfAttribute() {
        MatcherAssert.assertThat(
            "The argument given to the absent attribute was not ignored",
            PhTerminatorTest.message(
                PhTerminator.absent(new PhData(new byte[0]), "straße", "größe").with(
                    0, PhTerminatorTest.text(PhTerminatorTest.random())
                )
            ),
            Matchers.equalTo("The attribute \"größe\" is not found in straße")
        );
    }

    @Test
    void knowsWhoLacksAttribute() {
        final Phi host = new PhData(new byte[0]);
        MatcherAssert.assertThat(
            "The terminator did not know the object that lacks the attribute",
            ((PhTerminator) PhTerminator.absent(host, "straße", "größe")).lacks(host, "größe"),
            Matchers.is(true)
        );
    }

    @Test
    void doesNotBlameOtherObject() {
        MatcherAssert.assertThat(
            "The terminator did not tell one object from another",
            ((PhTerminator) PhTerminator.absent(new PhData(new byte[0]), "straße", "größe"))
                .lacks(new PhData(new byte[0]), "größe"),
            Matchers.is(false)
        );
    }

    @Test
    void doesNotBlameForOtherAttribute() {
        final Phi host = new PhData(new byte[0]);
        MatcherAssert.assertThat(
            "The terminator did not tell one attribute from another",
            ((PhTerminator) PhTerminator.absent(host, "straße", "größe")).lacks(host, "φ"),
            Matchers.is(false)
        );
    }

    @Test
    void letsInterruptionOfReasonThrough() {
        final Phi terminator = PhTerminator.ORIGINAL.with(
            0,
            new PhRun(
                self -> {
                    throw new ExInterrupted();
                }
            )
        );
        Assertions.assertThrows(
            ExInterrupted.class,
            () -> PhTerminatorTest.message(terminator),
            "The order to stop became a part of the reason"
        );
    }

    private static String message(final Phi phi) {
        return Assertions.assertThrows(
            ExFailure.class, () -> Dataized.bytes(phi)
        ).getMessage();
    }

    private static Phi text(final String text) {
        return new PhData(text.getBytes(StandardCharsets.UTF_8));
    }

    private static String random() {
        return String.format("причина %s", UUID.randomUUID());
    }
}
