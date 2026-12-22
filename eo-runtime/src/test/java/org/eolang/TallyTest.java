/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.nio.file.Files;
import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Tally}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class TallyTest {

    @Test
    void countsNestedDataizationsFromZeroEveryTime(@Mktmp final Path temp) throws Exception {
        final Path file = temp.resolve("atoms.txt");
        final Phi atom = new TallyTest.Twice(new TallyTest.Twice(new PhDefault(new byte[] {5})));
        new Tally(file.toString()).dataized(atom);
        new Tally(file.toString()).dataized(atom);
        MatcherAssert.assertThat(
            "Nested dataizations must not be reported apart, or leak into the next numbers",
            Files.readAllLines(file),
            Matchers.contains(
                "objects 6", "dispatches 3", "L_Twice 3",
                "objects 6", "dispatches 3", "L_Twice 3"
            )
        );
    }

    /**
     * An atom that dataizes its operand twice and returns a copy of a new object.
     *
     * @since 0.64.0
     */
    private static final class Twice extends PhDefault implements Atom {

        /**
         * The operand.
         */
        private final Phi operand;

        Twice(final Phi phi) {
            this.operand = phi;
        }

        @Override
        public Phi lambda() {
            new Dataized(this.operand).take();
            return new PhDefault(new Dataized(this.operand).take()).copy();
        }
    }
}
