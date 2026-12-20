/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import com.jcabi.matchers.XhtmlMatchers;
import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Path;
import java.util.List;
import org.hamcrest.MatcherAssert;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Decoratees}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class DecorateesTest {

    @Test
    void groupsKindsThatShareNoObjectUnderOneDecoratee(@Mktmp final Path temp)
        throws IOException {
        final Path tables = new Sources(temp)
            .with("ant.eo", "[] > ant", "  [] > run")
            .with("bee.eo", "[] > bee", "  [] > run")
            .with("keep.eo", "[x] > keep", "  x.run > @")
            .with("app.eo", "[] > app", "  keep ant > a", "  keep bee > b")
            .tables();
        new Decoratees(tables, List.of("Φ.ant", "Φ.bee", "Φ.keep", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "the two kinds bound to the void must get one decoratee, but they didnt",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPaths(
                "/decoratees/o[@loc='Φ.a🌵inf-1']/kind[@loc='Φ.ant']",
                "/decoratees/o[@loc='Φ.a🌵inf-1']/kind[@loc='Φ.bee']"
            )
        );
    }

    @Test
    void givesDecorateeOnlyNamesEveryKindHas(@Mktmp final Path temp) throws IOException {
        final Path tables = new Sources(temp)
            .with("owl.eo", "[] > owl", "  [] > see", "  [] > hoot")
            .with("bat.eo", "[] > bat", "  [] > see", "  [] > hang")
            .with("look.eo", "[x] > look", "  x.see > @")
            .with("app.eo", "[] > app", "  look owl > a", "  look bat > b")
            .tables();
        new Decoratees(tables, List.of("Φ.owl", "Φ.bat", "Φ.look", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "the decoratee must carry the one name both kinds have and nothing else, but it doesnt",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees/o[count(attr)=1]/attr[@name='see']")
        );
    }

    @Test
    void unitesVoidsThatShareKind(@Mktmp final Path temp) throws IOException {
        final Path tables = new Sources(temp)
            .with("elk.eo", "[] > elk", "  [] > go")
            .with("yak.eo", "[] > yak", "  [] > go")
            .with("gnu.eo", "[] > gnu", "  [] > go")
            .with("w.eo", "[x] > w", "  x.go > @")
            .with("r.eo", "[y] > r", "  y.go > @")
            .with("app.eo", "[] > app", "  w elk > a", "  w yak > b", "  r yak > c", "  r gnu > d")
            .tables();
        new Decoratees(tables, List.of("Φ.elk", "Φ.yak", "Φ.gnu", "Φ.w", "Φ.r", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "two voids that share a kind must give one decoratee to all three kinds, but they didnt",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees[count(o)=1]/o[count(kind)=3]")
        );
    }

    @Test
    void leavesOutKindsWhenOneOfThemDecoratesSomething(@Mktmp final Path temp)
        throws IOException {
        final Path tables = new Sources(temp)
            .with("fox.eo", "[] > fox", "  [] > run")
            .with("cat.eo", "[] > cat", "  42 > @", "  [] > run")
            .with("chase.eo", "[x] > chase", "  x.run > @")
            .with("app.eo", "[] > app", "  chase fox > a", "  chase cat > b")
            .tables();
        new Decoratees(tables, List.of("Φ.fox", "Φ.cat", "Φ.chase", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "a kind that already decorates an object must leave its void without a decoratee, but it didnt",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees[not(o)]")
        );
    }

    @Test
    void leavesOutKindsOfObjectsTheProgramDoesNotOwn(@Mktmp final Path temp)
        throws IOException {
        final Path tables = new Sources(temp)
            .with("pig.eo", "[] > pig", "  [] > eat")
            .with("cow.eo", "[] > cow", "  [] > eat")
            .with("feed.eo", "[x] > feed", "  x.eat > @")
            .with("app.eo", "[] > app", "  feed pig > a", "  feed cow > b")
            .tables();
        new Decoratees(tables, List.of("Φ.pig", "Φ.feed", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "a kind the program got from elsewhere must not get a decoratee, but it did",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees[not(o)]")
        );
    }

    @Test
    void groupsKindsOfVoidItsOwnerNeverTouches(@Mktmp final Path temp) throws IOException {
        final Path tables = new Sources(temp)
            .with("elk.eo", "[] > elk", "  [] > graze")
            .with("yak.eo", "[] > yak", "  [] > graze")
            .with("pen.eo", "[x] > pen", "  x > @")
            .with("app.eo", "[] > app", "  pen elk > a", "  pen yak > b")
            .tables();
        new Decoratees(tables, List.of("Φ.elk", "Φ.yak", "Φ.pen", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "the kinds of a void whose least is only [] must still get a decoratee, but they didnt",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees/o[kind[@loc='Φ.elk'] and kind[@loc='Φ.yak']]")
        );
    }

    @Test
    void leavesOutVoidThatHasLeastObject(@Mktmp final Path temp) throws IOException {
        final Path tables = new Sources(temp)
            .with("hen.eo", "[] > hen", "  [] > lay")
            .with("duck.eo", "[] > duck", "  hen > @")
            .with("goose.eo", "[] > goose", "  hen > @")
            .with("nest.eo", "[x] > nest", "  x.lay > @")
            .with("app.eo", "[] > app", "  nest duck > a", "  nest goose > b")
            .tables();
        new Decoratees(tables, List.of("Φ.hen", "Φ.duck", "Φ.goose", "Φ.nest", "Φ.app"))
            .write(tables.resolve("decoratees.xml"));
        MatcherAssert.assertThat(
            "a void whose kinds share a least object must get no decoratee, but it did",
            new XMLDocument(tables.resolve("decoratees.xml")),
            XhtmlMatchers.hasXPath("/decoratees[not(o)]")
        );
    }
}
