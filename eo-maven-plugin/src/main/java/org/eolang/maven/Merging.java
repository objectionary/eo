/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import com.jcabi.log.Logger;
import com.jcabi.xml.ClasspathSources;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.stream.Collectors;
import org.eolang.cache.Saved;
import org.w3c.dom.Node;
import org.w3c.dom.NodeList;

/**
 * Put the members of a package inside the object that the package names.
 *
 * <p>The parsed XMIR of the object and of its members are all on disk by the
 * time this runs, and the splice is a matter of moving elements: the
 * top-level {@code <o>} of {@code number/lt.xmir} becomes a child of the
 * top-level {@code <o>} of {@code number.xmir}. No name inside the moved tree
 * is rewritten, because the parser leaves every name fully qualified and every
 * {@code loc} already reads as the locator the node will carry once it is an
 * attribute of {@code Φ.number}, so no reference can be captured by an
 * attribute of the object it lands in.</p>
 *
 * <p>The one exception is a member that says {@code +internal}. It is meant
 * for its package alone, the way an attribute written with {@code >>} is
 * meant for its file alone, so it arrives hidden the same way: {@code lt}
 * becomes {@code a🌵lt}, and every read of it inside the object is renamed
 * with it (#10172). Nobody can write the cactus in a name, so a read from
 * outside the package finds no {@code lt} and fails. Its locators stay as
 * they were, {@code Φ.number.lt}, because inference keys its answers on the
 * locators the parser set, file by file, and dealpha finds them again by
 * those. An internal member reads nothing of its object but what it is
 * given, like any other member, so its object passes it what it needs as
 * arguments.</p>
 *
 * <p>Every package this build compiles an object for is merged, and no other:
 * a package whose name no object carries, as {@code examples} in a program
 * that declares {@code +package examples} and nothing called {@code examples},
 * keeps its members as objects of their own. An ancestor object must not
 * hide such a package: without a standalone immediate package object, its
 * members cannot be reached, so the merge refuses them (#9756).</p>
 *
 * <p>A member arrives after the attributes the object already had, so the
 * places of the voids, and with them the meaning of applying the object to
 * arguments, stay as they were.</p>
 *
 * <p>A void can be read only in the file that declares it (#9788). The
 * parser hides every void of the object behind {@code v🌵}, together with
 * every read of it in the object's own file, and nothing renames a name
 * after the parser. A member is a file of its own, outside its object, so
 * it reads what the object holds through getters. A member that reads a
 * void {@code x} of the object finds no attribute {@code x} there and fails
 * at runtime, like any read from outside.</p>
 *
 * <p>Merging twice does nothing the second time: a member that has already
 * moved is marked as merged in the tojos and is not standalone any more, so
 * the package it came from is no longer a package with members and nothing
 * is spliced into the object again. That is what lets {@link MjTranspile}
 * merge on its own without asking whether the {@link MjMerge} goal has
 * already run.</p>
 *
 * <p>The tests a member declares do not travel with it. A test is legal only
 * as a direct child of the top-level object of a file, which is what the
 * parser demands and what the transpiler reads when it writes the test class,
 * so each one is lifted out of the member and appended to the object beside
 * the tests the object declares itself. The member is merged before the
 * package that holds it, so a test written three files deep arrives at the top
 * one level at a time and nothing has to look for it.</p>
 *
 * <p>A lifted test takes the name of the member it came from in front of its
 * own, so {@code works} of {@code box/left.eo} arrives as
 * {@code left-works}. Each file names its tests on its own, and two files of
 * one package naming a test alike is as ordinary as two files naming an
 * attribute alike, so the name a test arrives under has to say which member
 * wrote it. Without the prefix the second {@code works} read as a name the
 * object already held and stopped the build.</p>
 *
 * @since 0.68.0
 */
final class Merging implements Step {

    /**
     * The length of the mark the parser puts in front of a test: one letter,
     * {@code p} for a test that must hold and {@code n} for one that must
     * throw, and the cactus that follows it.
     */
    private static final int MARK = "p🌵".length();

    /**
     * The stylesheet that hides the members that say {@code +internal}.
     */
    private static final String SHEET = "/org/eolang/maven/merge/hide-internals.xsl";

    /**
     * The tojos of everything this build compiles.
     */
    private final TjsForeign tojos;

    /**
     * Target directory.
     */
    private final Path target;

    /**
     * Ctor.
     *
     * @param foreign The tojos of everything this build compiles
     * @param tgt Target directory
     */
    Merging(final TjsForeign foreign, final Path tgt) {
        this.tojos = foreign;
        this.target = tgt;
    }

    @Override
    public void exec() throws IOException {
        final Map<String, TjForeign> all = this.indexed();
        Merging.reachable(all);
        final Collection<String> found = Merging.deepest(all);
        int done = 0;
        for (final String pkg : found) {
            done = done + this.spliced(pkg, all);
        }
        if (done == 0) {
            Logger.debug(this, "No package member to put inside its object");
        } else {
            Logger.info(
                this, "Put %d member(s) into %d package object(s), XMIR is in %[file]s",
                done, found.size(), this.dir()
            );
        }
    }

    private static void reachable(final Map<String, TjForeign> all) {
        for (final String member : all.keySet()) {
            final int split = member.lastIndexOf('.');
            if (split > 0 && !all.containsKey(member.substring(0, split))) {
                final String pkg = member.substring(0, split);
                String parent = pkg;
                while (parent.contains(".")) {
                    parent = parent.substring(0, parent.lastIndexOf('.'));
                    if (all.containsKey(parent)) {
                        throw new IllegalStateException(
                            String.format(
                                "The member '%s' is unreachable: package '%s' has no standalone object to merge into, while ancestor object '%s' hides its namespace",
                                member, pkg, parent
                            )
                        );
                    }
                }
            }
        }
    }

    private Path dir() throws IOException {
        return new Seqdir(this.target, 2).dirs().once("merge");
    }

    private static Collection<String> deepest(final Map<String, TjForeign> all) {
        return all.keySet().stream()
            .filter(name -> name.indexOf('.') > 0)
            .map(name -> name.substring(0, name.lastIndexOf('.')))
            .distinct()
            .filter(all::containsKey)
            .sorted(Merging.deeper())
            .collect(Collectors.toList());
    }

    private static Comparator<String> deeper() {
        return Comparator.comparingInt((String pkg) -> pkg.split("\\.").length)
            .reversed()
            .thenComparing(Comparator.naturalOrder());
    }

    private Map<String, TjForeign> indexed() {
        final Map<String, TjForeign> all = new HashMap<>(0);
        for (final TjForeign tojo : this.tojos.standalone()) {
            all.put(tojo.identifier(), tojo);
        }
        return all;
    }

    private int spliced(final String pkg, final Map<String, TjForeign> all) throws IOException {
        final TjForeign object = all.get(pkg);
        final Map<String, TjForeign> members = Merging.members(pkg, all);
        final Node formation = Merging.formation(object.xmir());
        final Collection<String> taken = Merging.names(formation);
        final Collection<String> hidden = new ArrayList<>(0);
        for (final Map.Entry<String, TjForeign> member : members.entrySet()) {
            final Xnav source = Merging.source(member.getValue().xmir());
            final Node top = formation.getOwnerDocument().importNode(
                source.element("object").element("o").node(), true
            );
            final String name = Merging.named(top);
            if (name.isEmpty()) {
                throw new IllegalStateException(
                    String.format(
                        "The member '%s' has no name, while only a named object can become an attribute of '%s'",
                        member.getKey(), pkg
                    )
                );
            }
            Merging.claimed(taken, name, member.getKey(), pkg);
            if (source.path("/object/metas/meta[head='internal']").findAny().isPresent()) {
                hidden.add(name);
            }
            formation.appendChild(top);
            for (final Node test : Merging.tests(top)) {
                final String lifted = Merging.prefixed(Merging.named(test), name);
                Merging.claimed(taken, lifted, member.getKey(), pkg);
                test.getAttributes().getNamedItem("name").setNodeValue(lifted);
                formation.appendChild(top.removeChild(test));
            }
        }
        final Path dest = new Place(pkg).make(this.dir(), MjAssemble.XMIR);
        final String merged = Merging.hidden(
            new XMLDocument(formation.getOwnerDocument()), hidden
        ).toString();
        if (!Files.exists(dest) || !new Diff(Files.readString(dest), merged).same()) {
            new Saved(merged, dest).value();
        }
        object.withXmir(dest);
        for (final TjForeign member : members.values()) {
            member.withMerged(pkg);
        }
        Logger.debug(
            this, "Put %d member(s) of '%s' into %[file]s",
            members.size(), pkg, dest
        );
        return members.size();
    }

    private static void claimed(
        final Collection<String> taken, final String name, final String member, final String pkg
    ) {
        if (taken.contains(name)) {
            throw new IllegalStateException(
                String.format(
                    "The name '%s' arriving from the member '%s' is already an attribute of '%s', while one object cannot hold two attributes under one name",
                    name, member, pkg
                )
            );
        }
        taken.add(name);
    }

    private static Collection<Node> tests(final Node object) {
        final Collection<Node> found = new ArrayList<>(0);
        final NodeList kids = object.getChildNodes();
        for (int idx = 0; idx < kids.getLength(); ++idx) {
            final Node kid = kids.item(idx);
            final String name = Merging.named(kid);
            if (name.startsWith("p🌵") || name.startsWith("n🌵")) {
                found.add(kid);
            }
        }
        return found;
    }

    private static String prefixed(final String test, final String owner) {
        return String.format(
            "%s%s-%s",
            test.substring(0, Merging.MARK),
            owner,
            test.substring(Merging.MARK)
        );
    }

    private static String named(final Node object) {
        return Optional.ofNullable(object.getAttributes())
            .map(attrs -> attrs.getNamedItem("name"))
            .map(Node::getNodeValue)
            .orElse("");
    }

    private static Map<String, TjForeign> members(
        final String pkg, final Map<String, TjForeign> all
    ) {
        final String prefix = String.format("%s.", pkg);
        final Map<String, TjForeign> found = new TreeMap<>();
        for (final Map.Entry<String, TjForeign> tojo : all.entrySet()) {
            final String name = tojo.getKey();
            if (name.startsWith(prefix) && name.indexOf('.', prefix.length()) < 0) {
                found.put(name, tojo.getValue());
            }
        }
        return found;
    }

    private static XML hidden(final XML merged, final Collection<String> names)
        throws IOException {
        final XML done;
        if (names.isEmpty()) {
            done = merged;
        } else {
            done = new XSLDocument(Merging.class.getResource(Merging.SHEET), Merging.SHEET)
                .with(new ClasspathSources())
                .with("internals", String.join(" ", names))
                .transform(merged);
        }
        return done;
    }

    private static Node formation(final Path xmir) throws IOException {
        return Merging.source(xmir).element("object").element("o").node();
    }

    private static Xnav source(final Path xmir) throws IOException {
        return new Xnav(new XMLDocument(xmir).inner());
    }

    private static Collection<String> names(final Node formation) {
        final Collection<String> taken = new ArrayList<>(0);
        new Xnav(formation).elements(Filter.withName("o")).forEach(
            attr -> attr.attribute("name").text().ifPresent(taken::add)
        );
        return taken;
    }
}
