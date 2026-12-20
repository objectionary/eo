/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import java.util.Map;
import java.util.Set;

/**
 * What the walk tells of each place (design doc 5.1), ready to be written.
 *
 * <p>For each place, every set of labels one copy says there, joined by a
 * tab, with the number of copies that say it; for each formation, what its
 * copies reduce to, the labels joined by a space, with the number of copies,
 * and for each {@code ^}, or object a name is read off, that names a copy
 * that reduces to something else, what the copies in it reduce to; for
 * each argument, the one void it lands in; for each formation with
 * study copies among the copies of it that count, how many of them are
 * study copies; and the places of the voids, the {@code ρ} left out, whose
 * rows the least object of #10151 is written on, each with the labels of
 * its row that name a copy leaving a void other than {@code φ} unbound
 * (#10221), and those of them their owners never touch (#10242).</p>
 *
 * @param sets The sets of labels, by place
 * @param reduction What the copies reduce to, by formation, by {@code ^},
 *  or by object a name is read off
 * @param lands The void each argument lands in, by place
 * @param study The study copies that count, by formation
 * @param voids The labels that name a copy with a void left unbound, by
 *  place of a void, the {@code ρ} left out
 * @param idle The places of the voids their owners never touch
 * @since 0.76.0
 */
record Told(
    Map<String, Map<String, Integer>> sets,
    Map<String, Map<String, Integer>> reduction,
    Map<String, String> lands,
    Map<String, Integer> study,
    Map<String, Set<String>> voids,
    Set<String> idle
) {
}
