/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

/**
 * Number.simpson object.
 *
 * @since 0.78.0
 * @checkstyle IllegalIdentifierNameCheck (6 lines)
 * @checkstyle TypeNameCheck (5 lines)
 */
@XmirObject(oname = "number.simpson")
@SuppressWarnings("PMD.AvoidDollarSigns")
public final class EOnumber$EOsimpson extends PhDefault implements Atom {

    /** Middle sample weight. */
    private static final double MIDDLE_WEIGHT = 4.0;

    /** Simpson divisor. */
    private static final double DIVISOR = 6.0;

    /** Ctor. */
    public EOnumber$EOsimpson() {
        super(new Attrs(
            new Attr(Phi.RHO, new AtRho()),
            new Attr("a"),
            new Attr("b"),
            new Attr("c")
        ));
    }

    @Override
    public Phi lambda() {
        return new Data.ToPhi(
            EOnumber$EOsimpson.simpson(
                new Numeric(Expect.at(this, Phi.RHO)).it(),
                new Numeric(this.expected("a")).it(),
                new Numeric(this.expected("b")).it(),
                new Numeric(this.expected("c")).it()
            )
        );
    }

    private static double simpson(final double width, final double first,
        final double central, final double last) {
        final double sum = first + (EOnumber$EOsimpson.MIDDLE_WEIGHT * central + last);
        final double result;
        if (Double.isFinite(first) && Double.isFinite(central) && Double.isFinite(last)) {
            result = EOnumber$EOsimpson.plain(width, sum, first, central, last);
        } else {
            result = width * sum / EOnumber$EOsimpson.DIVISOR;
        }
        return result;
    }

    private static double plain(final double width, final double sum,
        final double first, final double central, final double last) {
        final double result;
        if (Double.isNaN(sum) || Double.isInfinite(sum)) {
            result = EOnumber$EOsimpson.scaled(width, first, central, last);
        } else {
            final double direct = sum * width / EOnumber$EOsimpson.DIVISOR;
            if (Double.isFinite(direct) && Math.abs(direct) >= Double.MIN_NORMAL) {
                result = direct;
            } else {
                final int expw = Math.getExponent(width);
                final int exps = Math.getExponent(sum);
                result = Math.scalb(
                    Math.scalb(width, -expw) * Math.scalb(sum, -exps)
                        / EOnumber$EOsimpson.DIVISOR,
                    expw + exps
                );
            }
        }
        return result;
    }

    private static double scaled(final double width, final double first,
        final double central, final double last) {
        final double[] left = EOnumber$EOsimpson.product(width, first);
        final double[] mid = EOnumber$EOsimpson.product(width, central);
        final double[] right = EOnumber$EOsimpson.product(width, last);
        final int peak = Math.max((int) left[1], Math.max((int) mid[1], (int) right[1]));
        return Math.scalb(
            (left[0] * Math.scalb(1.0, (int) (left[1] - peak))
                + EOnumber$EOsimpson.MIDDLE_WEIGHT * mid[0]
                * Math.scalb(1.0, (int) (mid[1] - peak))
                + right[0] * Math.scalb(1.0, (int) (right[1] - peak)))
                / EOnumber$EOsimpson.DIVISOR,
            peak
        );
    }

    private static double[] product(final double width, final double sample) {
        final double sig;
        final int exp;
        if (width == 0.0 || sample == 0.0) {
            sig = 0.0;
            exp = Integer.MIN_VALUE;
        } else {
            final int expw = Math.getExponent(width);
            final int exps = Math.getExponent(sample);
            final double raw = Math.scalb(width, -expw) * Math.scalb(sample, -exps);
            final int pow = expw + exps;
            if (Math.abs(raw) >= 2.0) {
                sig = raw / 2.0;
                exp = pow + 1;
            } else {
                sig = raw;
                exp = pow;
            }
        }
        return new double[]{sig, exp};
    }
}
