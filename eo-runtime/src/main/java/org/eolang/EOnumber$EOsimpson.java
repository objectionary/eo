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

    /**
     * Middle sample weight.
     */
    private static final double MIDDLE_WEIGHT = 4.0;

    /**
     * Simpson divisor.
     */
    private static final double DIVISOR = 6.0;

    /**
     * Ctor.
     */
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
        final double result;
        if (EOnumber$EOsimpson.finite(width)
            && EOnumber$EOsimpson.finite(first)
            && EOnumber$EOsimpson.finite(central)
            && EOnumber$EOsimpson.finite(last)) {
            result = EOnumber$EOsimpson.summed(width, first, central, last);
        } else {
            result = width * (first + (EOnumber$EOsimpson.MIDDLE_WEIGHT * central + last))
                / EOnumber$EOsimpson.DIVISOR;
        }
        return result;
    }

    private static double summed(final double width, final double first,
        final double central, final double last) {
        final double sum = first + (EOnumber$EOsimpson.MIDDLE_WEIGHT * central + last);
        final double result;
        if (Double.isFinite(sum)) {
            result = EOnumber$EOsimpson.plain(width, sum);
        } else {
            result = EOnumber$EOsimpson.scaled(width, first, central, last);
        }
        return result;
    }

    private static double plain(final double width, final double sum) {
        final double direct = sum * width / EOnumber$EOsimpson.DIVISOR;
        final double result;
        if (Double.isFinite(direct) && Math.abs(direct) >= Double.MIN_NORMAL) {
            result = direct;
        } else {
            result = EOnumber$EOsimpson.normalized(width, sum);
        }
        return result;
    }

    private static double normalized(final double width, final double sum) {
        final double result;
        if (width == 0.0 || sum == 0.0) {
            result = width * sum / EOnumber$EOsimpson.DIVISOR;
        } else {
            final int expw = Math.getExponent(width);
            final int exps = Math.getExponent(sum);
            result = Math.scalb(
                Math.scalb(width, -expw) * Math.scalb(sum, -exps)
                    / EOnumber$EOsimpson.DIVISOR,
                expw + exps
            );
        }
        return result;
    }

    private static double scaled(final double width, final double first,
        final double central, final double last) {
        final double[] left = EOnumber$EOsimpson.product(width, first);
        final double[] mid = EOnumber$EOsimpson.product(width, central);
        final double[] right = EOnumber$EOsimpson.product(width, last);
        int peak = Integer.MIN_VALUE;
        if (left[0] != 0.0) {
            peak = Math.max(peak, (int) left[1]);
        }
        if (mid[0] != 0.0) {
            peak = Math.max(peak, (int) mid[1]);
        }
        if (right[0] != 0.0) {
            peak = Math.max(peak, (int) right[1]);
        }
        final double result;
        if (peak == Integer.MIN_VALUE) {
            result = 0.0;
        } else {
            double total = 0.0;
            if (left[0] != 0.0) {
                total += left[0] * Math.scalb(1.0, (int) (left[1] - peak));
            }
            if (mid[0] != 0.0) {
                total += EOnumber$EOsimpson.MIDDLE_WEIGHT * mid[0]
                    * Math.scalb(1.0, (int) (mid[1] - peak));
            }
            if (right[0] != 0.0) {
                total += right[0] * Math.scalb(1.0, (int) (right[1] - peak));
            }
            result = Math.scalb(total / EOnumber$EOsimpson.DIVISOR, peak);
        }
        return result;
    }

    private static boolean finite(final double value) {
        return !Double.isNaN(value) && !Double.isInfinite(value);
    }

    private static double[] product(final double width, final double sample) {
        final double sig;
        final int exp;
        if (width == 0.0 || sample == 0.0) {
            sig = 0.0;
            exp = 0;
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
