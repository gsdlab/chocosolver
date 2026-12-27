package org.clafer.ir.analysis.deduction;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrMinus;
import org.clafer.ir.IrMul;

/**
 * Exact {@link BigInteger} inverse bounds deduction for {@link IrMul} chains
 * (including squares, powers, constant scalings, and variable products).
 *
 * @author jimmy
 */
class MulDeducer implements IntDeducer<IrMul> {

    private static final BigInteger MAX_HOLE_DOMAIN_SIZE = BigInteger.valueOf(1024);
    private static final BigInteger MAX_HOLE_DOMAIN_SPAN = BigInteger.valueOf(1 << 16);

    @Override
    public void deduce(IrMul ir, Domain domain, Deduction deduction) {
        if (domain.isEmpty()) {
            deduction.fail();
        }
        BigInteger lo = BigInteger.valueOf(domain.getLowBound());
        BigInteger hi = BigInteger.valueOf(domain.getHighBound());
        BigInteger[] updated = deduction.recordMulRange(ir, lo, hi);
        if (updated != null) {
            deduceRange(ir, updated[0], updated[1], deduction);
        }
    }

    static void deduceNonZero(IrMul ir, Deduction deduction) {
        List<IrIntExpr> factors = new ArrayList<>();
        List<Integer> exps = new ArrayList<>();
        BigInteger[] coeff = new BigInteger[]{BigInteger.ONE};
        collectFactors(ir, factors, exps, coeff);
        if (coeff[0].signum() == 0) {
            deduction.fail();
        }
        for (IrIntExpr factor : factors) {
            enforceNonZero(factor, factor.getLowBoundBig(), factor.getHighBoundBig(), deduction);
        }
    }

    static void deduceRange(IrMul ir, BigInteger lo, BigInteger hi, Deduction deduction) {
        if (lo.compareTo(hi) > 0) {
            deduction.fail();
        }
        List<IrIntExpr> factors = new ArrayList<>();
        List<Integer> exps = new ArrayList<>();
        BigInteger[] coeffHolder = new BigInteger[]{BigInteger.ONE};
        collectFactors(ir, factors, exps, coeffHolder);
        BigInteger coeff = coeffHolder[0];

        if (coeff.signum() == 0) {
            if (lo.signum() > 0 || hi.signum() < 0) {
                deduction.fail();
            }
            return;
        }

        BigInteger targetLo;
        BigInteger targetHi;
        if (coeff.signum() > 0) {
            targetLo = ceilDivBig(lo, coeff);
            targetHi = floorDivBig(hi, coeff);
        } else {
            targetLo = ceilDivBig(hi, coeff);
            targetHi = floorDivBig(lo, coeff);
        }
        if (targetLo.compareTo(targetHi) > 0) {
            deduction.fail();
        }
        if (factors.isEmpty()) {
            if (BigInteger.ONE.compareTo(targetLo) < 0 || BigInteger.ONE.compareTo(targetHi) > 0) {
                deduction.fail();
            }
            return;
        }

        int m = factors.size();
        BigInteger[][] pBounds = new BigInteger[m][];
        for (int i = 0; i < m; i++) {
            pBounds[i] = powerBounds(factors.get(i), exps.get(i));
        }

        // Case 1: for each factor group whose remaining product has known strict sign
        // (including single-variable powers like z^2, z^3 where remaining product is [1, 1]),
        // invert the interval product and apply exact k-th root bounds.
        for (int i = 0; i < m; i++) {
            BigInteger[] other = otherProductBounds(pBounds, i);
            if (other[0].signum() > 0) {
                BigInteger minPow = targetLo.signum() >= 0
                        ? ceilDivBig(targetLo, other[1]) : ceilDivBig(targetLo, other[0]);
                BigInteger maxPow = targetHi.signum() >= 0
                        ? floorDivBig(targetHi, other[0]) : floorDivBig(targetHi, other[1]);
                if (minPow.compareTo(maxPow) > 0) {
                    deduction.fail();
                }
                enforcePowerRange(factors.get(i), exps.get(i), minPow, maxPow, deduction);
            } else if (other[1].signum() < 0) {
                BigInteger minPow = targetHi.signum() <= 0
                        ? ceilDivBig(targetHi, other[0]) : ceilDivBig(targetHi, other[1]);
                BigInteger maxPow = targetLo.signum() <= 0
                        ? floorDivBig(targetLo, other[1]) : floorDivBig(targetLo, other[0]);
                if (minPow.compareTo(maxPow) > 0) {
                    deduction.fail();
                }
                enforcePowerRange(factors.get(i), exps.get(i), minPow, maxPow, deduction);
            }
        }

        // Case 2: product cannot be 0 (targetLo > 0 or targetHi < 0).
        // Every factor must be nonzero and bounded in magnitude by max(|targetLo|, |targetHi|).
        if (targetLo.signum() > 0 || targetHi.signum() < 0) {
            BigInteger maxAbsTarget = targetLo.abs().max(targetHi.abs());
            BigInteger cap = maxAbsTarget.add(BigInteger.ONE);
            BigInteger[] minAbsPow = new BigInteger[m];
            for (int i = 0; i < m; i++) {
                IrIntExpr f = factors.get(i);
                BigInteger fLo = f.getLowBoundBig();
                BigInteger fHi = f.getHighBoundBig();
                BigInteger base;
                if (fLo.signum() > 0) {
                    base = fLo;
                } else if (fHi.signum() < 0) {
                    base = fHi.negate();
                } else {
                    base = BigInteger.ONE;
                }
                minAbsPow[i] = cappedPow(base, exps.get(i), cap);
            }
            for (int i = 0; i < m; i++) {
                BigInteger otherMin = BigInteger.ONE;
                for (int j = 0; j < m; j++) {
                    if (j == i) {
                        continue;
                    }
                    otherMin = otherMin.multiply(minAbsPow[j]);
                    if (otherMin.compareTo(cap) >= 0) {
                        otherMin = cap;
                        break;
                    }
                }
                BigInteger maxPowAbs = maxAbsTarget.divide(otherMin);
                if (maxPowAbs.signum() == 0) {
                    deduction.fail();
                }
                BigInteger maxFactorAbs = floorRootBig(maxPowAbs, exps.get(i));
                if (maxFactorAbs.signum() == 0) {
                    deduction.fail();
                }
                IrIntExpr factor = factors.get(i);
                deduction.withinBigRange(factor, maxFactorAbs.negate(), maxFactorAbs);
                enforceNonZero(factor,
                        factor.getLowBoundBig().max(maxFactorAbs.negate()),
                        factor.getHighBoundBig().min(maxFactorAbs),
                        deduction);
            }
        } else if (targetLo.signum() == 0 && targetHi.signum() == 0) {
            // Case 3: product must be 0.
            IrIntExpr soleZero = null;
            boolean multipleZeros = false;
            for (int i = 0; i < m; i++) {
                IrIntExpr f = factors.get(i);
                if (canBeZero(f)) {
                    if (soleZero == null) {
                        soleZero = f;
                    } else {
                        multipleZeros = true;
                        break;
                    }
                }
            }
            if (soleZero == null) {
                deduction.fail();
            }
            if (!multipleZeros) {
                deduction.equal(soleZero, 0);
            }
        }
    }

    private static void collectFactors(
            IrIntExpr expr,
            List<IrIntExpr> vars,
            List<Integer> exps,
            BigInteger[] coeff) {
        if (expr.isConstant()) {
            coeff[0] = coeff[0].multiply(BigInteger.valueOf(expr.getLowBound()));
            return;
        }
        if (expr instanceof IrMinus minus) {
            coeff[0] = coeff[0].negate();
            collectFactors(minus.getExpr(), vars, exps, coeff);
            return;
        }
        if (expr instanceof IrMul mul) {
            collectFactors(mul.getMultiplicand(), vars, exps, coeff);
            collectFactors(mul.getMultiplier(), vars, exps, coeff);
            return;
        }
        for (int i = 0; i < vars.size(); i++) {
            if (vars.get(i).equals(expr)) {
                exps.set(i, exps.get(i) + 1);
                return;
            }
        }
        vars.add(expr);
        exps.add(1);
    }

    private static boolean canBeZero(IrIntExpr expr) {
        if (expr.getLowBoundBig().signum() > 0 || expr.getHighBoundBig().signum() < 0) {
            return false;
        }
        return !expr.hasExactIntDomain() || expr.getDomain().contains(0);
    }

    private static void enforceNonZero(
            IrIntExpr factor,
            BigInteger lo,
            BigInteger hi,
            Deduction deduction) {
        if (lo.compareTo(hi) > 0) {
            deduction.fail();
        }
        if (lo.signum() > 0 || hi.signum() < 0) {
            return;
        }
        if (lo.signum() == 0 && hi.signum() == 0) {
            deduction.fail();
        }
        if (lo.signum() == 0) {
            deduction.withinBigRange(factor, BigInteger.ONE, hi);
        } else if (hi.signum() == 0) {
            deduction.withinBigRange(factor, lo, BigInteger.ONE.negate());
        } else if (factor.hasExactIntDomain() && factor.getDomain().contains(0)) {
            BigInteger size = hi.subtract(lo).add(BigInteger.ONE);
            BigInteger span = hi.subtract(lo);
            if (size.compareTo(MAX_HOLE_DOMAIN_SIZE) <= 0
                    && span.compareTo(MAX_HOLE_DOMAIN_SPAN) <= 0) {
                Domain bounded = factor.getDomain().boundBetween(lo.intValueExact(), hi.intValueExact());
                deduction.within(factor, bounded.remove(0));
            }
        }
    }

    private static void enforcePowerRange(
            IrIntExpr factor,
            int exp,
            BigInteger minPow,
            BigInteger maxPow,
            Deduction deduction) {
        if ((exp & 1) == 1) {
            BigInteger minF = oddCeilRootBig(minPow, exp);
            BigInteger maxF = oddFloorRootBig(maxPow, exp);
            deduction.withinBigRange(factor, minF, maxF);
            return;
        }
        if (maxPow.signum() < 0) {
            deduction.fail();
        }
        BigInteger maxAbs = floorRootBig(maxPow, exp);
        BigInteger minAbs = minPow.signum() > 0 ? ceilRootBig(minPow, exp) : BigInteger.ZERO;
        if (minAbs.compareTo(maxAbs) > 0) {
            deduction.fail();
        }
        deduction.withinBigRange(factor, maxAbs.negate(), maxAbs);
        if (minAbs.signum() > 0) {
            BigInteger fLo = factor.getLowBoundBig().max(maxAbs.negate());
            BigInteger fHi = factor.getHighBoundBig().min(maxAbs);
            if (fLo.compareTo(fHi) > 0) {
                deduction.fail();
            }
            if (fHi.compareTo(minAbs) < 0) {
                deduction.withinBigRange(factor, fLo, minAbs.negate());
            } else if (fLo.compareTo(minAbs.negate()) > 0) {
                deduction.withinBigRange(factor, minAbs, fHi);
            } else if (factor.hasExactIntDomain()) {
                BigInteger negLo = fLo;
                BigInteger negHi = minAbs.negate();
                BigInteger posLo = minAbs;
                BigInteger posHi = fHi;
                BigInteger negCount = negHi.subtract(negLo).add(BigInteger.ONE).max(BigInteger.ZERO);
                BigInteger posCount = posHi.subtract(posLo).add(BigInteger.ONE).max(BigInteger.ZERO);
                BigInteger totalSize = negCount.add(posCount);
                BigInteger span = posHi.subtract(negLo);
                if (totalSize.compareTo(MAX_HOLE_DOMAIN_SIZE) <= 0
                        && span.compareTo(MAX_HOLE_DOMAIN_SPAN) <= 0) {
                    Domain negPart = negCount.signum() > 0
                            ? Domains.boundDomain(negLo.intValueExact(), negHi.intValueExact())
                            : Domains.EmptyDomain;
                    Domain posPart = posCount.signum() > 0
                            ? Domains.boundDomain(posLo.intValueExact(), posHi.intValueExact())
                            : Domains.EmptyDomain;
                    deduction.within(factor, negPart.union(posPart));
                }
            }
        }
    }

    private static BigInteger[] powerBounds(IrIntExpr expr, int exp) {
        BigInteger lo = expr.getLowBoundBig();
        BigInteger hi = expr.getHighBoundBig();
        if (exp == 1) {
            return new BigInteger[]{lo, hi};
        }
        if ((exp & 1) == 1) {
            return new BigInteger[]{lo.pow(exp), hi.pow(exp)};
        }
        if (lo.signum() <= 0 && hi.signum() >= 0) {
            BigInteger minVal = canBeZero(expr) ? BigInteger.ZERO : BigInteger.ONE;
            return new BigInteger[]{minVal, lo.pow(exp).max(hi.pow(exp))};
        }
        if (lo.signum() > 0) {
            return new BigInteger[]{lo.pow(exp), hi.pow(exp)};
        }
        return new BigInteger[]{hi.pow(exp), lo.pow(exp)};
    }

    private static BigInteger[] otherProductBounds(BigInteger[][] pBounds, int skip) {
        BigInteger lo = BigInteger.ONE;
        BigInteger hi = BigInteger.ONE;
        for (int i = 0; i < pBounds.length; i++) {
            if (i == skip) {
                continue;
            }
            BigInteger[] pb = pBounds[i];
            BigInteger p1 = lo.multiply(pb[0]);
            BigInteger p2 = lo.multiply(pb[1]);
            BigInteger p3 = hi.multiply(pb[0]);
            BigInteger p4 = hi.multiply(pb[1]);
            lo = p1.min(p2).min(p3.min(p4));
            hi = p1.max(p2).max(p3.max(p4));
        }
        return new BigInteger[]{lo, hi};
    }

    private static BigInteger cappedPow(BigInteger base, int exp, BigInteger cap) {
        if (base.compareTo(BigInteger.ONE) <= 0) {
            return base;
        }
        BigInteger res = BigInteger.ONE;
        for (int i = 0; i < exp; i++) {
            res = res.multiply(base);
            if (res.compareTo(cap) >= 0) {
                return cap;
            }
        }
        return res;
    }

    static BigInteger floorDivBig(BigInteger num, BigInteger den) {
        BigInteger[] qr = num.divideAndRemainder(den);
        if (qr[1].signum() != 0 && (num.signum() ^ den.signum()) < 0) {
            return qr[0].subtract(BigInteger.ONE);
        }
        return qr[0];
    }

    static BigInteger ceilDivBig(BigInteger num, BigInteger den) {
        BigInteger[] qr = num.divideAndRemainder(den);
        if (qr[1].signum() != 0 && (num.signum() ^ den.signum()) >= 0) {
            return qr[0].add(BigInteger.ONE);
        }
        return qr[0];
    }

    static BigInteger floorRootBig(BigInteger n, int k) {
        if (n.signum() <= 0) {
            return BigInteger.ZERO;
        }
        if (k == 1) {
            return n;
        }
        if (k == 2) {
            return n.sqrt();
        }
        int bits = (n.bitLength() + k - 1) / k;
        BigInteger lo = BigInteger.ZERO;
        BigInteger hi = BigInteger.ONE.shiftLeft(bits);
        while (lo.compareTo(hi) < 0) {
            BigInteger mid = lo.add(hi).add(BigInteger.ONE).shiftRight(1);
            if (mid.pow(k).compareTo(n) <= 0) {
                lo = mid;
            } else {
                hi = mid.subtract(BigInteger.ONE);
            }
        }
        return lo;
    }

    static BigInteger ceilRootBig(BigInteger n, int k) {
        if (n.signum() <= 0) {
            return BigInteger.ZERO;
        }
        BigInteger r = floorRootBig(n, k);
        return r.pow(k).compareTo(n) < 0 ? r.add(BigInteger.ONE) : r;
    }

    static BigInteger oddFloorRootBig(BigInteger n, int k) {
        return n.signum() >= 0 ? floorRootBig(n, k) : ceilRootBig(n.negate(), k).negate();
    }

    static BigInteger oddCeilRootBig(BigInteger n, int k) {
        return n.signum() >= 0 ? ceilRootBig(n, k) : floorRootBig(n.negate(), k).negate();
    }
}
