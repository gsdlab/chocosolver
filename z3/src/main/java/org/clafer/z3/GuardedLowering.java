package org.clafer.z3;

/** Shared lowering keeps declaration guards distinct from source implications. */
final class GuardedLowering extends org.clafer.frontend.GuardedCore {
    /** {@link ExpressionEncoder} captures the occurrences of the values, and knows their types. */
    @Override protected boolean lowersValueAggregates() { return false; }
}
