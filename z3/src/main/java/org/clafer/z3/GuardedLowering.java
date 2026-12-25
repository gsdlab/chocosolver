package org.clafer.z3;

/** Shared lowering keeps declaration guards distinct from source implications. */
final class GuardedLowering extends org.clafer.frontend.GuardedCore {
    @Override public org.clafer.frontend.Ir.Model lower(org.clafer.frontend.ToIr.Result input, boolean temporal) {
        var model = new IntegerQuantifiers().lower(input.model());
        return super.lower(new org.clafer.frontend.ToIr.Result(model, input.diagnostics(), input.errors(),
                input.scopes(), input.files(), input.names()), temporal);
    }

    /** {@link ExpressionEncoder} captures the occurrences of the values, and knows their types. */
    @Override protected boolean lowersValueAggregates() { return false; }
}
