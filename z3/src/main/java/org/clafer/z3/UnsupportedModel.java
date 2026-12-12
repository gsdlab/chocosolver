package org.clafer.z3;

import org.clafer.frontend.SourceSpan;

/** A source construct outside the current milestone, never an UNSAT result. */
public final class UnsupportedModel extends IllegalArgumentException {
    private final SourceSpan span;

    public UnsupportedModel(SourceSpan span, String feature) {
        super(span.line() + ":" + span.column() + ": Z3 static milestone does not support " + feature);
        this.span = span;
    }

    public SourceSpan span() { return span; }
}
