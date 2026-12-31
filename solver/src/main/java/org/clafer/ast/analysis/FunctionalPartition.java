package org.clafer.ast.analysis;

import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.common.Check;

/**
 * Describes a concrete unique-reference Clafer whose instances are functionally
 * partitioned by their reference targets via a hard top-level quantifier of the
 * form {@code all v : T | one s : P | v in s.r.dref} (total) or
 * {@code all v : T | lone s : P | v in s.r.dref} (partial).
 */
public record FunctionalPartition(
        AstConcreteClafer clafer,
        AstClafer parent,
        AstClafer target,
        boolean total) {

    public FunctionalPartition {
        Check.notNull(clafer);
        Check.notNull(parent);
        Check.notNull(target);
    }
}
