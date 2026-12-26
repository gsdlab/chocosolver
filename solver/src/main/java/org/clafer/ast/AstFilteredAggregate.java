package org.clafer.ast;

/** An integer fold over distinct domain members, with neutral contributions for unselected members. */
public record AstFilteredAggregate(boolean product, AstLocal local, AstSetExpr domain,
        AstBoolExpr filter, AstSetExpr body) implements AstSetExpr {
    @Override public String toString() {
        return (product ? "product " : "sum ") + local + " : " + domain + " where " + filter + " | " + body;
    }
}
