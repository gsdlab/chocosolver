package org.clafer.frontend;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import org.clafer.frontend.Syntax.*;

/**
 * Evaluates compile-time constant integer and boolean expressions for
 * indexed clafer dimensions, subscripts/slices, static {@code for} bounds,
 * static {@code if} conditions, parameterized cardinalities, and template
 * arguments.
 */
final class ConstEval {

    private ConstEval() {
    }

    /**
     * A compile-time value bound to a template parameter or {@code for}-loop variable.
     */
    sealed interface Value permits IntVal, TypeVal {
    }

    record IntVal(long value) implements Value {
    }

    record TypeVal(Exp exp, String canonicalKey) implements Value {
    }

    static final class EvalException extends RuntimeException {
        private static final long serialVersionUID = 1L;
        final transient Diagnostic diagnostic;

        EvalException(SourceSpan span, String message) {
            super(message, null, false, false);
            this.diagnostic = new Diagnostic(span, message);
        }
    }

    static long evalInt(Exp exp, Map<String, Value> env) {
        return evalInt(exp, env, "Compile-time integer expression");
    }

    static long evalInt(Exp exp, Map<String, Value> env, String context) {
        return switch (exp) {
            case Literal l -> {
                if (l.kind() != LiteralKind.Int) {
                    throw new EvalException(l.span(), context + " must be an integer, got " + l.text());
                }
                try {
                    yield BitVec.parseIntegerLiteral(l.text()).longValueExact();
                } catch (ArithmeticException | NumberFormatException e) {
                    throw new EvalException(l.span(), "Integer literal out of range: " + l.text());
                }
            }
            case ClaferId id -> {
                if (id.name().path().size() != 1) {
                    throw new EvalException(id.span(), context + " cannot reference qualified name '"
                            + SyntaxPrinter.print(id).trim() + "'");
                }
                String name = id.name().path().get(0).text();
                Value val = env.get(name);
                if (val == null) {
                    throw new EvalException(id.span(), context + " requires a compile-time integer constant"
                            + " (unbound identifier '" + name + "')");
                }
                if (val instanceof IntVal iv) {
                    yield iv.value();
                }
                TypeVal tv = (TypeVal) val;
                throw new EvalException(id.span(), context + " requires an integer, but parameter '" + name
                        + "' is bound to type '" + tv.canonicalKey() + "'");
            }
            case Unary u -> switch (u.op()) {
                case Minus -> {
                    long v = evalInt(u.exp(), env, context);
                    try {
                        yield Math.negateExact(v);
                    } catch (ArithmeticException e) {
                        throw new EvalException(u.span(), "Integer overflow negating " + v);
                    }
                }
                case GMin -> evalMinMax(u.exp(), env, context, true, u.span());
                case GMax -> evalMinMax(u.exp(), env, context, false, u.span());
                default -> throw new EvalException(u.span(), context + " does not support unary operator '"
                        + u.op().syntax() + "'");
            };
            case Binary b -> switch (b.op()) {
                case Add, Sub, Mul, Div, Rem -> {
                    long left = evalInt(b.left(), env, context);
                    long right = evalInt(b.right(), env, context);
                    try {
                        yield switch (b.op()) {
                            case Add -> Math.addExact(left, right);
                            case Sub -> Math.subtractExact(left, right);
                            case Mul -> Math.multiplyExact(left, right);
                            case Div -> {
                                if (right == 0) {
                                    throw new EvalException(b.span(), "Division by zero in compile-time expression");
                                }
                                if (left == Long.MIN_VALUE && right == -1) {
                                    throw new EvalException(b.span(), "Integer overflow in compile-time division");
                                }
                                yield left / right;
                            }
                            case Rem -> {
                                if (right == 0) {
                                    throw new EvalException(b.span(), "Remainder by zero in compile-time expression");
                                }
                                yield left % right;
                            }
                            default -> throw new IllegalStateException();
                        };
                    } catch (ArithmeticException e) {
                        throw new EvalException(b.span(), "Integer overflow in compile-time expression");
                    }
                }
                default -> throw new EvalException(b.span(), context + " does not support operator '"
                        + b.op().syntax() + "'");
            };
            case IfThenElse ite -> evalBool(ite.condition(), env)
                    ? evalInt(ite.then(), env, context)
                    : evalInt(ite.otherwise(), env, context);
            default -> throw new EvalException(exp.span(), context + " must be a compile-time integer constant");
        };
    }

    private static long evalMinMax(Exp exp, Map<String, Value> env, String context, boolean min, SourceSpan span) {
        List<Exp> items = new ArrayList<>();
        flattenUnion(exp, items);
        if (items.isEmpty()) {
            throw new EvalException(span, "Empty argument to '" + (min ? "min" : "max") + "'");
        }
        long acc = evalInt(items.get(0), env, context);
        for (int i = 1; i < items.size(); i++) {
            long v = evalInt(items.get(i), env, context);
            acc = min ? Math.min(acc, v) : Math.max(acc, v);
        }
        return acc;
    }

    private static void flattenUnion(Exp exp, List<Exp> out) {
        if (exp instanceof Binary b && (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom)) {
            flattenUnion(b.left(), out);
            flattenUnion(b.right(), out);
        } else {
            out.add(exp);
        }
    }

    static boolean evalBool(Exp exp, Map<String, Value> env) {
        return switch (exp) {
            case Unary u when u.op() == UnaryOp.Neg -> !evalBool(u.exp(), env);
            case Binary b -> switch (b.op()) {
                case And -> evalBool(b.left(), env) && evalBool(b.right(), env);
                case Or -> evalBool(b.left(), env) || evalBool(b.right(), env);
                case Xor -> evalBool(b.left(), env) ^ evalBool(b.right(), env);
                case Implies -> !evalBool(b.left(), env) || evalBool(b.right(), env);
                case Iff -> evalBool(b.left(), env) == evalBool(b.right(), env);
                case Eq -> evalInt(b.left(), env, "Compile-time comparison")
                        == evalInt(b.right(), env, "Compile-time comparison");
                case Neq -> evalInt(b.left(), env, "Compile-time comparison")
                        != evalInt(b.right(), env, "Compile-time comparison");
                case Lt -> evalInt(b.left(), env, "Compile-time comparison")
                        < evalInt(b.right(), env, "Compile-time comparison");
                case Lte -> evalInt(b.left(), env, "Compile-time comparison")
                        <= evalInt(b.right(), env, "Compile-time comparison");
                case Gt -> evalInt(b.left(), env, "Compile-time comparison")
                        > evalInt(b.right(), env, "Compile-time comparison");
                case Gte -> evalInt(b.left(), env, "Compile-time comparison")
                        >= evalInt(b.right(), env, "Compile-time comparison");
                default -> throw new EvalException(b.span(),
                        "Compile-time boolean condition does not support operator '" + b.op().syntax() + "'");
            };
            case IfThenElse ite -> evalBool(ite.condition(), env)
                    ? evalBool(ite.then(), env)
                    : evalBool(ite.otherwise(), env);
            default -> throw new EvalException(exp.span(), "Expected a compile-time boolean condition");
        };
    }

    /**
     * Attempts to evaluate {@code exp} as a compile-time integer constant.
     * Returns empty if {@code exp} is a type/clafer expression (such as a clafer
     * name, path, or template application) rather than an integer constant.
     * Throws {@link EvalException} if {@code exp} is clearly an arithmetic
     * expression that failed (e.g. division by zero, overflow, or unbound
     * identifier inside arithmetic).
     */
    static Optional<Long> tryEvalIntArg(Exp exp, Map<String, Value> env) {
        if (exp instanceof IfThenElse ite) {
            return evalBool(ite.condition(), env)
                    ? tryEvalIntArg(ite.then(), env)
                    : tryEvalIntArg(ite.otherwise(), env);
        }
        if (isTypeLikeArg(exp, env)) {
            return Optional.empty();
        }
        return Optional.of(evalInt(exp, env, "Template integer argument"));
    }

    /**
     * Evaluates any outermost compile-time {@code if ... then ... else ...}
     * conditional wrapping a template type argument, returning only the taken
     * branch so untaken branches are never instantiated.
     */
    static Exp resolveStaticIfArg(Exp exp, Map<String, Value> env) {
        while (exp instanceof IfThenElse ite) {
            exp = evalBool(ite.condition(), env) ? ite.then() : ite.otherwise();
        }
        return exp;
    }

    private static boolean isTypeLikeArg(Exp exp, Map<String, Value> env) {
        return switch (exp) {
            case TemplateApp t -> true;
            case IndexExp ix -> true;
            case ClaferId id -> {
                if (id.name().path().size() != 1) {
                    yield true;
                }
                Value v = env.get(id.name().path().get(0).text());
                yield v == null || v instanceof TypeVal;
            }
            case Binary b -> b.op() == BinaryOp.Join
                    || b.op() == BinaryOp.Union
                    || b.op() == BinaryOp.UnionCom
                    || b.op() == BinaryOp.Difference
                    || b.op() == BinaryOp.Intersection
                    || b.op() == BinaryOp.IntersectionDeprecated
                    || b.op() == BinaryOp.BitAnd
                    || b.op() == BinaryOp.Domain
                    || b.op() == BinaryOp.Range;
            default -> false;
        };
    }

    /**
     * Converts a constant integer value into a {@link Syntax.Exp} preserving {@code span}.
     */
    static Exp toSyntaxInt(SourceSpan span, long value) {
        if (value < 0) {
            if (value == Long.MIN_VALUE) {
                return new Binary(span, BinaryOp.Sub,
                        new Unary(span, UnaryOp.Minus, new Literal(span, LiteralKind.Int, "9223372036854775807")),
                        new Literal(span, LiteralKind.Int, "1"));
            }
            return new Unary(span, UnaryOp.Minus, new Literal(span, LiteralKind.Int, Long.toString(-value)));
        }
        return new Literal(span, LiteralKind.Int, Long.toString(value));
    }
}
