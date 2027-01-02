package org.clafer.ast.analysis;

import java.math.RoundingMode;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.function.Supplier;
import java.util.Set;
import org.clafer.assertion.Assertion;
import org.clafer.ast.AstArithm;
import org.clafer.ast.AstBoolArithm;
import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstCard;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstChildRelation;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstCompare;
import org.clafer.ast.AstConcat;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstConnected;
import org.clafer.ast.AstConstant;
import org.clafer.ast.AstConstraint;
import org.clafer.ast.AstDecimalClafer;
import org.clafer.ast.AstDecimalConstant;
import org.clafer.ast.AstDecl;
import org.clafer.ast.AstDifference;
import org.clafer.ast.AstDomainRestriction;
import org.clafer.ast.AstDowncast;
import org.clafer.ast.AstExpr;
import org.clafer.ast.AstGlobal;
import org.clafer.ast.AstIfThenElse;
import org.clafer.ast.AstIntClafer;
import org.clafer.ast.AstIntersection;
import org.clafer.ast.AstInverse;
import org.clafer.ast.AstJoin;
import org.clafer.ast.AstJoinParent;
import org.clafer.ast.AstJoinRef;
import org.clafer.ast.AstLength;
import org.clafer.ast.AstLocal;
import org.clafer.ast.AstMax;
import org.clafer.ast.AstMembership;
import org.clafer.ast.AstMin;
import org.clafer.ast.AstMinus;
import org.clafer.ast.AstMod;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstNot;
import org.clafer.ast.AstParentRelation;
import org.clafer.ast.AstPrefix;
import org.clafer.ast.AstProduct;
import org.clafer.ast.AstQuantify;
import org.clafer.ast.AstFilteredAggregate;
import org.clafer.ast.AstRangeRestriction;
import org.clafer.ast.AstRef;
import org.clafer.ast.AstRefRelation;
import org.clafer.ast.AstSetExpr;
import org.clafer.ast.AstSetTest;
import org.clafer.ast.AstStringClafer;
import org.clafer.ast.AstStringConstant;
import org.clafer.ast.AstSuffix;
import org.clafer.ast.AstSum;
import org.clafer.ast.AstTernary;
import org.clafer.ast.AstThis;
import org.clafer.ast.AstTransitiveClosure;
import org.clafer.ast.AstUnion;
import org.clafer.ast.AstUpcast;
import org.clafer.ast.AstUtil;
import static org.clafer.ast.Asts.BoolType;
import static org.clafer.ast.Asts.DecimalType;
import static org.clafer.ast.Asts.IntType;
import static org.clafer.ast.Asts.StringType;
import static org.clafer.ast.Asts.arithm;
import static org.clafer.ast.Asts.card;
import static org.clafer.ast.Asts.compare;
import static org.clafer.ast.Asts.concat;
import static org.clafer.ast.Asts.constant;
import static org.clafer.ast.Asts.connected;
import static org.clafer.ast.Asts.decl;
import static org.clafer.ast.Asts.diff;
import static org.clafer.ast.Asts.domainRestriction;
import static org.clafer.ast.Asts.downcast;
import static org.clafer.ast.Asts.equal;
import static org.clafer.ast.Asts.ifThenElse;
import static org.clafer.ast.Asts.inter;
import static org.clafer.ast.Asts.inverse;
import static org.clafer.ast.Asts.join;
import static org.clafer.ast.Asts.joinParent;
import static org.clafer.ast.Asts.joinRef;
import static org.clafer.ast.Asts.length;
import static org.clafer.ast.Asts.max;
import static org.clafer.ast.Asts.membership;
import static org.clafer.ast.Asts.min;
import static org.clafer.ast.Asts.minus;
import static org.clafer.ast.Asts.mod;
import static org.clafer.ast.Asts.not;
import static org.clafer.ast.Asts.prefix;
import static org.clafer.ast.Asts.product;
import static org.clafer.ast.Asts.quantify;
import static org.clafer.ast.Asts.rangeRestriction;
import static org.clafer.ast.Asts.suffix;
import static org.clafer.ast.Asts.sum;
import static org.clafer.ast.Asts.test;
import static org.clafer.ast.Asts.transitiveClosure;
import static org.clafer.ast.Asts.union;
import static org.clafer.ast.Asts.upcast;
import org.clafer.ast.ProductType;
import org.clafer.frontend.SourceSpan;
import org.clafer.common.Check;
import org.clafer.common.Util;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;

/**
 * <p>
 * Type checks and creates explicit upcast nodes in the AST. When the
 * expressions are rewritten, the types need to be reanalyzed.
 * </p>
 * <pre>
 * abstract A
 *     a
 * abstract B : A
 *     b
 * C : B
 *     c
 * D : B
 *     d
 * </pre>
 * <p>
 * A lowest common supertype in this solver directly corresponds to how the
 * expression is stored as a set. For example, suppose there is an expression
 * that evaluates to {C0, D0}. Unfortunately, C0 is stored as 0 for the type C
 * and D0 is also stored as 0 for the type D. The way the solver does it is to
 * upcast both C0 and D0 to the type B, where C0 = B0 and D0 = B1 so the set
 * {C0, D0} can be stored as {B0, B1}, ie. {0, 1} in Choco-solver.
 * {@link Type#getCommonSupertype()} of each expression is the type used for
 * representing the set in Choco-solver.
 * </p>
 * <p>
 * Even though the expressions are stored as the common supertype, it is
 * sometimes necessary to reconvert it back to the subtype. For example,
 * consider the expression {@code (C ++ D).d}. {@code (C ++ D)} has the union
 * type {C, D} but is stored as the supertype B. The join {@code .d} is allowed
 * because D is in the union type of {@code (C ++ D)}, but since it is stored as
 * a set of B's, the set first needs to be downcasted to a set of D's before the
 * join can be performed. If the expression were {@code (C ++ D).a}, then the
 * set of B's would need to be upcasted to a set of A's. If the expression were
 * {@code (C ++ D).b} then no casting is required.
 * </p>
 *
 * @author jimmy
 */
public class TypeAnalyzer implements Analyzer {

    @Override
    public Analysis analyze(Analysis analysis) {
        Map<AstExpr, Type> typeMap = new IdentityHashMap<>();
        Scope scope = analysis.getScope();
        Set<AstClafer> instantiable = instantiableClafers(analysis.getModel());
        Map<AstConstraint, AstBoolExpr> typedConstraints = new HashMap<>();
        for (AstConstraint constraint : analysis.getConstraints()) {
            AstClafer clafer = constraint.getContext();
            TypeVisitor visitor = new TypeVisitor(Type.basicType(clafer), typeMap, scope);
            if (!instantiable.contains(clafer)) {
                // Constraints on abstract clafers with no concrete specializations
                // (or their nested children) are vacuous and compile to zero instances.
                typedConstraints.put(constraint, visitor.typeCheck(equal(constant(0), constant(0))).getExpr());
                continue;
            }
            TypedExpr<AstBoolExpr> typedConstraint = at(constraint.getSpan(),
                    () -> visitor.typeCheck(analysis.getExpr(constraint)));
            typedConstraints.put(constraint, typedConstraint.getExpr());
        }
        Map<Objective, AstSetExpr> objectives = analysis.getObjectiveExprs();
        Map<Objective, AstSetExpr> typedObjectives = new HashMap<>(objectives.size());
        for (Entry<Objective, AstSetExpr> objective : objectives.entrySet()) {
            TypeVisitor visitor = new TypeVisitor(Type.basicType(analysis.getModel().getAbstractRoot()), typeMap, scope);
            SourceSpan span = objective.getKey().getSpan();
            TypedExpr<AstSetExpr> typedObjective = at(span, () -> visitor.typeCheck(objective.getValue()));
            // A decimal objective optimizes the scaled decimal.
            if (!typedObjective.getCommonSupertype().isInt() && !typedObjective.getCommonSupertype().isDecimal()) {
                throw new TypeException(at(span, "Cannot optimize on " + typedObjective.getType()));
            }
            typedObjectives.put(objective.getKey(), typedObjective.getExpr());
        }
        Map<Assertion, AstBoolExpr> assertions = analysis.getAssertionExprs();
        Map<Assertion, AstBoolExpr> typedAssertions = new HashMap<>(assertions.size());
        for (Entry<Assertion, AstBoolExpr> assertion : assertions.entrySet()) {
            TypeVisitor visitor = new TypeVisitor(Type.basicType(analysis.getModel().getAbstractRoot()), typeMap, scope);
            SourceSpan span = assertion.getKey().getSpan();
            TypedExpr<AstBoolExpr> typedAssertion = at(span, () -> visitor.typeCheck(assertion.getValue()));
            if (!typedAssertion.getCommonSupertype().isBool()) {
                throw new TypeException(at(span, "Cannot assert on " + typedAssertion.getType()));
            }
            typedAssertions.put(assertion.getKey(), typedAssertion.getExpr());
        }
        return analysis.setTypeMap(typeMap)
                .setConstraintExprs(typedConstraints)
                .setObjectiveExprs(typedObjectives)
                .setAssertionExprs(typedAssertions);
    }

    private static Set<AstClafer> instantiableClafers(AstModel model) {
        Set<AstClafer> instantiable = new HashSet<>();
        instantiable.add(model.getRoot());
        instantiable.add(model.getAbstractRoot());
        instantiable.add(model.getTypeRoot());
        List<AstConcreteClafer> concretes = AstUtil.getConcreteClafers(model);
        List<AstAbstractClafer> abstracts = AstUtil.getAbstractClafers(model);
        boolean changed;
        do {
            changed = false;
            for (AstConcreteClafer concrete : concretes) {
                if (AstUtil.isTop(concrete) || instantiable.contains(concrete.getParent())) {
                    changed |= instantiable.add(concrete);
                }
            }
            for (AstAbstractClafer abstractClafer : abstracts) {
                if ((AstUtil.isTop(abstractClafer) || instantiable.contains(abstractClafer.getParent()))
                        && abstractClafer.getSubs().stream().anyMatch(instantiable::contains)) {
                    changed |= instantiable.add(abstractClafer);
                }
            }
        } while (changed);
        return instantiable;
    }

    private static String at(SourceSpan span, String message) {
        return span == null ? message : span.format(message);
    }

    /**
     * Type checks, prefixing a type error with the source position.
     */
    private static <T> T at(SourceSpan span, Supplier<T> typeCheck) {
        try {
            return typeCheck.get();
        } catch (TypeException e) {
            if (span == null) {
                throw e;
            }
            throw new TypeException(span.format(e.getMessage()), e);
        }
    }

    private static class TypeVisitor {

        private final Type context;
        private final Map<AstExpr, Type> typeMap;
        private final Scope scope;

        TypeVisitor(Type context, Map<AstExpr, Type> typeMap, Scope scope) {
            this.context = context;
            this.typeMap = typeMap;
            this.scope = scope;
        }

        private static boolean isNumber(TypedExpr<?> expr) {
            return expr.getType().isInt() || expr.getType().isDecimal();
        }

        private static boolean isDecimal(TypedExpr<?> expr) {
            return expr.getType().isDecimal();
        }

        /**
         * @return whether one expression is an integer and the other a decimal
         */
        private static boolean isMixedNumber(TypedExpr<?> left, TypedExpr<?> right) {
            return isNumber(left) && isNumber(right) && isDecimal(left) != isDecimal(right);
        }

        /**
         * The integer as a decimal: integer constants are scaled, other
         * integer expressions are multiplied by the decimal 1, which is exact.
         * Decimals stay as they are, so the lowering is the same when the
         * types are reanalyzed.
         *
         * @param expr an integer or a decimal
         * @return the decimal
         */
        private TypedExpr<AstSetExpr> toDecimal(TypedExpr<AstSetExpr> expr) {
            if (isDecimal(expr)) {
                return expr;
            }
            if (!expr.getType().isInt()) {
                throw new TypeException("Cannot convert " + expr.getType() + " to decimal");
            }
            if (expr.getExpr() instanceof AstConstant) {
                int[][] value = ((AstConstant) expr.getExpr()).value();
                if (value.length == 1) {
                    int[] scaled = new int[value[0].length];
                    for (int i = 0; i < scaled.length; i++) {
                        scaled[i] = scaleInt(value[0][i]);
                    }
                    return put(DecimalType, (AstSetExpr) constant(DecimalType, scaled));
                }
            }
            AstConstant decimalOne = constant(DecimalType, scope.getDecimalOne());
            put(DecimalType, decimalOne);
            return put(DecimalType, arithm(AstArithm.Op.Mul, expr.getExpr(), decimalOne));
        }

        private int scaleInt(int value) {
            long scaled = (long) value * scope.getDecimalOne();
            if (Math.abs(scaled) > Scope.MaxScaledDecimal) {
                throw new TypeException(value + " is out of the range of decimals with "
                        + scope.getDecimalScale() + " fractional digits");
            }
            return (int) scaled;
        }

        @SafeVarargs
        private final AstSetExpr[] toDecimals(TypedExpr<AstSetExpr>... exprs) {
            AstSetExpr[] decimals = new AstSetExpr[exprs.length];
            for (int i = 0; i < exprs.length; i++) {
                decimals[i] = toDecimal(exprs[i]).getExpr();
            }
            return decimals;
        }

        private <T extends AstExpr> TypedExpr<T> typeCheck(T expr) {
            @SuppressWarnings("unchecked")
            TypedExpr<T> typedExpr = (TypedExpr<T>) switch (expr) {
                case AstArithm e -> visit(e);
                case AstBoolArithm e -> visit(e);
                case AstCard e -> visit(e);
                case AstChildRelation e -> visit(e);
                case AstCompare e -> visit(e);
                case AstConcat e -> visit(e);
                case AstConnected e -> visit(e);
                case AstConstant e -> visit(e);
                case AstDecimalConstant e -> visit(e);
                case AstDifference e -> visit(e);
                case AstDomainRestriction e -> visit(e);
                case AstDowncast e -> visit(e);
                case AstGlobal e -> visit(e);
                case AstIfThenElse e -> visit(e);
                case AstIntersection e -> visit(e);
                case AstInverse e -> visit(e);
                case AstJoin e -> visit(e);
                case AstJoinParent e -> visit(e);
                case AstJoinRef e -> visit(e);
                case AstLength e -> visit(e);
                case AstLocal e -> visit(e);
                case AstMax e -> visit(e);
                case AstMembership e -> visit(e);
                case AstMin e -> visit(e);
                case AstMinus e -> visit(e);
                case AstMod e -> visit(e);
                case AstNot e -> visit(e);
                case AstParentRelation e -> visit(e);
                case AstPrefix e -> visit(e);
                case AstProduct e -> visit(e);
                case AstFilteredAggregate e -> visit(e);
                case AstQuantify e -> visit(e);
                case AstRangeRestriction e -> visit(e);
                case AstRefRelation e -> visit(e);
                case AstSetTest e -> visit(e);
                case AstStringConstant e -> visit(e);
                case AstSuffix e -> visit(e);
                case AstSum e -> visit(e);
                case AstTernary e -> visit(e);
                case AstThis e -> visit(e);
                case AstTransitiveClosure e -> visit(e);
                case AstUnion e -> visit(e);
                case AstUpcast e -> visit(e);
            };
            return typedExpr;
        }

        private <T extends AstExpr> TypedExpr<T>[] typeCheck(T[] exprs) {
            @SuppressWarnings("unchecked")
            TypedExpr<T>[] typeChecked = (TypedExpr<T>[]) new TypedExpr<?>[exprs.length];
            for (int i = 0; i < exprs.length; i++) {
                typeChecked[i] = typeCheck(exprs[i]);
            }
            return typeChecked;
        }

        /**
         * Multilevel cast.
         *
         * @param expr the expression
         * @param target the target type
         * @return the same expression but with the target type
         */
        private AstSetExpr castTo(TypedExpr<AstSetExpr> expr, ProductType target) {
            if (isAssignable(expr.getCommonSupertype(), target)) {
                return upcastTo(expr, target);
            } else if (isAnyAssignable(expr.getUnionType(), target)) {
                return downcastTo(expr, target);
            }
            throw new TypeException("Cannot cast " + expr.getType() + " to " + target);
        }

        /**
         * Multilevel cast.
         *
         * @param expr the expression
         * @param target the target type
         * @return the same expression but with the target type
         */
        private AstSetExpr castTo(TypedExpr<AstSetExpr> expr, AstClafer target) {
            return castTo(expr, new ProductType(target));
        }

        /**
         * Multilevel downcast.
         *
         * @param expr the expression
         * @param target the target type
         * @return the same expression but with the target type
         */
        private AstSetExpr downcastTo(TypedExpr<AstSetExpr> expr, ProductType target) {
            if (expr.getType().getCommonSupertype().equals(target)) {
                return expr.getExpr();
            }
            if (isAnyAssignable(target, expr.getUnionType())
                    || (isAssignable(target, expr.getCommonSupertype())
                            && !isDisjoint(expr.getType(), new Type(target)))) {
                AstSetExpr subExpr = downcast(expr.getExpr(), target);
                put(new Type(target), subExpr);
                return subExpr;
            }
            throw new TypeException("Cannot downcast " + expr.getType() + " to " + target);
        }

        /**
         * Multilevel upcast.
         *
         * @param expr the expression
         * @param target the target type
         * @return the same expression but with the target type
         */
        private AstSetExpr upcastTo(TypedExpr<AstSetExpr> expr, ProductType target) {
            if (expr.getType().getCommonSupertype().equals(target)) {
                return expr.getExpr();
            }
            if (isAssignable(expr.getCommonSupertype(), target)) {
                AstSetExpr superExpr = upcast(expr.getExpr(), target);
                put(new Type(target), superExpr);
                return superExpr;
            }
            throw new TypeException("Cannot upcast " + expr.getType() + " to " + target);
        }

        private <T extends AstExpr> TypedExpr<T> put(AstClafer basicType, T expr) {
            return put(Type.basicType(basicType), expr);
        }

        private <T extends AstExpr> TypedExpr<T> put(AstClafer paramType, AstClafer returnType, T expr) {
            return put(new Type(new ProductType(paramType, returnType)), expr);
        }

        private <T extends AstExpr> TypedExpr<T> put(ProductType type, T expr) {
            return put(new Type(type), expr);
        }

        private <T extends AstExpr> TypedExpr<T> put(Type type, T expr) {
            typeMap.put(expr, type);
            return new TypedExpr<>(type, expr);
        }

        private TypedExpr<AstThis> visit(AstThis ast) {
            return put(context, ast);
        }

        private TypedExpr<AstGlobal> visit(AstGlobal ast) {
            return put(Type.basicType(ast.type()), ast);
        }

        private TypedExpr<AstConstant> visit(AstConstant ast) {
            return put(new Type(ast.type()), ast);
        }

        private TypedExpr<?> visit(AstStringConstant ast) {
            return put(Type.basicType(AstStringClafer.Singleton), ast);
        }

        private TypedExpr<?> visit(AstDecimalConstant ast) {
            int scaled;
            try {
                scaled = scope.scaleDecimal(ast.value(), RoundingMode.UNNECESSARY);
            } catch (ArithmeticException e) {
                throw new TypeException(ast + " has more fractional digits than the decimal scale "
                        + scope.getDecimalScale());
            } catch (IllegalArgumentException e) {
                throw new TypeException(e.getMessage());
            }
            return put(DecimalType, constant(DecimalType, scaled));
        }

        private TypedExpr<AstSetExpr> visit(AstJoin ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (right.getCommonSupertype().arity() == 2) {
                AstClafer rightParamType = right.getCommonSupertype().get(0);
                AstClafer rightReturnType = right.getCommonSupertype().get(1);
                switch (left.getType().getCommonSupertype().arity()) {
                    case 1:
                        if (isAnyAssignable(left.getType().getUnionType(), rightParamType)) {
                            return put(rightReturnType, join(castTo(left, rightParamType), right.getExpr()));
                        }
                        if (!(right.getExpr() instanceof AstChildRelation)
                                && isAnyAssignable(new ProductType(rightParamType), left.getType().getUnionType())) {
                            // The set is wider than the relation's domain: S.R = (S & dom(R)).R.
                            return put(rightReturnType, join(downcastTo(left, new ProductType(rightParamType)), right.getExpr()));
                        }
                        break;
                    case 2:
                        AstClafer leftParamType = left.getCommonSupertype().get(0);
                        AstClafer leftReturnType = left.getCommonSupertype().get(1);
                        if (leftReturnType.equals(rightParamType)) {
                            return put(leftParamType, rightReturnType, join(left.getExpr(), right.getExpr()));
                        }
                        if (AstUtil.isAssignable(leftReturnType, rightParamType)) {
                            return put(leftParamType, rightReturnType, join(
                                    upcastTo(left, new ProductType(leftParamType, rightParamType)), right.getExpr()));
                        }
                        if (AstUtil.isAssignable(rightParamType, leftReturnType)) {
                            return put(leftParamType, rightReturnType, join(
                                    left.getExpr(), upcastTo(right, new ProductType(leftReturnType, rightReturnType))));
                        }
                        if (!isDisjoint(Type.basicType(leftReturnType), Type.basicType(rightParamType))) {
                            AstClafer common = AstUtil.getLowestCommonSupertype(leftReturnType, rightParamType);
                            return put(leftParamType, rightReturnType, join(
                                    upcastTo(left, new ProductType(leftParamType, common)),
                                    upcastTo(right, new ProductType(common, rightReturnType))));
                        }
                        break;
                }
            }
            throw new TypeException("Cannot join " + left.getType() + " . " + right.getType());
        }

        private TypedExpr<AstSetExpr> visit(AstJoinParent ast) {
            TypedExpr<AstSetExpr> children = typeCheck(ast.children());
            if (children.getType().isClaferType()) {
                AstClafer childrenType = children.getType().getClaferType();
                if (!AstUtil.isTop(childrenType) && !AstUtil.isTypeRoot(childrenType)) {
                    return put(childrenType.getParent(), joinParent(children.getExpr()));
                }
                // A top-level abstract Clafer has no parent of its own: the parents of
                // its instances are those of its subclafers, e.g., for
                //     abstract Feature
                //         [ parent in Feature, FeatureModel ]
                // the parent of a Feature is the union of the parents of the Feature
                // instances of each subclafer.
                if (childrenType instanceof AstAbstractClafer
                        && !((AstAbstractClafer) childrenType).getSubs().isEmpty()) {
                    AstSetExpr parents = null;
                    for (AstClafer sub : ((AstAbstractClafer) childrenType).getSubs()) {
                        if (sub instanceof AstConcreteClafer && AstUtil.isTop(sub)) {
                            throw new TypeException("Cannot join " + children.getType()
                                    + " . parent: its subclafer " + sub + " is a top-level clafer");
                        }
                        AstSetExpr subParents = joinParent(downcast(ast.children(), new ProductType(sub)));
                        parents = parents == null ? subParents : union(parents, subParents);
                    }
                    return typeCheck(parents);
                }
            }
            throw new TypeException("Cannot join " + children.getType() + " . parent");
        }

        private TypedExpr<AstSetExpr> visit(AstJoinRef ast) {
            TypedExpr<AstSetExpr> deref = typeCheck(ast.deref());

            Set<AstRef> refs = new HashSet<>();
            for (ProductType type : deref.getUnionType()) {
                if (!type.isClaferType()) {
                    throw new TypeException("Cannot join " + deref.getType() + " . ref");
                }
                AstRef ref = AstUtil.getInheritedRef(type.getClaferType());
                if (ref != null) {
                    refs.add(ref);
                }
            }
            switch (refs.size()) {
                case 0:
                    throw new TypeException("Cannot join " + deref.getType() + " . ref");
                case 1:
                    AstRef ref = refs.iterator().next();
                    return put(ref.getTargetType(), joinRef(castTo(deref, ref.getSourceType())));
                default:
                    // Disjoint owners partition the receiver. Keep the existing rejection
                    // for overlapping refined references: those need a separate ownership rule.
                    for (AstRef left : refs) {
                        for (AstRef right : refs) {
                            // Integer-to-decimal promotion currently uses scalar arithmetic;
                            // applying it to possibly empty image branches would lose models.
                            if (left.getTargetType() != right.getTargetType()
                                    && (left.getTargetType().isPrimitive() || right.getTargetType().isPrimitive())) {
                                throw new TypeException("Cannot join references with mixed primitive target types: "
                                        + deref.getType() + " . ref");
                            }
                            if (left != right && AstUtil.isAssignable(left.getSourceType(), right.getSourceType())) {
                                throw new TypeException("Ambiguous join " + deref.getType() + " . ref");
                            }
                        }
                    }
                    AstSetExpr image = null;
                    for (ProductType type : deref.getUnionType()) {
                        if (AstUtil.getInheritedRef(type.getClaferType()) != null) {
                            // Restrict to the original alternative before upcasting to its
                            // inherited owner; an owner may be wider than the receiver.
                            AstSetExpr part = joinRef(castTo(deref, type));
                            image = image == null ? part : union(image, part);
                        }
                    }
                    return typeCheck(image);
            }
        }

        private TypedExpr<AstBoolExpr> visit(AstNot ast) {
            TypedExpr<AstBoolExpr> expr = typeCheck(ast.expr());
            return put(BoolType, not(expr.getExpr()));
        }

        private TypedExpr<AstSetExpr> visit(AstMinus ast) {
            TypedExpr<AstSetExpr> expr = typeCheck(ast.expr());
            if (expr.getType().isInt()) {
                return put(IntType, minus(expr.getExpr()));
            }
            if (expr.getType().isDecimal()) {
                return put(DecimalType, minus(expr.getExpr()));
            }
            throw new TypeException("Cannot -" + expr.getType());
        }

        private TypedExpr<AstSetExpr> visit(AstCard ast) {
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());
            if (set.getType().isPrimitive() && !set.getType().isInt() && !set.getType().isDecimal()) {
                throw new TypeException("Cannot |" + set.getType() + "|");
            }
            return put(IntType, card(set.getExpr()));
        }

        private TypedExpr<?> visit(AstMax ast) {
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());
            if (set.getType().isInt()) {
                return put(IntType, max(set.getExpr()));
            }
            if (set.getType().isDecimal()) {
                return put(DecimalType, max(set.getExpr()));
            }
            throw new TypeException("Cannot max " + set.getType() + "|");
        }

        private TypedExpr<?> visit(AstMin ast) {
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());
            if (set.getType().isInt()) {
                return put(IntType, min(set.getExpr()));
            }
            if (set.getType().isDecimal()) {
                return put(DecimalType, min(set.getExpr()));
            }
            throw new TypeException("Cannot min " + set.getType() + "|");
        }

        private TypedExpr<AstBoolExpr> visit(AstSetTest ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (isMixedNumber(left, right)) {
                left = toDecimal(left);
                right = toDecimal(right);
            }

            if (isDisjoint(left.getType(), right.getType())) {
                throw new TypeException("Cannot " + left.getType() + " "
                        + ast.op().getSyntax() + " " + right.getType());
            }

            ProductType commonType = getLowestCommonSupertype(left.getCommonSupertype(), right.getCommonSupertype());
            return put(BoolType, test(upcastTo(left, commonType), ast.op(), upcastTo(right, commonType)));
        }

        private TypedExpr<AstBoolExpr> visit(AstCompare ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (left.getType().isInt() && right.getType().isInt()) {
                return put(BoolType, compare(left.getExpr(), ast.op(), right.getExpr()));
            }
            if (isNumber(left) && isNumber(right)) {
                return put(BoolType, compare(toDecimal(left).getExpr(), ast.op(), toDecimal(right).getExpr()));
            }
            throw new TypeException("Cannot " + left.getType() + " "
                    + ast.op().getSyntax() + " " + right.getType());
        }

        private TypedExpr<AstSetExpr> visit(AstArithm ast) {
            TypedExpr<AstSetExpr>[] operands = typeCheck(ast.operands());
            boolean decimal = false;
            for (TypedExpr<AstSetExpr> operand : operands) {
                if (!isNumber(operand)) {
                    throw new TypeException("Cannot "
                            + Util.intercalate(" " + ast.op().getSyntax() + " ",
                                    getTypes(operands)));
                }
                decimal |= isDecimal(operand);
            }
            switch (ast.op()) {
                case DecimalMul:
                case DecimalDiv:
                    return put(DecimalType, arithm(ast.op(), toDecimals(operands)));
                default:
                    if (!decimal) {
                        return put(IntType, arithm(ast.op(), getSetExprs(operands)));
                    }
            }
            switch (ast.op()) {
                case Add:
                case Sub:
                    return put(DecimalType, arithm(ast.op(), toDecimals(operands)));
                case Mul:
                    // A decimal times an integer is exact; a decimal times a
                    // decimal is rounded to the decimal scale.
                    TypedExpr<AstSetExpr> product = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        TypedExpr<AstSetExpr> operand = operands[i];
                        if (isDecimal(product) && isDecimal(operand)) {
                            product = put(DecimalType, arithm(AstArithm.Op.DecimalMul,
                                    product.getExpr(), operand.getExpr()));
                        } else {
                            product = put(isDecimal(product) || isDecimal(operand) ? DecimalType : IntType,
                                    arithm(AstArithm.Op.Mul, product.getExpr(), operand.getExpr()));
                        }
                    }
                    return product;
                case Div:
                    // A division of integers stays an integer division.
                    TypedExpr<AstSetExpr> quotient = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        TypedExpr<AstSetExpr> operand = operands[i];
                        if (isDecimal(quotient) || isDecimal(operand)) {
                            quotient = put(DecimalType, arithm(AstArithm.Op.DecimalDiv,
                                    toDecimals(quotient, operand)));
                        } else {
                            quotient = put(IntType, arithm(AstArithm.Op.Div,
                                    quotient.getExpr(), operand.getExpr()));
                        }
                    }
                    return quotient;
                default:
                    throw new TypeException("Cannot "
                            + Util.intercalate(" " + ast.op().getSyntax() + " ",
                                    getTypes(operands)));
            }
        }

        private TypedExpr<?> visit(AstMod ast) {
            TypedExpr<AstSetExpr> dividend = typeCheck(ast.dividend());
            TypedExpr<AstSetExpr> divisor = typeCheck(ast.divisor());
            if (dividend.getType().isInt() && divisor.getType().isInt()) {
                return put(IntType, mod(dividend.getExpr(), divisor.getExpr()));
            }
            if (isNumber(dividend) && isNumber(divisor)) {
                // The remainder of decimals at the same scale is exact.
                return put(DecimalType, mod(toDecimal(dividend).getExpr(), toDecimal(divisor).getExpr()));
            }
            throw new TypeException("Cannot " + dividend.getType() + " % " + divisor.getType());
        }

        private TypedExpr<AstSetExpr> visit(AstSum ast) {
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());

            Set<AstRef> refs = new HashSet<>();
            for (ProductType product : set.getType()) {
                if (!product.isClaferType()) {
                    throw new TypeException("Cannot sum(" + set.getType() + ")");
                }
                AstRef ref = AstUtil.getInheritedRef(product.getClaferType());
                if (ref != null) {
                    refs.add(ref);
                }
            }
            switch (refs.size()) {
                case 0:
                    throw new TypeException("Cannot sum(" + set.getType() + ")");
                case 1:
                    AstRef ref = refs.iterator().next();
                    if (ref.getTargetType() instanceof AstIntClafer
                            || ref.getTargetType() instanceof AstDecimalClafer) {
                        return put(ref.getTargetType(), sum(castTo(set, ref.getSourceType())));
                    }
                    throw new TypeException("Cannot sum(" + set.getType() + ")");
                default:
                    throw new TypeException("Ambiguous sum(" + set.getType() + ")");
            }
        }

        private TypedExpr<AstSetExpr> visit(AstProduct ast) {
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());

            Set<AstRef> refs = new HashSet<>();
            for (ProductType product : set.getType()) {
                if (!product.isClaferType()) {
                    throw new TypeException("Cannot product(" + set.getType() + ")");
                }
                AstRef ref = AstUtil.getInheritedRef(product.getClaferType());
                if (ref != null) {
                    refs.add(ref);
                }
            }
            switch (refs.size()) {
                case 0:
                    throw new TypeException("Cannot product(" + set.getType() + ")");
                case 1:
                    AstRef ref = refs.iterator().next();
                    if (ref.getTargetType() instanceof AstIntClafer) {
                        return put(ref.getTargetType(), product(castTo(set, ref.getSourceType())));
                    }
                    // A product of decimals would round after each factor.
                    throw new TypeException("Cannot product(" + set.getType() + ")");
                default:
                    throw new TypeException("Ambiguous product(" + set.getType() + ")");
            }
        }

        private TypedExpr<?> visit(AstBoolArithm ast) {
            TypedExpr<AstBoolExpr>[] operands = typeCheck(ast.operands());
            return put(BoolType, arithm(ast.op(), getBoolExprs(operands)));
        }

        private TypedExpr<?> visit(AstDifference ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (isMixedNumber(left, right)) {
                left = toDecimal(left);
                right = toDecimal(right);
            }

            if (left.getCommonSupertype().arity() == 2 && right.getCommonSupertype().arity() == 2) {
                ProductType lt = left.getCommonSupertype();
                ProductType rt = right.getCommonSupertype();
                if (isAssignable(rt, lt)) {
                    return put(left.getType(), diff(left.getExpr(), upcastTo(right, lt)));
                }
                if (isAssignable(lt, rt)) {
                    return put(left.getType(), diff(left.getExpr(), downcastTo(right, lt)));
                }
                AstClafer dom = AstUtil.getLowestCommonSupertype(lt.get(0), rt.get(0));
                AstClafer rng = AstUtil.getLowestCommonSupertype(lt.get(1), rt.get(1));
                if (dom != null && rng != null
                        && !isDisjoint(Type.basicType(lt.get(0)), Type.basicType(rt.get(0)))
                        && !isDisjoint(Type.basicType(lt.get(1)), Type.basicType(rt.get(1)))) {
                    ProductType common = new ProductType(dom, rng);
                    return put(dom, rng, diff(upcastTo(left, common), upcastTo(right, common)));
                }
                throw new TypeException("Cannot " + left.getType() + " -- " + right.getType());
            }

            if (!isAssignable(right.getType(), left.getType())) {
                throw new TypeException("Cannot " + left.getType() + " -- " + right.getType());
            }

            // TODO: check for primitives
            return put(left.getType(), diff(
                    left.getExpr(),
                    castTo(right, left.getCommonSupertype())));
        }

        private TypedExpr<?> visit(AstIntersection ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (isMixedNumber(left, right)) {
                left = toDecimal(left);
                right = toDecimal(right);
            }

            if (left.getCommonSupertype().arity() == 2 && right.getCommonSupertype().arity() == 2) {
                ProductType lt = left.getCommonSupertype();
                ProductType rt = right.getCommonSupertype();
                AstClafer dom = AstUtil.isAssignable(lt.get(0), rt.get(0)) ? lt.get(0)
                        : AstUtil.isAssignable(rt.get(0), lt.get(0)) ? rt.get(0) : null;
                AstClafer rng = AstUtil.isAssignable(lt.get(1), rt.get(1)) ? lt.get(1)
                        : AstUtil.isAssignable(rt.get(1), lt.get(1)) ? rt.get(1) : null;
                if (dom != null && rng != null) {
                    ProductType target = new ProductType(dom, rng);
                    return put(dom, rng, inter(downcastTo(left, target), downcastTo(right, target)));
                }
                throw new TypeException("Cannot " + left.getType() + " ** " + right.getType());
            }

            Type intersectionType = intersectionType(left.getType(), right.getType());

            // TODO: check for primitives
            return put(intersectionType, inter(
                    downcastTo(left, intersectionType.getCommonSupertype()),
                    downcastTo(right, intersectionType.getCommonSupertype())));
        }

        private TypedExpr<?> visit(AstUnion ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (isMixedNumber(left, right)) {
                left = toDecimal(left);
                right = toDecimal(right);
            }

            Type unionType = unionType(left.getType(), right.getType());

            if (unionType.getCommonSupertype() == null) {
                throw new TypeException("Cannot " + left.getType() + " ++ " + right.getType());
            }
            return put(unionType, union(
                    upcastTo(left, unionType.getCommonSupertype()),
                    upcastTo(right, unionType.getCommonSupertype())));
        }

        private TypedExpr<AstBoolExpr> visit(AstMembership ast) {
            TypedExpr<AstSetExpr> member = typeCheck(ast.member());
            TypedExpr<AstSetExpr> set = typeCheck(ast.set());
            if (isMixedNumber(member, set)) {
                member = toDecimal(member);
                set = toDecimal(set);
            }

            if (isDisjoint(member.getType(), set.getType())) {
                throw new TypeException("Cannot " + member.getType()
                        + " " + ast.op().getSyntax() + " " + set.getType());
            }

            ProductType commonType = getLowestCommonSupertype(member.getCommonSupertype(), set.getCommonSupertype());
            return put(BoolType, membership(upcastTo(member, commonType), ast.op(), upcastTo(set, commonType)));
        }

        private TypedExpr<AstSetExpr> visit(AstTernary ast) {
            TypedExpr<AstBoolExpr> antecedent = typeCheck(ast.antecedent());
            TypedExpr<AstSetExpr> alternative = typeCheck(ast.alternative());
            TypedExpr<AstSetExpr> consequent = typeCheck(ast.consequent());
            if (isMixedNumber(alternative, consequent)) {
                alternative = toDecimal(alternative);
                consequent = toDecimal(consequent);
            }
            ProductType unionType = getLowestCommonSupertype(alternative.getCommonSupertype(), consequent.getCommonSupertype());
            return put(new Type(unionType), ifThenElse(antecedent.getExpr(),
                    upcastTo(consequent, unionType), upcastTo(alternative, unionType)));
        }

        private TypedExpr<AstBoolExpr> visit(AstIfThenElse ast) {
            TypedExpr<AstBoolExpr> antecedent = typeCheck(ast.antecedent());
            TypedExpr<AstBoolExpr> alternative = typeCheck(ast.alternative());
            TypedExpr<AstBoolExpr> consequent = typeCheck(ast.consequent());
            return put(BoolType, ifThenElse(antecedent.getExpr(), consequent.getExpr(), alternative.getExpr()));
        }

        private TypedExpr<?> visit(AstDowncast ast) {
            TypedExpr<AstSetExpr> base = typeCheck(ast.base());
            ProductType to = ast.target();
            if (isAnyAssignable(to, base.getUnionType())
                    || (isAssignable(to, base.getCommonSupertype())
                            && !isDisjoint(base.getType(), new Type(to)))) {
                return put(new Type(to), downcast(base.getExpr(), to));
            }
            throw new TypeException("Cannot downcast from " + base.getType() + " to " + to);
        }

        private TypedExpr<AstSetExpr> visit(AstUpcast ast) {
            TypedExpr<AstSetExpr> base = typeCheck(ast.base());
            ProductType to = ast.target();
            if (isAssignable(base.getCommonSupertype(), to)) {
                return put(new Type(base.getUnionType(), to), upcast(base.getExpr(), to));
            }
            throw new TypeException("Cannot upcast from " + base.getType() + " to " + to);
        }

        private TypedExpr<AstLocal> visit(AstLocal ast) {
            Type localType = typeMap.get(ast);
            if (localType == null) {
                throw new AnalysisException(ast + " type not analyzed yet.");
            }
            return put(localType, ast);
        }

        private TypedExpr<AstSetExpr> visit(AstFilteredAggregate ast) {
            TypedExpr<AstSetExpr> domain = typeCheck(ast.domain());
            put(domain.getType(), ast.local());
            TypedExpr<AstBoolExpr> filter = typeCheck(ast.filter());
            TypedExpr<AstSetExpr> body = typeCheck(ast.body());
            if (!body.getType().isInt()) throw new TypeException("A filtered aggregate requires an integer body");
            return put(IntType, new AstFilteredAggregate(ast.product(), ast.local(), domain.getExpr(),
                    filter.getExpr(), body.getExpr()));
        }

        private TypedExpr<AstBoolExpr> visit(AstQuantify ast) {
            AstDecl[] decls = new AstDecl[ast.decls().length];
            for (int i = 0; i < ast.decls().length; i++) {
                AstDecl decl = ast.decls()[i];
                TypedExpr<AstSetExpr> body = typeCheck(decl.getBody());
                for (AstLocal local : decl.getLocals()) {
                    put(body.getType(), local);
                }
                decls[i] = decl(decl.isDisjoint(), decl.getLocals(), body.getExpr());
            }
            TypedExpr<AstBoolExpr> body = typeCheck(ast.body());
            return put(BoolType, quantify(ast.quantifier(), decls, body.getExpr()));
        }

        private TypedExpr<?> visit(AstLength ast) {
            TypedExpr<AstSetExpr> string = typeCheck(ast.string());
            if (string.getType().isString()) {
                return put(IntType, length(ast.string()));
            }
            throw new TypeException("Cannot length(" + string.getType() + ")");
        }

        private TypedExpr<?> visit(AstConcat ast) {
            TypedExpr<AstSetExpr> left = typeCheck(ast.left());
            TypedExpr<AstSetExpr> right = typeCheck(ast.right());
            if (left.getType().isString() && right.getType().isString()) {
                return put(StringType, concat(left.getExpr(), right.getExpr()));
            }
            throw new TypeException("Cannot " + left.getType() + " ++ " + right.getType());
        }

        private TypedExpr<?> visit(AstPrefix ast) {
            TypedExpr<AstSetExpr> prefix = typeCheck(ast.prefix());
            TypedExpr<AstSetExpr> word = typeCheck(ast.word());
            if (prefix.getType().isString() && word.getType().isString()) {
                return put(BoolType, prefix(prefix.getExpr(), word.getExpr()));
            }
            throw new TypeException("Cannot " + prefix.getType() + " prefix " + word.getType());
        }

        private TypedExpr<?> visit(AstSuffix ast) {
            TypedExpr<AstSetExpr> suffix = typeCheck(ast.suffix());
            TypedExpr<AstSetExpr> word = typeCheck(ast.word());
            if (suffix.getType().isString() && word.getType().isString()) {
                return put(BoolType, suffix(suffix.getExpr(), word.getExpr()));
            }
            throw new TypeException("Cannot " + suffix.getType() + " suffix " + word.getType());
        }

        private TypedExpr<?> visit(AstChildRelation ast) {
            AstClafer child = ast.childType();
            if (!child.hasParent()) {
                throw new TypeException(child + " does not have a parent");
            }
            return put(child.getParent(), child, ast);
        }

        private TypedExpr<?> visit(AstParentRelation ast) {
            AstConcreteClafer child = ast.parentRelation();
            if (!child.hasParent()) {
                throw new TypeException(child + " does not have a parent");
            }
            return put(child, child.getParent(), ast);
        }

        private TypedExpr<?> visit(AstRefRelation ast) {
            AstRef ref = ast.ref();
            return put(ref.getSourceType(), ref.getTargetType(), ast);
        }

        private AstSetExpr alignToColumn(TypedExpr<AstSetExpr> set, AstClafer col) {
            ProductType target = new ProductType(col);
            if (set.getCommonSupertype().equals(target)) {
                return set.getExpr();
            }
            if (isAssignable(set.getCommonSupertype(), target)) {
                return upcastTo(set, target);
            }
            if (isAnyAssignable(target, set.getUnionType())) {
                return downcastTo(set, target);
            }
            return castTo(set, target);
        }

        private TypedExpr<?> visit(AstDomainRestriction ast) {
            TypedExpr<AstSetExpr> domain = typeCheck(ast.domain());
            TypedExpr<AstSetExpr> relation = typeCheck(ast.relation());
            if (relation.getCommonSupertype().arity() == 2
                    && !isDisjoint(Type.basicType(relation.getCommonSupertype().get(0)), domain.getType())) {
                AstSetExpr domExpr = alignToColumn(domain, relation.getCommonSupertype().get(0));
                return put(relation.getType(), domainRestriction(domExpr, relation.getExpr()));
            }
            throw new TypeException(relation + " cannot " + domain.getType() + " <: " + relation.getType());
        }

        private TypedExpr<?> visit(AstRangeRestriction ast) {
            TypedExpr<AstSetExpr> relation = typeCheck(ast.relation());
            TypedExpr<AstSetExpr> range = typeCheck(ast.range());
            if (relation.getCommonSupertype().arity() == 2
                    && !isDisjoint(Type.basicType(relation.getCommonSupertype().get(1)), range.getType())) {
                AstSetExpr rngExpr = alignToColumn(range, relation.getCommonSupertype().get(1));
                return put(relation.getType(), rangeRestriction(relation.getExpr(), rngExpr));
            }
            throw new TypeException(relation + " cannot " + relation.getType() + " :> " + range.getType());
        }

        private TypedExpr<?> visit(AstInverse ast) {
            TypedExpr<AstSetExpr> relation = typeCheck(ast.relation());
            if (relation.getCommonSupertype().arity() == 2) {
                AstClafer paramType = relation.getCommonSupertype().get(0);
                AstClafer returnType = relation.getCommonSupertype().get(1);
                return put(returnType, paramType, inverse(relation.getExpr()));
            }
            throw new TypeException(relation + " cannot be inversed");
        }

        private TypedExpr<?> visit(AstTransitiveClosure ast) {
            TypedExpr<AstSetExpr> relation = typeCheck(ast.relation());
            if (relation.getCommonSupertype().arity() == 2) {
                AstClafer dom = relation.getCommonSupertype().get(0);
                AstClafer rng = relation.getCommonSupertype().get(1);
                if (dom.equals(rng)) {
                    return put(relation.getType(), transitiveClosure(relation.getExpr(), ast.reflexive()));
                }
                AstClafer common = AstUtil.getLowestCommonSupertype(dom, rng);
                if (common != null && !common.isPrimitive()) {
                    ProductType pt = new ProductType(common, common);
                    return put(common, common, transitiveClosure(upcastTo(relation, pt), ast.reflexive()));
                }
            }
            throw new TypeException(relation + " cannot be transitively closed");
        }

        private TypedExpr<?> visit(AstConnected ast) {
            TypedExpr<AstSetExpr> relation = typeCheck(ast.relation());
            TypedExpr<AstSetExpr> nodes = typeCheck(ast.nodes());
            if (relation.getCommonSupertype().arity() == 2) {
                if (relation.getCommonSupertype().get(0).equals(relation.getCommonSupertype().get(1))) {
                    return put(BoolType, connected(nodes.getExpr(), relation.getExpr(), ast.directed()));
                }
            }
            throw new TypeException(relation + " cannot be checked for connectivity");
        }
    }

    private static Type[] getTypes(TypedExpr<?>... exprs) {
        Type[] types = new Type[exprs.length];
        for (int i = 0; i < types.length; i++) {
            types[i] = exprs[i].getType();
        }
        return types;
    }

    private static <T extends AstBoolExpr> AstBoolExpr[] getBoolExprs(TypedExpr<T>[] exprs) {
        AstBoolExpr[] boolExprs = new AstBoolExpr[exprs.length];
        for (int i = 0; i < boolExprs.length; i++) {
            boolExprs[i] = exprs[i].getExpr();
        }
        return boolExprs;
    }

    private static <T extends AstSetExpr> AstSetExpr[] getSetExprs(TypedExpr<T>[] exprs) {
        AstSetExpr[] setExprs = new AstSetExpr[exprs.length];
        for (int i = 0; i < setExprs.length; i++) {
            setExprs[i] = exprs[i].getExpr();
        }
        return setExprs;
    }

    private static boolean isAssignable(Type from, Type to) {
        for (ProductType left : from) {
            if (isAnyAssignable(left, to)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isAssignable(ProductType from, ProductType to) {
        AstClafer[] toProduct = to.getProduct();
        AstClafer[] fromProduct = from.getProduct();
        if (fromProduct.length != toProduct.length) {
            return false;
        }
        for (int i = 0; i < fromProduct.length; i++) {
            if (!AstUtil.isAssignable(fromProduct[i], toProduct[i])) {
                return false;
            }
        }
        return true;
    }

    private static boolean isAnyAssignable(Iterable<ProductType> froms, ProductType to) {
        for (ProductType from : froms) {
            if (isAssignable(from, to)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isAnyAssignable(ProductType from, Iterable<ProductType> tos) {
        for (ProductType to : tos) {
            if (isAssignable(from, to)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isAnyAssignable(Iterable<ProductType> froms, AstClafer to) {
        for (ProductType from : froms) {
            if (from.arity() == 1 && AstUtil.isAssignable(from.getProduct()[0], to)) {
                return true;
            }
        }
        return false;
    }

//    private static boolean isAnyAssignable(Iterable<AstClafer> froms, AstClafer to) {
//        for (AstClafer from : froms) {
//            if (AstUtil.isAssignable(from, to)) {
//                return true;
//            }
//        }
//        return false;
//    }
    private static boolean isAnyAssignable(AstClafer from, Iterable<AstClafer> tos) {
        for (AstClafer to : tos) {
            if (AstUtil.isAssignable(from, to)) {
                return true;
            }
        }
        return false;
    }

    private static ProductType getLowestCommonSupertype(ProductType t1, ProductType t2) {
        if (t1.arity() != t2.arity()) {
            throw new IllegalArgumentException();
        }
        AstClafer[] product = new AstClafer[t1.arity()];
        for (int i = 0; i < product.length; i++) {
            product[i] = AstUtil.getLowestCommonSupertype(t1.get(i), t2.get(i));
        }
        return new ProductType(product);
    }

    private static boolean isDisjoint(Type t1, Type t2) {
        for (ProductType leftType : t1) {
            if (isAnyAssignable(leftType, t2.getUnionType())) {
                return false;
            }
        }
        for (ProductType rightType : t2) {
            if (isAnyAssignable(rightType, t1.getUnionType())) {
                return false;
            }
        }
        return true;
    }

    private static Type intersectionType(Type t1, Type t2) {
        Set<ProductType> interType = new HashSet<>();
        for (ProductType leftType : t1) {
            if (isAnyAssignable(leftType, t2.getUnionType())) {
                interType.add(leftType);
            }
        }
        for (ProductType rightType : t2) {
            if (isAnyAssignable(rightType, t1.getUnionType())) {
                interType.add(rightType);
            }
        }
        return new Type(interType);
    }

    private static Type unionType(Type t1, Type t2) {
        Set<ProductType> unionType = new HashSet<>();
        for (ProductType leftType : t1) {
            unionType.add(leftType);
        }
        for (ProductType rightType : t2) {
            unionType.add(rightType);
        }
        return new Type(unionType);
    }

    private static class TypedExpr<T extends AstExpr> {

        private final Type type;
        private final T expr;

        TypedExpr(Type type, T expr) {
            this.type = Check.notNull(type);
            this.expr = Check.notNull(expr);
        }

        public Type getType() {
            return type;
        }

        public Set<ProductType> getUnionType() {
            return type.getUnionType();
        }

        public ProductType getCommonSupertype() {
            return type.getCommonSupertype();
        }

        public T getExpr() {
            return expr;
        }
    }
}
