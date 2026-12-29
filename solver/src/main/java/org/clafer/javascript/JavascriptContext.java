package org.clafer.javascript;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import org.clafer.assertion.Assertion;
import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstSetExpr;
import org.clafer.ast.Asts;
import org.clafer.compiler.ClaferOption;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeBuilder;
import org.mozilla.javascript.NativeJavaObject;
import org.mozilla.javascript.Scriptable;

/**
 *
 * @author jimmy
 */
public class JavascriptContext {

    private final AstModel model;
    private final Map<String, Integer> scope = new HashMap<>();
    private final ScopeBuilder scopeBuilder;
    private final List<Objective> objectives = new ArrayList<>(0);
    private final List<Assertion> assertions = new ArrayList<>(0);
    private Set<AstClafer>[] branchingPriority = new Set[0];
    private boolean hasIntRange = false;

    public JavascriptContext() {
        model = Asts.newModel();
        scopeBuilder = Scope.builder();
    }

    JavascriptContext(JavascriptFile seed) {
        model = seed.getModel();
        scopeBuilder = seed.getScope().toBuilder();
        objectives.addAll(java.util.Arrays.asList(seed.getObjectives()));
        assertions.addAll(java.util.Arrays.asList(seed.getAssertions()));
        branchingPriority = seed.getOption().getBranchingPriority();
        hasIntRange = seed.hasIntRange();
    }

    public AstModel getModel() {
        return model;
    }

    public void setScope(Map<String, Number> scope) {
        for (Entry<String, Number> entry : scope.entrySet()) {
            // Javascript integers are doubles.
            this.scope.put(entry.getKey(), entry.getValue().intValue());
        }
    }

    public void setDefaultScope(int defaultScope) {
        scopeBuilder.defaultScope(defaultScope);
    }

    public void setIntRange(int intLow, int intHigh) {
        scopeBuilder.defaultIntLow(intLow).defaultIntHigh(intHigh);
        hasIntRange = true;
    }

    /**
     * @return whether the model sets its integer range
     */
    public boolean hasIntRange() {
        return hasIntRange;
    }

    public void setMulRange(int mulLow, int mulHigh) {
        scopeBuilder.mulLow(mulLow).mulHigh(mulHigh);
    }

    public void setStringLength(int stringLength) {
        scopeBuilder.stringLength(stringLength);
    }

    public void setCharRange(char charLow, char charHigh) {
        scopeBuilder.charLow(charLow).charHigh(charHigh);
    }

    public void setDecimalScale(int decimalScale) {
        scopeBuilder.decimalScale(decimalScale);
    }

    /**
     * @param decimalLow the lowest decimal, as written, e.g. "-10.5"
     * @param decimalHigh the highest decimal, as written
     */
    public void setDecimalRange(String decimalLow, String decimalHigh) {
        scopeBuilder.decimalLow(new BigDecimal(decimalLow)).decimalHigh(new BigDecimal(decimalHigh));
    }

    public Scope getScope(Scriptable engine) {
        for (Entry<String, Integer> entry : scope.entrySet()) {
            String key = entry.getKey();
            Object value = engine.get(key, engine);
            if (!(value instanceof NativeJavaObject)) {
                throw new IllegalStateException(key + " is not a Clafer, found " + value);
            }
            NativeJavaObject object = (NativeJavaObject) value;
            if (!(object.unwrap() instanceof AstClafer)) {
                throw new IllegalStateException(key + " is not a Clafer, found " + object.unwrap());
            }
            AstClafer clafer = (AstClafer) object.unwrap();
            if (clafer == null) {
                throw new IllegalStateException("Cannot set scope for unknown Clafer \"" + key + "\"");
            }
            scopeBuilder.setScope(clafer, entry.getValue());
        }
        return scopeBuilder.toScope();
    }

    public void setBranchingPriority(List<List<AstClafer>> branchingPriority) {
        this.branchingPriority = branchingPriority.stream().map(HashSet::new).toArray(x -> new Set[x]);
    }

    public ClaferOption getClaferOption() {
        return ClaferOption.Default.setBranchingPriority(branchingPriority);
    }

    public void addMaximizeObjective(AstSetExpr expr) {
        objectives.add(Objective.maximize(expr));
    }

    public void addMinimizeObjective(AstSetExpr expr) {
        objectives.add(Objective.minimize(expr));
    }

    public Objective[] getObjectives() {
        return objectives.toArray(new Objective[objectives.size()]);
    }

    public void addAssertion(AstBoolExpr expr) {
        assertions.add(new Assertion(expr));
    }

    public Assertion[] getAssertions() {
        return assertions.toArray(new Assertion[assertions.size()]);
    }
}
