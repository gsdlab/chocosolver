package org.clafer.scope;

import java.math.BigDecimal;
import java.util.HashMap;
import java.util.Map;
import org.clafer.ast.AstClafer;

/**
 * Builder pattern for scopes. Use {@link Scope#builder()},
 * {@link Scope#setScope(org.clafer.ast.AstClafer, int)}, {@link Scope#defaultScope(int)},
 * {@link Scope#intLow(int)}, {@link Scope#intHigh(int)}, {@link Scope#mulLow(int)},
 * {@link Scope#mulHigh(int)}, {@link Scope#stringLength(int)}, {@link Scope#charLow(char)},
 * or {@link Scope#charHigh(char)} to construct the builder. Will provide
 * defaults for the parameters that are not explicitly specified.
 *
 * @author jimmy
 * @see Scope
 */
public class ScopeBuilder implements Scopable {

    private final Map<AstClafer, Integer> scope;
    private int defaultScope = 1;
    private int intLow = -16;
    private int intHigh = 16;
    private boolean intLowExplicit = false;
    private boolean intHighExplicit = false;
    private Integer mulLow = null;
    private Integer mulHigh = null;
    private int stringLength = 10;
    private char charLow = 0x20;
    private char charHigh = 0x7e;
    private int decimalScale = 0;
    private BigDecimal decimalLow = null;
    private BigDecimal decimalHigh = null;

    ScopeBuilder(Map<AstClafer, Integer> scope, int defaultScope, int intLow, int intHigh,
            boolean intLowExplicit, boolean intHighExplicit,
            Integer mulLow, Integer mulHigh, int stringLength, char charLow, char charHigh,
            int decimalScale, BigDecimal decimalLow, BigDecimal decimalHigh) {
        this.scope = new HashMap<>(scope);
        this.defaultScope = defaultScope;
        this.intLow = intLow;
        this.intHigh = intHigh;
        this.intLowExplicit = intLowExplicit;
        this.intHighExplicit = intHighExplicit;
        this.mulLow = mulLow;
        this.mulHigh = mulHigh;
        this.stringLength = stringLength;
        this.charLow = charLow;
        this.charHigh = charHigh;
        this.decimalScale = decimalScale;
        this.decimalLow = decimalLow;
        this.decimalHigh = decimalHigh;
    }

    ScopeBuilder() {
        this.scope = new HashMap<>();
    }

    /**
     * Set the scope of the Clafer. If the scope is already set for the Clafer,
     * then the new scope overrides the previous one.
     *
     * @param clafer the Clafer
     * @param scope the scope of the clafer
     * @return this builder
     */
    public ScopeBuilder setScope(AstClafer clafer, int scope) {
        this.scope.put(clafer, scope);
        return this;
    }

    /**
     * Adjust the scope of the Clafer. If the Clafer already has a scope then
     * {@code newScope = oldScope + adjust}. Otherwise
     * {@code newScope = defaultScope + adjust}.
     *
     * @param clafer the Clafer
     * @param adjust increment the scope by this amount
     * @return this builder
     */
    public ScopeBuilder adjustScope(AstClafer clafer, int adjust) {
        Integer oldScope = scope.get(clafer);
        scope.put(clafer, adjust + (oldScope == null ? defaultScope : oldScope));
        return this;
    }

    /**
     * Set the scope for unspecified Clafers. If the default scope is already
     * set, then the new default scope overrides the previous one.
     *
     * @param defaultScope the default scope
     * @return this builder
     */
    public ScopeBuilder defaultScope(int defaultScope) {
        this.defaultScope = defaultScope;
        return this;
    }

    /**
     * Adjust the scope of unspecified Clafers.
     *
     * @param adjust increment the default scope by this amount
     * @return this builder
     */
    public ScopeBuilder adjustDefaultScope(int adjust) {
        return defaultScope(defaultScope + adjust);
    }

    /**
     * Set the lowest (inclusive) integer used for solving. If the lowest
     * integer is already set, then the new lowest integer overrides the
     * previous one.
     *
     * @param intLow the lowest integer
     * @return this builder
     */
    public ScopeBuilder intLow(int intLow) {
        this.intLow = intLow;
        this.intLowExplicit = true;
        return this;
    }

    /**
     * Set a default (non-explicit) lowest integer bound, used when the user did
     * not supply a lower bound. Direct constant equalities outside a default
     * bound remain permitted for backward compatibility.
     */
    public ScopeBuilder defaultIntLow(int intLow) {
        this.intLow = intLow;
        this.intLowExplicit = false;
        return this;
    }

    /**
     * Adjust the lowest integer used for solving.
     *
     * @param adjust increment the lowest integer by this amount
     * @return this builder
     */
    public ScopeBuilder adjustIntLow(int adjust) {
        return intLow(intLow + adjust);
    }

    /**
     * Set the highest (inclusive) integer used for solving. If the highest
     * integer is already set, then the new highest integer overrides the
     * previous one.
     *
     * @param intHigh the highest integer
     * @return this builder
     */
    public ScopeBuilder intHigh(int intHigh) {
        this.intHigh = intHigh;
        this.intHighExplicit = true;
        return this;
    }

    /**
     * Set a default (non-explicit) highest integer bound, used when the user did
     * not supply an upper bound. Direct constant equalities outside a default
     * bound remain permitted for backward compatibility.
     */
    public ScopeBuilder defaultIntHigh(int intHigh) {
        this.intHigh = intHigh;
        this.intHighExplicit = false;
        return this;
    }

    /**
     * Adjust the highest integer used for solving.
     *
     * @param adjust increment the highest integer by this amount
     * @return this builder
     */
    public ScopeBuilder adjustIntHigh(int adjust) {
        return intHigh(intHigh + adjust);
    }

    /**
     * Set the lowest (inclusive) integer used for solving multiplication. If
     * the lowest integer is already set, then the new lowest integer overrides
     * the previous one.
     *
     * @param mulLow the lowest integer
     * @return this builder
     */
    public ScopeBuilder mulLow(int mulLow) {
        this.mulLow = mulLow;
        return this;
    }

    /**
     * Set the highest (inclusive) integer used for solving multiplication. If
     * the highest integer is already set, then the new highest integer
     * overrides the previous one.
     *
     * @param mulHigh the highest integer
     * @return this builder
     */
    public ScopeBuilder mulHigh(int mulHigh) {
        this.mulHigh = mulHigh;
        return this;
    }

    /**
     * Set the longest (inclusive) string used for solving. If the longest
     * string is already set, then the new longest string overrides thy previous
     * one.
     *
     * @param stringLength the longest string
     * @return this builder
     */
    public ScopeBuilder stringLength(int stringLength) {
        this.stringLength = stringLength;
        return this;
    }

    /**
     * Adjust the longest string used for solving.
     *
     * @param adjust increment the longest string by this amount
     * @return this builder
     */
    public ScopeBuilder adjustStringLength(int adjust) {
        stringLength += adjust;
        return this;
    }

    /**
     * Set the lowest (inclusive) character used for solving. If the lowest
     * character is already set, then the new lowest character overrides the
     * previous one.
     *
     * @param charLow the lowest character
     * @return this builder
     */
    public ScopeBuilder charLow(char charLow) {
        this.charLow = charLow;
        return this;
    }

    /**
     * Adjust the lowest character used for solving.
     *
     * @param adjust increment the lowest character by this amount
     * @return this builder
     */
    public ScopeBuilder adjustCharLow(int adjust) {
        charLow += adjust;
        return this;
    }

    /**
     * Set the highest (inclusive) character used for solving. If the highest
     * character is already set, then the new highest character overrides the
     * previous one.
     *
     * @param charHigh the highest character
     * @return this builder
     */
    public ScopeBuilder charHigh(char charHigh) {
        this.charHigh = charHigh;
        return this;
    }

    /**
     * Adjust the highest character used for solving.
     *
     * @param adjust increment the highest character by this amount
     * @return this builder
     */
    public ScopeBuilder adjustCharHigh(int adjust) {
        charHigh += adjust;
        return this;
    }

    /**
     * Set the number of fractional digits of decimals.
     *
     * @param decimalScale the decimal scale
     * @return this builder
     */
    public ScopeBuilder decimalScale(int decimalScale) {
        this.decimalScale = decimalScale;
        return this;
    }

    /**
     * Set the lowest (inclusive) decimal used for solving. Without it, the
     * lowest decimal that fits Choco-solver's integers at the decimal scale.
     *
     * @param decimalLow the lowest decimal
     * @return this builder
     */
    public ScopeBuilder decimalLow(BigDecimal decimalLow) {
        this.decimalLow = decimalLow;
        return this;
    }

    /**
     * Set the highest (inclusive) decimal used for solving. Without it, the
     * highest decimal that fits Choco-solver's integers at the decimal scale.
     *
     * @param decimalHigh the highest decimal
     * @return this builder
     */
    public ScopeBuilder decimalHigh(BigDecimal decimalHigh) {
        this.decimalHigh = decimalHigh;
        return this;
    }

    /**
     * Finalizes all the decisions made in the builder. Further changes to this
     * builder is permitted for building more scopes, but the returned scope
     * will not be affected.
     *
     * @return the built scope
     */
    @Override
    public Scope toScope() {
        return new Scope(scope, defaultScope, intLow, intHigh,
                intLowExplicit, intHighExplicit,
                mulLow, mulHigh, stringLength, charLow, charHigh,
                decimalScale, decimalLow, decimalHigh);
    }
}
