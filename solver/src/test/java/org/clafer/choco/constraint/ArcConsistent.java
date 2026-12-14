package org.clafer.choco.constraint;

import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/**
 * Denotes a constraint that is arc-consistent.
 *
 * @author jimmy
 */
@Retention(RetentionPolicy.RUNTIME)
@Target(ElementType.METHOD)
public @interface ArcConsistent {

    /**
     * @return {@code true} if an UNDEFINED entailment result guarantees that
     * a satisfying assignment exists. This promise applies to the positive
     * constraint, and to its opposite only when {@link #opposite()} is true.
     */
    boolean entailed() default false;

    /**
     * @return {@code true} if the opposite constraint also has the declared
     * arc-consistency and entailment guarantees, {@code false} otherwise
     */
    boolean opposite() default false;
}
