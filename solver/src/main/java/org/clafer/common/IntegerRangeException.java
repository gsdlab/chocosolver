package org.clafer.common;

/** An arithmetic bound cannot be represented by the Choco backend. */
public class IntegerRangeException extends IllegalArgumentException {

    public IntegerRangeException(String operation, long low, long high) {
        super("Choco " + operation + " requires bounds [" + low + ", " + high
                + "] outside the representable integer range [" + Integer.MIN_VALUE
                + ", " + (Integer.MAX_VALUE - 1)
                + "]. Use smaller integer bounds/constants or --backend z3.");
    }

    public IntegerRangeException(String message) {
        super(message);
    }
}
