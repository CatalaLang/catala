package catala.runtime;

import catala.runtime.exception.CatalaError;

public abstract class CatalaValue<T extends CatalaValue<?>> implements Comparable<T> {

    public abstract CatalaBool equalsTo(CatalaPosition p, T v);

    @Override
    public abstract String toString();

    public String toString(int indent) {
        return toString();
    }

    public abstract String toJSONString();

    /** Quotes a string as a JSON string literal. */
    public static String jsonQuote(String s) {
        StringBuilder b = new StringBuilder();
        b.append('"');
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            switch (c) {
                case '"' -> b.append("\\\"");
                case '\\' -> b.append("\\\\");
                case '\n' -> b.append("\\n");
                case '\t' -> b.append("\\t");
                case '\r' -> b.append("\\r");
                default -> {
                    if (c < 0x20) {
                        b.append(String.format("\\u%04x", (int) c));
                    } else {
                        b.append(c);
                    }
                }
            }
        }
        return b.append('"').toString();
    }

    /* static method cannot be overridden nor abstract: we must manually
       shadow them in the sub-classes */
    public static CatalaValue<?> fromJSONString(CatalaPosition p, String json) {
        throw CatalaError.error(CatalaError.Error.NotImplemented, p);
    }

    @SuppressWarnings("unchecked")
    public static <U extends CatalaValue<?>> U cast(CatalaValue<?> v) {
        return (U) v;
    }

    public abstract int compareTo(CatalaPosition p, T o);

    @Override
    public int compareTo(T o) {
        return compareTo(CatalaPosition.empty, o);
    }

    @SuppressWarnings("unchecked")
    public int compareTo(CatalaPosition p, Object o) {
        if (this.getClass().equals(o.getClass())) {
            return this.compareTo(p, (T) o);
        } else {
            throw CatalaError.error(CatalaError.Error.UncomparableValues, p);
        }
    }

    public CatalaBool equalsTo(T v) {
        return this.equalsTo(CatalaPosition.empty, v);
    }

    @SuppressWarnings("unchecked")
    public CatalaBool equalsTo(CatalaPosition p, Object o) {
        if (this.getClass().equals(o.getClass())) {
            return this.equalsTo(p, (T) o);
        } else {
            return CatalaBool.FALSE;
        }
    }

    @Override
    @SuppressWarnings("unchecked")
    public boolean equals(Object o) {
        if (this.getClass().equals(o.getClass())) {
            return this.equalsTo(CatalaPosition.empty, (T) o).asBoolean();
        } else {
            return false;
        }
    }

    public CatalaBool lessThan(CatalaPosition p, T o) {
        return CatalaBool.of(this.compareTo(p, o) < 0);
    }

    public CatalaBool lessThan(T o) {
        return lessThan(CatalaPosition.empty, o);
    }

    public CatalaBool lessEqThan(CatalaPosition p, T o) {
        return CatalaBool.of(this.compareTo(p, o) <= 0);
    }

    public CatalaBool lessEqThan(T o) {
        return lessEqThan(CatalaPosition.empty, o);
    }

    public CatalaBool greaterThan(CatalaPosition p, T o) {
        return CatalaBool.of(this.compareTo(p, o) > 0);
    }

    public CatalaBool greaterThan(T o) {
        return greaterThan(CatalaPosition.empty, o);
    }

    public CatalaBool greaterEqThan(CatalaPosition p, T o) {
        return CatalaBool.of(this.compareTo(p, o) >= 0);
    }

    public CatalaBool greaterEqThan(T o) {
        return greaterEqThan(CatalaPosition.empty, o);
    }

}
