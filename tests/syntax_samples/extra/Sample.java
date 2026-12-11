package demo;

import java.util.*;

/** A sample class. */
public final class Sample<T extends Comparable<T>> {
    private static final int MAX = 0x10;
    @Override
    public String toString() { return "Sample(" + MAX + ")"; }

    public static void main(String[] args) throws Exception {
        List<Integer> xs = new ArrayList<>();
        for (int i = 0; i < MAX; i++) xs.add(i * 2);
        var s = xs.stream().map(x -> x + 1L).toList();
        System.out.printf("%s %c%n", s, 'x');
    }
}
