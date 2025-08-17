package benchmark.java;

public class FNV1A {
    public static long fnv1a(byte[] b) {
        long init = 0x811c9dc5L;
        long prime = 0x01000193L;
        long mask = 0xffffffffL;
        int c = b.length;
        long r = init;
        for (int i = 0; i < c; i++)
            r = ((r ^ b[i]) * prime) & mask;
        return r;
    }
}
