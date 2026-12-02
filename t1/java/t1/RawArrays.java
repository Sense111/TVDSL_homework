package t1;

/** Хелперы варианта ABI "голые int[]": обновление всегда копирует массив. */
public final class RawArrays {
    private RawArrays() {}

    public static int[] with(int[] source, int idx, int value) {
        int[] copy = source.clone();
        copy[idx] = value;
        return copy;
    }
}
