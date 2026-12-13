package unfoldable

func UnfoldrArrayImpl[A, B, M, T any](
	isNothing func(M) bool,
	fromJust func(M) T,
	fst func(T) A,
	snd func(T) B,
	f func(B) M,
	b B,
) []A {
	var result []A
	value := b
	for {
		maybe := f(value)
		if isNothing(maybe) {
			return result
		}
		tuple := fromJust(maybe)
		result = append(result, fst(tuple))
		value = snd(tuple)
	}
}
