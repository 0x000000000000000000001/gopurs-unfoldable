package unfoldable1

func Unfoldr1ArrayImpl[A, B, M, T any](
	isNothing func(M) bool,
	fromJust func(M) B,
	fst func(T) A,
	snd func(T) M,
	f func(B) T,
	b B,
) []A {
	var result []A
	value := b
	for {
		tuple := f(value)
		result = append(result, fst(tuple))
		maybe := snd(tuple)
		if isNothing(maybe) {
			return result
		}
		value = fromJust(maybe)
	}
}
