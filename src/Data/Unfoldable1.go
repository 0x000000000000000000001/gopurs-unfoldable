import "gopurs/output/gopurs_runtime"

func Unfoldr1ArrayImpl(isNothing gopurs_runtime.Value, fromJust gopurs_runtime.Value, fst gopurs_runtime.Value, snd gopurs_runtime.Value, f gopurs_runtime.Value, b gopurs_runtime.Value) gopurs_runtime.Value {
	var result []gopurs_runtime.Value
	value := b
	for {
		tuple := gopurs_runtime.Apply(f, value)
		result = append(result, gopurs_runtime.Apply(fst, tuple))
		maybe := gopurs_runtime.Apply(snd, tuple)
		if gopurs_runtime.Apply(isNothing, maybe).IntVal != 0 {
			break
		}
		value = gopurs_runtime.Apply(fromJust, maybe)
	}
	return gopurs_runtime.Array(result)
}
