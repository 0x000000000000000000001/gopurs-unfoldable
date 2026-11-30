import "gopurs/output/gopurs_runtime"

func UnfoldrArrayImpl(isNothing gopurs_runtime.Value, fromJust gopurs_runtime.Value, fst gopurs_runtime.Value, snd gopurs_runtime.Value, f gopurs_runtime.Value, b gopurs_runtime.Value) gopurs_runtime.Value {
	var result []gopurs_runtime.Value
	value := b
	for {
		maybe := gopurs_runtime.Apply(f, value)
		if gopurs_runtime.Apply(isNothing, maybe).IntVal != 0 {
			break
		}
		tuple := gopurs_runtime.Apply(fromJust, maybe)
		result = append(result, gopurs_runtime.Apply(fst, tuple))
		value = gopurs_runtime.Apply(snd, tuple)
	}
	return gopurs_runtime.Array(result)
}
