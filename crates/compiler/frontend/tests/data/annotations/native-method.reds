@wrapMethod(NativeTarget)
func Value() -> Int32 { return wrappedMethod(); }

@replaceMethod(NativeTarget)
func Value() -> Int32 { return 0; }
