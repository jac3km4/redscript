@if(false)
@replaceMethod(NativeTarget)
func Scripted() -> Int32 { return 0; }

@wrapMethod(NativeTarget)
func Scripted() -> Int32 { return wrappedMethod(); }

@replaceMethod(NativeTarget)
func Scripted() -> Int32 { return 1; }

@replaceMethod(NativeTarget)
func Scripted(value: Int32) -> Int32 { return 2; }

@wrapMethod(NativeTarget)
func Scripted() -> Int32 { return wrappedMethod(); }

@if(false)
@replaceMethod(NativeTarget)
func Scripted() -> Int32 { return 3; }
