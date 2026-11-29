module:

const Address = type (@opaque"void*");
const DynamicLibrary = type @opaque;

const dlopen :: String -> DynamicLibrary = @native "ffi.dlopen";
const dlsym :: (DynamicLibrary, String) -> Address = @native "ffi.dlsym";
