# TODO module:

# TODO import
const std = include "./lib.ks";

const Type = std.Type;
const Bool = std.Bool;
const Int = std.Int;
const UInt = std.UInt;
const Int8 = std.Int8;
const Int16 = std.Int16;
const Int32 = std.Int32;
const Int64 = std.Int64;
const UInt8 = std.UInt8;
const UInt16 = std.UInt16;
const UInt32 = std.UInt32;
const UInt64 = std.UInt64;

const Float = std.Float;
const Float32 = std.Float32;
const Float64 = std.Float64;
const Char = std.Char;
const String = std.String;

const print = std.io.stdout.print;
const println = std.io.stdout.println;
const debug = std.debug;
const to_string = std.String.to_string;
const to_string_repr = std.String.to_string_repr;
const parse = std.String.parse;
const panic = std.panic.panic;

const ArrayList = std.collections.ArrayList;
const Option = std.Option;

const min = std.cmp.min;
const max = std.cmp.max;

const Iterable = std.iter.Iterable;
