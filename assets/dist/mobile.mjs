// node_modules/eliscript/runtime/errors.mjs
var __eliscript_tdz_ready_0;
var __eliscript_tdz_ready_1;
var reference_error_type = ReferenceError;
__eliscript_tdz_ready_0 = true;
__eliscript_tdz_ready_1 = true;
function tdz(name) {
  return ((__eliscript_value_1) => {
    throw __eliscript_value_1;
  })(new (__eliscript_tdz_ready_0 === true ? reference_error_type : (tdz("reference_error_type")))(String("Cannot access '") + String(name) + String("' before initialization")));
}

// node_modules/eliscript/runtime/number-radix.mjs
var __eliscript_tdz_ready_12;
var __eliscript_tdz_ready_13;
var __eliscript_tdz_ready_14;
var __eliscript_tdz_ready_15;
var __eliscript_tdz_ready_16;
var __eliscript_tdz_ready_17;
var __eliscript_truthy = (value) => value !== false && value != null;
var apply_fn = Reflect.apply;
var valueOf = globalThis.Number["prototype"]["valueOf"];
var numberStringBuiltin = globalThis.Number["prototype"]["toString"];
var NumberClass = globalThis.Number;
var create = Object.create;
var integer = globalThis.BigInt;
var View = globalThis.DataView;
var Storage = globalThis.ArrayBuffer;
var setFloat = globalThis.DataView["prototype"]["setFloat64"];
var getWord = globalThis.DataView["prototype"]["getUint32"];
var RangeErrorClass = globalThis.RangeError;
var alphabet = "0123456789abcdefghijklmnopqrstuvwxyz";
var big_zero = 0n;
__eliscript_tdz_ready_12 = true;
var big_one = 1n;
__eliscript_tdz_ready_13 = true;
var big_two = 2n;
__eliscript_tdz_ready_14 = true;
var big_four = 4n;
__eliscript_tdz_ready_15 = true;
var big_32 = 32n;
__eliscript_tdz_ready_16 = true;
var big_52 = 52n;
__eliscript_tdz_ready_17 = true;
function to_number_unary(argument) {
  return +argument;
}
function integerText(value, radix) {
  {
    let base = integer(radix);
    let number = integer(value);
    let text = "";
    let first = true;
    if (number < (__eliscript_tdz_ready_12 === true ? big_zero : tdz("big_zero"))) {
      number = -number;
    }
    while (__eliscript_truthy(first) || !(number === (__eliscript_tdz_ready_12 === true ? big_zero : tdz("big_zero")))) {
      first = false;
      {
        let digit = number % base;
        text = alphabet[NumberClass(digit)] + text, number = number / base;
      }
    }
    if (value < 0) {
      return "-" + text;
    } else {
      return text;
    }
  }
}
function positionalText(value, radix) {
  {
    let view = new View(new Storage(8));
    apply_fn(setFloat, view, [0, value, false]);
    {
      let high = apply_fn(getWord, view, [0, false]);
      let low = apply_fn(getWord, view, [4, false]);
      let exponent = high >>> 20 & 2047;
      let fraction = high & 1048575;
      let negative = high >>> 31;
      let a = integer(fraction) << (__eliscript_tdz_ready_16 === true ? big_32 : tdz("big_32")) | integer(low);
      let b = __eliscript_tdz_ready_15 === true ? big_four : tdz("big_four");
      let below = exponent > 1 && fraction === 0 && low === 0 ? __eliscript_tdz_ready_13 === true ? big_one : tdz("big_one") : __eliscript_tdz_ready_14 === true ? big_two : tdz("big_two");
      let above = __eliscript_tdz_ready_14 === true ? big_two : tdz("big_two");
      if (!(exponent === 0)) {
        a = a - -((__eliscript_tdz_ready_13 === true ? big_one : tdz("big_one")) << (__eliscript_tdz_ready_17 === true ? big_52 : tdz("big_52")));
      }
      a = a << (__eliscript_tdz_ready_14 === true ? big_two : tdz("big_two"));
      if (exponent >= 1075) {
        {
          let shift = integer(exponent - 1075);
          a = a << shift, below = below << shift, above = above << shift;
        }
      } else {
        b = b << integer(exponent === 0 ? 1074 : 1075 - exponent);
      }
      {
        let base = integer(radix);
        let digits = create(null);
        let length = 0;
        let decimal = 0;
        let parity = 0;
        let norm_done = false;
        let loop_done = false;
        if (a < b) {
          while (a < b && !__eliscript_truthy(norm_done)) {
            if (a * (__eliscript_tdz_ready_14 === true ? big_two : tdz("big_two")) > b && a - -above > b) {
              norm_done = true;
            } else {
              a = a * base, below = below * base, above = above * base, decimal = decimal - 1;
            }
          }
        } else {
          while (a >= b * base) {
            b = b * base, decimal = decimal + 1;
          }
        }
        while (!__eliscript_truthy(loop_done)) {
          {
            let digit = NumberClass(a / b);
            a = a % b;
            {
              let lower = a < below;
              let upper = a - -above > b;
              digits[length] = digit;
              length = length + 1, parity = parity * (radix & 1) + digit & 1;
              {
                let twice = a * (__eliscript_tdz_ready_14 === true ? big_two : tdz("big_two"));
                let nearest = twice > b || twice === b && parity === 1;
                if (__eliscript_truthy(nearest) && __eliscript_truthy(upper) || !__eliscript_truthy(nearest) && __eliscript_truthy(lower)) {
                  if (__eliscript_truthy(nearest)) {
                    {
                      let index = length;
                      let carry = true;
                      while (index > 0 && __eliscript_truthy(carry)) {
                        index = index - 1;
                        {
                          let next = digits[index] + 1;
                          if (next === radix) {
                            digits[index] = 0;
                          } else {
                            digits[index] = next;
                            carry = false;
                          }
                        }
                      }
                      if (__eliscript_truthy(carry)) {
                        digits[0] = 1;
                        decimal = decimal + 1;
                      }
                    }
                  }
                  loop_done = true;
                } else {
                  if (length >= 64) {
                    ((__eliscript_value_1) => {
                      throw __eliscript_value_1;
                    })(new RangeErrorClass("number radix formatting did not converge"));
                  }
                  a = a * base, below = below * base, above = above * base;
                }
              }
            }
          }
        }
        while (length > 1 && digits[length - 1] === 0) {
          length = length - 1;
        }
        {
          let text = "";
          if (decimal < 0) {
            {
              let index = 0;
              text = "0.";
              while (index < -1 - decimal) {
                text = text + "0", index = index + 1;
              }
              index = 0;
              while (index < length) {
                text = text + alphabet[digits[index]], index = index + 1;
              }
            }
          } else {
            {
              let places = decimal + 1;
              let count = places > length ? places : length;
              let index = 0;
              while (index < count) {
                if (index === places && places < length) {
                  text = text + ".";
                }
                text = text + (index < length ? alphabet[digits[index]] : "0"), index = index + 1;
              }
            }
          }
          if (!(negative === 0)) {
            return "-" + text;
          } else {
            return text;
          }
        }
      }
    }
  }
}
function numberRadixText(receiver, argument) {
  {
    let value = undefined;
    let failed = false;
    try {
      value = apply_fn(valueOf, receiver, []);
    } catch (_error) {
      failed = true;
    }
    if (__eliscript_truthy(failed)) {
      return apply_fn(numberStringBuiltin, receiver, [argument]);
    } else {
      {
        let radix = 10;
        let invalid_radix = false;
        if (!(argument === undefined)) {
          {
            let converted = to_number_unary(argument);
            radix = !(converted === converted) ? 0 : converted - converted % 1;
            if (radix < 2 || radix > 36 || !(radix === radix)) {
              invalid_radix = true;
            }
          }
        }
        if (__eliscript_truthy(invalid_radix)) {
          return apply_fn(numberStringBuiltin, value, [radix]);
        } else {
          if (radix === 10 || value === 0 || !(value === value) || value === globalThis.Infinity || value === -globalThis.Infinity) {
            return apply_fn(numberStringBuiltin, value, [10]);
          } else {
            if (value % 1 === 0) {
              return integerText(value, radix);
            } else {
              return positionalText(value, radix);
            }
          }
        }
      }
    }
  }
}

// node_modules/eliscript/runtime/array-text.mjs
var __eliscript_tdz_ready_02;
var __eliscript_tdz_ready_18;
var __eliscript_tdz_ready_2;
var __eliscript_tdz_ready_3;
var __eliscript_tdz_ready_4;
var __eliscript_tdz_ready_5;
var __eliscript_tdz_ready_6;
var __eliscript_tdz_ready_7;
var __eliscript_tdz_ready_8;
var __eliscript_tdz_ready_9;
var __eliscript_tdz_ready_10;
var __eliscript_tdz_ready_11;
var __eliscript_tdz_ready_122;
var __eliscript_tdz_ready_132;
var __eliscript_tdz_ready_142;
var __eliscript_tdz_ready_152;
var __eliscript_tdz_ready_162;
var __eliscript_tdz_ready_172;
var __eliscript_tdz_ready_182;
var __eliscript_tdz_ready_19;
var __eliscript_tdz_ready_20;
var __eliscript_tdz_ready_21;
var __eliscript_tdz_ready_22;
var __eliscript_tdz_ready_23;
var __eliscript_truthy2 = (value) => value !== false && value != null;
var apply_fn2 = Reflect.apply;
__eliscript_tdz_ready_02 = true;
var functionCall = globalThis.Function["prototype"]["call"];
__eliscript_tdz_ready_18 = true;
var functionApply = globalThis.Function["prototype"]["apply"];
__eliscript_tdz_ready_2 = true;
var functionBind = globalThis.Function["prototype"]["bind"];
__eliscript_tdz_ready_3 = true;
var define = Object.defineProperty;
__eliscript_tdz_ready_4 = true;
var descriptor = Object.getOwnPropertyDescriptor;
__eliscript_tdz_ready_5 = true;
var prototype = Object.getPrototypeOf;
__eliscript_tdz_ready_6 = true;
var setPrototype = Object.setPrototypeOf;
__eliscript_tdz_ready_7 = true;
var ownKeys = Reflect.ownKeys;
__eliscript_tdz_ready_8 = true;
var hasInstance = globalThis.Symbol.hasInstance;
__eliscript_tdz_ready_9 = true;
var array = Array.isArray;
__eliscript_tdz_ready_10 = true;
var intrinsicJoin = globalThis.Array["prototype"]["join"];
__eliscript_tdz_ready_11 = true;
var intrinsicArrayString = globalThis.Array["prototype"]["toString"];
__eliscript_tdz_ready_122 = true;
var objectString = globalThis.Object["prototype"]["toString"];
__eliscript_tdz_ready_132 = true;
var string = globalThis.String;
__eliscript_tdz_ready_142 = true;
var native_object = globalThis.Object;
__eliscript_tdz_ready_152 = true;
var TypeErrorClass = globalThis.TypeError;
__eliscript_tdz_ready_162 = true;
var primitiveKey = globalThis.Symbol.toPrimitive;
__eliscript_tdz_ready_172 = true;
var weakHas = globalThis.WeakSet["prototype"]["has"];
__eliscript_tdz_ready_182 = true;
var weakAdd = globalThis.WeakSet["prototype"]["add"];
__eliscript_tdz_ready_19 = true;
var weakDelete = globalThis.WeakSet["prototype"]["delete"];
__eliscript_tdz_ready_20 = true;
var active = new globalThis.WeakSet;
__eliscript_tdz_ready_21 = true;
var active_state = { root: null };
__eliscript_tdz_ready_22 = true;
var no_arguments = Object.freeze([]);
__eliscript_tdz_ready_23 = true;
function typeof_value(value) {
  return typeof value;
}
function to_number_unary2(value) {
  return +value;
}
function instance_of_p(value, target) {
  return value instanceof target;
}
function object_p(value) {
  return (__eliscript_tdz_ready_152 === true ? native_object : tdz("native_object"))(value) === value;
}
function callable_p(value) {
  {
    let type = typeof_value(value);
    return type === "function" || type === "undefined" && !(value === undefined);
  }
}
function cycle() {
  {
    let message = "cyclic array text conversion";
    let error = new (__eliscript_tdz_ready_162 === true ? TypeErrorClass : (tdz("TypeErrorClass")))(message);
    error["eliscriptDiagnostic"] = { format: "eliscript-diagnostic", code: "ELI-RT0009", severity: "error", phase: "runtime", message };
    return ((__eliscript_value_1) => {
      throw __eliscript_value_1;
    })(error);
  }
}
function primitive(value) {
  if (typeof_value(value) === "string" || !__eliscript_truthy2(object_p(value))) {
    return value;
  } else {
    {
      let exotic = value[__eliscript_tdz_ready_172 === true ? primitiveKey : tdz("primitiveKey")];
      if (!(exotic === undefined) && !(exotic === null)) {
        {
          let result = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(exotic, value, ["string"]);
          if (!__eliscript_truthy2(object_p(result))) {
            return result;
          } else {
            return ((__eliscript_value_2) => {
              throw __eliscript_value_2;
            })(new (__eliscript_tdz_ready_162 === true ? TypeErrorClass : (tdz("TypeErrorClass")))("Cannot convert object to primitive value"));
          }
        }
      } else {
        {
          let index = 0;
          let found = false;
          let output = undefined;
          while (index < 2 && !__eliscript_truthy2(found)) {
            {
              let method = value[index === 0 ? "toString" : "valueOf"];
              if (__eliscript_truthy2(callable_p(method))) {
                {
                  let result = method === (__eliscript_tdz_ready_122 === true ? intrinsicArrayString : tdz("intrinsicArrayString")) && __eliscript_truthy2((__eliscript_tdz_ready_10 === true ? array : tdz("array"))(value)) ? arrayString(value) : (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, value, []);
                  if (!__eliscript_truthy2(object_p(result))) {
                    output = result, found = true;
                  }
                }
              }
            }
            index = index + 1;
          }
          if (__eliscript_truthy2(found)) {
            return output;
          } else {
            return ((__eliscript_value_3) => {
              throw __eliscript_value_3;
            })(new (__eliscript_tdz_ready_162 === true ? TypeErrorClass : (tdz("TypeErrorClass")))("Cannot convert object to primitive value"));
          }
        }
      }
    }
  }
}
function text(value) {
  if (typeof_value(value) === "string") {
    return value;
  } else {
    {
      let result = primitive(value);
      if (typeof_value(result) === "symbol") {
        ((__eliscript_value_4) => {
          throw __eliscript_value_4;
        })(new (__eliscript_tdz_ready_162 === true ? TypeErrorClass : (tdz("TypeErrorClass")))("Cannot convert a Symbol value to a string"));
      }
      return (__eliscript_tdz_ready_142 === true ? string : tdz("string"))(result);
    }
  }
}
function join(value, separator) {
  {
    let size = to_number_unary2(value["length"]);
    let length = !(size === size) || size <= 0 ? 0 : size >= 9007199254740991 ? 9007199254740991 : size - size % 1;
    let sep = separator === undefined ? "," : typeof_value(separator) === "string" ? separator : text(separator);
    let root = (__eliscript_tdz_ready_22 === true ? active_state : tdz("active_state"))["root"] === null;
    if (__eliscript_truthy2(root)) {
      (__eliscript_tdz_ready_22 === true ? active_state : tdz("active_state"))["root"] = value;
    } else {
      if (value === (__eliscript_tdz_ready_22 === true ? active_state : tdz("active_state"))["root"] || __eliscript_truthy2((__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_182 === true ? weakHas : tdz("weakHas"), __eliscript_tdz_ready_21 === true ? active : tdz("active"), [value]))) {
        cycle();
      }
      (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_19 === true ? weakAdd : tdz("weakAdd"), __eliscript_tdz_ready_21 === true ? active : tdz("active"), [value]);
    }
    return (() => {
      try {
        {
          let result = "";
          let index = 0;
          while (index < length) {
            if (!(index === 0)) {
              result = result + sep;
            }
            {
              let child = value[index];
              if (typeof_value(child) === "string") {
                result = result + child;
              } else {
                if (!(child === null) && !(child === undefined)) {
                  result = result + text(child);
                }
              }
            }
            index = index + 1;
          }
          return result;
        }
      } finally {
        if (__eliscript_truthy2(root)) {
          (__eliscript_tdz_ready_22 === true ? active_state : tdz("active_state"))["root"] = null;
        } else {
          (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_20 === true ? weakDelete : tdz("weakDelete"), __eliscript_tdz_ready_21 === true ? active : tdz("active"), [value]);
        }
      }
    })();
  }
}
function arrayString(value) {
  {
    let method = value["join"];
    if (__eliscript_truthy2(callable_p(method))) {
      if (method === (__eliscript_tdz_ready_11 === true ? intrinsicJoin : tdz("intrinsicJoin"))) {
        return join(value, undefined);
      } else {
        return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, value, []);
      }
    } else {
      return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_132 === true ? objectString : tdz("objectString"), value, []);
    }
  }
}
function argument(args, index) {
  if (index < args["length"]) {
    return args[index];
  } else {
    return;
  }
}
function argumentTail(args, start) {
  {
    let result = [];
    let index = start;
    while (index < args["length"]) {
      (__eliscript_tdz_ready_4 === true ? define : tdz("define"))(result, result["length"], { value: args[index], writable: true, enumerable: true, configurable: true });
      index = index + 1;
    }
    return result;
  }
}
function joinArguments(first, second) {
  {
    let result = [];
    let first_len = first["length"];
    let total = first["length"] + second["length"];
    let index = 0;
    while (index < total) {
      (__eliscript_tdz_ready_4 === true ? define : tdz("define"))(result, index, { value: index < first_len ? first[index] : second[index - first_len], writable: true, enumerable: true, configurable: true });
      index = index + 1;
    }
    return result;
  }
}
function collectArguments(...args) {
  return args;
}
function argumentList(value, optional) {
  if (__eliscript_truthy2(optional)) {
    return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_2 === true ? functionApply : tdz("functionApply"), collectArguments, [undefined, value]);
  } else {
    return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(collectArguments, undefined, value);
  }
}
function normalized_method_p(method) {
  return method === numberStringBuiltin || method === (__eliscript_tdz_ready_11 === true ? intrinsicJoin : tdz("intrinsicJoin")) || method === (__eliscript_tdz_ready_122 === true ? intrinsicArrayString : tdz("intrinsicArrayString")) || method === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall")) || method === (__eliscript_tdz_ready_2 === true ? functionApply : tdz("functionApply")) || method === (__eliscript_tdz_ready_3 === true ? functionBind : tdz("functionBind")) || method === (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"));
}
function ordinary_call_p(method, receiver) {
  if (method === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall"))) {
    if (__eliscript_truthy2(normalized_method_p(receiver))) {
      return false;
    } else {
      return callable_p(receiver);
    }
  } else {
    return false;
  }
}
function invoke_ordinary_call(receiver, args) {
  if (args["length"] <= 1) {
    return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(receiver, argument(args, 0), __eliscript_tdz_ready_23 === true ? no_arguments : tdz("no_arguments"));
  } else {
    if (args["length"] === 2) {
      return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(receiver, argument(args, 0), [argument(args, 1)]);
    } else {
      return (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall"), receiver, args);
    }
  }
}
function dispatch(initial_method, initial_receiver, initial_args) {
  {
    let method = initial_method;
    let receiver = initial_receiver;
    let args = initial_args;
    let done = false;
    let output = undefined;
    while (!__eliscript_truthy2(done)) {
      if (method === numberStringBuiltin) {
        output = numberRadixText(receiver, argument(args, 0)), done = true;
      } else {
        if (method === (__eliscript_tdz_ready_11 === true ? intrinsicJoin : tdz("intrinsicJoin")) && __eliscript_truthy2((__eliscript_tdz_ready_10 === true ? array : tdz("array"))(receiver))) {
          output = join(receiver, argument(args, 0)), done = true;
        } else {
          if (method === (__eliscript_tdz_ready_122 === true ? intrinsicArrayString : tdz("intrinsicArrayString")) && __eliscript_truthy2((__eliscript_tdz_ready_10 === true ? array : tdz("array"))(receiver))) {
            output = arrayString(receiver), done = true;
          } else {
            if ((method === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall")) || method === (__eliscript_tdz_ready_2 === true ? functionApply : tdz("functionApply"))) && !__eliscript_truthy2(normalized_method_p(receiver))) {
              output = method === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall")) && __eliscript_truthy2(callable_p(receiver)) ? args["length"] <= 1 ? (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(receiver, argument(args, 0), __eliscript_tdz_ready_23 === true ? no_arguments : tdz("no_arguments")) : args["length"] === 2 ? (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(receiver, argument(args, 0), [argument(args, 1)]) : (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args) : (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args), done = true;
            } else {
              if (method === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall"))) {
                if (!__eliscript_truthy2(callable_p(receiver))) {
                  output = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args), done = true;
                } else {
                  {
                    let target = receiver;
                    let next_receiver = argument(args, 0);
                    args = argumentTail(args, 1), method = target, receiver = next_receiver;
                  }
                }
              } else {
                if (method === (__eliscript_tdz_ready_2 === true ? functionApply : tdz("functionApply"))) {
                  if (!__eliscript_truthy2(callable_p(receiver))) {
                    output = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args), done = true;
                  } else {
                    {
                      let target = receiver;
                      let next_receiver = argument(args, 0);
                      args = argumentList(argument(args, 1), true), method = target, receiver = next_receiver;
                    }
                  }
                } else {
                  if (method === (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))) {
                    {
                      let target = argument(args, 0);
                      let next_receiver = argument(args, 1);
                      if (!__eliscript_truthy2(callable_p(target))) {
                        output = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args), done = true;
                      } else {
                        args = argumentList(argument(args, 2), false), method = target, receiver = next_receiver;
                      }
                    }
                  } else {
                    if (method === (__eliscript_tdz_ready_3 === true ? functionBind : tdz("functionBind"))) {
                      {
                        let bound = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args);
                        if (!(receiver === numberStringBuiltin) && !(receiver === (__eliscript_tdz_ready_11 === true ? intrinsicJoin : tdz("intrinsicJoin"))) && !(receiver === (__eliscript_tdz_ready_122 === true ? intrinsicArrayString : tdz("intrinsicArrayString"))) && !(receiver === (__eliscript_tdz_ready_18 === true ? functionCall : tdz("functionCall"))) && !(receiver === (__eliscript_tdz_ready_2 === true ? functionApply : tdz("functionApply"))) && !(receiver === (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))) && !(receiver === (__eliscript_tdz_ready_3 === true ? functionBind : tdz("functionBind")))) {
                          output = bound, done = true;
                        } else {
                          {
                            let target = receiver;
                            let bound_receiver = argument(args, 0);
                            let prefix = argumentTail(args, 1);
                            let invoke = (...values) => {
                              return dispatch(target, bound_receiver, joinArguments(prefix, values));
                            };
                            (__eliscript_tdz_ready_4 === true ? define : tdz("define"))(invoke, __eliscript_tdz_ready_9 === true ? hasInstance : tdz("hasInstance"), { value: (value) => {
                              return instance_of_p(value, target);
                            }, configurable: true });
                            {
                              let result = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(__eliscript_tdz_ready_3 === true ? functionBind : tdz("functionBind"), invoke, [undefined]);
                              let keys = (__eliscript_tdz_ready_8 === true ? ownKeys : tdz("ownKeys"))(bound);
                              let index = 0;
                              (__eliscript_tdz_ready_7 === true ? setPrototype : tdz("setPrototype"))(result, (__eliscript_tdz_ready_6 === true ? prototype : tdz("prototype"))(bound));
                              while (index < keys["length"]) {
                                {
                                  let key = keys[index];
                                  (__eliscript_tdz_ready_4 === true ? define : tdz("define"))(result, key, (__eliscript_tdz_ready_5 === true ? descriptor : tdz("descriptor"))(bound, key));
                                }
                                index = index + 1;
                              }
                              output = result, done = true;
                            }
                          }
                        }
                      }
                    } else {
                      output = (__eliscript_tdz_ready_02 === true ? apply_fn2 : tdz("apply_fn"))(method, receiver, args), done = true;
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
    return output;
  }
}
function c(value, key) {
  {
    let method = value[key];
    return (...args) => {
      return invokeCapturedArrayText(method, value, args);
    };
  }
}
function invokeCapturedArrayText(method, value, args) {
  if (__eliscript_truthy2(ordinary_call_p(method, value))) {
    return invoke_ordinary_call(value, args);
  } else {
    return dispatch(method, value, args);
  }
}
// node_modules/eliscript/runtime/primitives.mjs
var __eliscript_tdz_ready_03;
var __eliscript_tdz_ready_110;
var __eliscript_tdz_ready_24;
var __eliscript_tdz_ready_32;
var __eliscript_tdz_ready_42;
var __eliscript_tdz_ready_52;
var __eliscript_tdz_ready_62;
var __eliscript_tdz_ready_72;
var __eliscript_tdz_ready_82;
var __eliscript_tdz_ready_92;
var __eliscript_tdz_ready_102;
var __eliscript_tdz_ready_112;
var __eliscript_tdz_ready_123;
var __eliscript_tdz_ready_133;
var __eliscript_tdz_ready_143;
var __eliscript_truthy3 = (value) => value !== false && value != null;
function host_typeof(value) {
  return typeof value;
}
function host_truthy(value) {
  return !!value;
}
function host_add(left, right) {
  return left + right;
}
function host_sub(left, right) {
  return left - right;
}
function host_div(left, right) {
  return left / right;
}
function host_plus(value) {
  return +value;
}
var number_intrinsic = globalThis.Number;
__eliscript_tdz_ready_03 = true;
var bigint_intrinsic = globalThis.BigInt;
__eliscript_tdz_ready_110 = true;
var numeric_apply = globalThis.Reflect.apply;
__eliscript_tdz_ready_24 = true;
var numeric_symbol = globalThis.Symbol.toPrimitive;
__eliscript_tdz_ready_32 = true;
var numeric_error = globalThis.TypeError;
__eliscript_tdz_ready_42 = true;
var numeric_trim = globalThis.String.prototype.trim;
__eliscript_tdz_ready_52 = true;
var numeric_slice = globalThis.String.prototype.slice;
__eliscript_tdz_ready_62 = true;
var numeric_exec = globalThis.RegExp.prototype.exec;
__eliscript_tdz_ready_72 = true;
var imul_intrinsic = globalThis["Math"]["imul"];
__eliscript_tdz_ready_82 = true;
var numeric_radix = /^(?:0[xX][0-9a-fA-F]+|0[oO][0-7]+|0[bB][01]+)$/;
__eliscript_tdz_ready_92 = true;
__eliscript_tdz_ready_102 = true;
__eliscript_tdz_ready_112 = true;
var host_descriptor = (value, key) => Object.getOwnPropertyDescriptor(value, key);
__eliscript_tdz_ready_123 = true;
var host_own = (value, key) => Object.prototype.hasOwnProperty.call(value, key);
__eliscript_tdz_ready_133 = true;
var host_symbol_for = (key) => Symbol.for(key);
__eliscript_tdz_ready_143 = true;
function numericObject(value) {
  {
    let type = host_typeof(value);
    return !(value === null) && (type === "object" || type === "function" || type === "undefined" && !(value === undefined));
  }
}
function numericPrimitive(value) {
  if (!__eliscript_truthy3(numericObject(value))) {
    return value;
  } else {
    {
      let exotic = value[__eliscript_tdz_ready_32 === true ? numeric_symbol : tdz("numeric_symbol")];
      if (!(exotic === undefined) && !(exotic === null)) {
        {
          let result = (__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(exotic, value, ["number"]);
          if (!__eliscript_truthy3(numericObject(result))) {
            return result;
          } else {
            return ((__eliscript_value_1) => {
              throw __eliscript_value_1;
            })(new (__eliscript_tdz_ready_42 === true ? numeric_error : (tdz("numeric_error")))("Cannot convert object to primitive value"));
          }
        }
      } else {
        {
          let index = 0;
          let done = false;
          let result = undefined;
          while (index < 2 && !__eliscript_truthy3(done)) {
            {
              let method = value[index === 0 ? "valueOf" : "toString"];
              let type = host_typeof(method);
              if (type === "function" || type === "undefined" && !(method === undefined)) {
                result = (__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(method, value, []);
                if (!__eliscript_truthy3(numericObject(result))) {
                  done = true;
                }
              }
            }
            index = host_add(index, 1);
          }
          if (!__eliscript_truthy3(done)) {
            ((__eliscript_value_2) => {
              throw __eliscript_value_2;
            })(new (__eliscript_tdz_ready_42 === true ? numeric_error : (tdz("numeric_error")))("Cannot convert object to primitive value"));
          }
          return result;
        }
      }
    }
  }
}
function toNumber(value) {
  {
    let primitive = numericPrimitive(value);
    if (!(host_typeof(primitive) === "string")) {
      return (__eliscript_tdz_ready_03 === true ? number_intrinsic : tdz("number_intrinsic"))(primitive);
    } else {
      {
        let text = (__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(__eliscript_tdz_ready_52 === true ? numeric_trim : tdz("numeric_trim"), primitive, []);
        if ((__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(__eliscript_tdz_ready_72 === true ? numeric_exec : tdz("numeric_exec"), __eliscript_tdz_ready_92 === true ? numeric_radix : tdz("numeric_radix"), [text]) === null) {
          return (__eliscript_tdz_ready_03 === true ? number_intrinsic : tdz("number_intrinsic"))(primitive);
        } else {
          {
            let first = 2;
            let text_length = text["length"];
            while (first < text_length && text[first] === "0") {
              first = host_add(first, 1);
            }
            if (first === text_length) {
              return 0;
            } else {
              {
                let prefix = text[1];
                let limit = prefix === "x" || prefix === "X" ? 256 : prefix === "b" || prefix === "B" ? 1024 : 342;
                if (__eliscript_truthy3(((a, b) => a > b)(host_sub(text_length, first), limit))) {
                  return host_div(1, 0);
                } else {
                  {
                    let token = host_add((__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(__eliscript_tdz_ready_62 === true ? numeric_slice : tdz("numeric_slice"), text, [0, 2]), (__eliscript_tdz_ready_24 === true ? numeric_apply : tdz("numeric_apply"))(__eliscript_tdz_ready_62 === true ? numeric_slice : tdz("numeric_slice"), text, [first]));
                    return (__eliscript_tdz_ready_03 === true ? number_intrinsic : tdz("number_intrinsic"))((__eliscript_tdz_ready_110 === true ? bigint_intrinsic : tdz("bigint_intrinsic"))(token));
                  }
                }
              }
            }
          }
        }
      }
    }
  }
}
function numeric(value) {
  {
    let type = host_typeof(value);
    if (type === "number" || type === "bigint") {
      return value;
    } else {
      {
        let primitive = numericPrimitive(value);
        let kind = host_typeof(primitive);
        if (kind === "number" || kind === "bigint") {
          return primitive;
        } else {
          if (kind === "string") {
            return toNumber(primitive);
          } else {
            return host_plus(primitive);
          }
        }
      }
    }
  }
}
function implicitNumber(value) {
  if (host_typeof(value) === "number") {
    return value;
  } else {
    {
      let primitive = numericPrimitive(value);
      if (host_typeof(primitive) === "bigint") {
        ((__eliscript_value_3) => {
          throw __eliscript_value_3;
        })(new (__eliscript_tdz_ready_42 === true ? numeric_error : (tdz("numeric_error")))("Cannot convert a BigInt value to a number"));
      }
      if (host_typeof(primitive) === "string") {
        return toNumber(primitive);
      } else {
        return host_plus(primitive);
      }
    }
  }
}
function numericDecrement(value) {
  if (typeof value === "number") {
    return value - 1;
  } else {
    {
      let n = implicitNumber(value);
      return n - 1;
    }
  }
}
function numeric_sub_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na - nb;
  }
}
function numeric_mul_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na * nb;
  }
}
function numeric_div_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na / nb;
  }
}
function numeric_rem_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na % nb;
  }
}
function numeric_and_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na & nb;
  }
}
function numeric_or_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na | nb;
  }
}
function numeric_xor_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na ^ nb;
  }
}
function numeric_shl_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na << nb;
  }
}
function numeric_ushr_slow(a, b) {
  {
    let na = numeric(a);
    let nb = numeric(b);
    return na >>> nb;
  }
}
function numericSub(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a - b;
  } else {
    return numeric_sub_slow(a, b);
  }
}
function numericMul(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a * b;
  } else {
    return numeric_mul_slow(a, b);
  }
}
function numericDiv(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a / b;
  } else {
    return numeric_div_slow(a, b);
  }
}
function numericRem(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    if (a > 0 && a < 9007199254740992 && b > 0 && (b | 0) === b) {
      {
        const __eliscript_value_4 = a / b;
        {
          let d = __eliscript_value_4;
          if (d < 2147483648) {
            {
              const __eliscript_value_5 = a - (d | 0) * b;
              {
                let r = __eliscript_value_5;
                if (r >= 0 && r < b) {
                  return r;
                } else {
                  return a % b;
                }
              }
            }
          } else {
            return a % b;
          }
        }
      }
    } else {
      return a % b;
    }
  } else {
    return numeric_rem_slow(a, b);
  }
}
function numericAnd(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a & b;
  } else {
    return numeric_and_slow(a, b);
  }
}
function numericOr(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a | b;
  } else {
    return numeric_or_slow(a, b);
  }
}
function numericXor(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a ^ b;
  } else {
    return numeric_xor_slow(a, b);
  }
}
function numericShl(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a << b;
  } else {
    return numeric_shl_slow(a, b);
  }
}
function numericUshr(a, b) {
  if (typeof a === "number" && typeof b === "number") {
    return a >>> b;
  } else {
    return numeric_ushr_slow(a, b);
  }
}
function numericNeg(a) {
  if (typeof a === "number") {
    return -a;
  } else {
    {
      let n = numeric(a);
      return -n;
    }
  }
}
function numericCompare(operator, a, b) {
  if (operator === "<") {
    return a < b;
  } else {
    if (operator === "<=") {
      return a <= b;
    } else {
      if (operator === ">") {
        return a > b;
      } else {
        return a >= b;
      }
    }
  }
}
function numeric_relation_slow(operator, left, right) {
  {
    let a = numericPrimitive(left);
    let b = numericPrimitive(right);
    let x = host_typeof(a);
    let y = host_typeof(b);
    if (!(x === "string" && y === "string" || x === "bigint" && y === "string" || x === "string" && y === "bigint")) {
      a = numeric(a);
      b = numeric(b);
    }
    return numericCompare(operator, a, b);
  }
}
function numericRelation(operator, left, right) {
  if (typeof left === "number" && typeof right === "number") {
    if (operator === "<") {
      return left < right;
    } else {
      if (operator === "<=") {
        return left <= right;
      } else {
        if (operator === ">") {
          return left > right;
        } else {
          return left >= right;
        }
      }
    }
  } else {
    return numeric_relation_slow(operator, left, right);
  }
}
function valueType(value) {
  {
    let type = host_typeof(value);
    if (value === null) {
      return "null";
    } else {
      if (!(type === "object") && !(type === "function")) {
        return type;
      } else {
        try {
          {
            let brand = (__eliscript_tdz_ready_123 === true ? host_descriptor : tdz("host_descriptor"))(value, (__eliscript_tdz_ready_143 === true ? host_symbol_for : tdz("host_symbol_for"))("eliscript.value.type"));
            if (__eliscript_truthy3(host_truthy(brand)) && __eliscript_truthy3((__eliscript_tdz_ready_133 === true ? host_own : tdz("host_own"))(brand, "value")) && (brand["value"] === "keyword" || brand["value"] === "symbol")) {
              return brand["value"];
            } else {
              {
                let kind = (__eliscript_tdz_ready_123 === true ? host_descriptor : tdz("host_descriptor"))(value, "kind");
                if (__eliscript_truthy3(host_truthy(kind)) && __eliscript_truthy3((__eliscript_tdz_ready_133 === true ? host_own : tdz("host_own"))(kind, "value"))) {
                  if (kind["value"] === "eliscript/keyword") {
                    return "keyword";
                  } else {
                    if (kind["value"] === "eliscript/symbol") {
                      return "symbol";
                    } else {
                      return type;
                    }
                  }
                } else {
                  return type;
                }
              }
            }
          }
        } catch (ignored) {
          return type;
        }
      }
    }
  }
}
// node_modules/eliscript/runtime/unicode-case-data.mjs
var __eliscript_truthy4 = (value) => value !== false && value != null;
var packed_digits = { A: 0, B: 1, C: 2, D: 3, E: 4, F: 5, G: 6, H: 7, I: 8, J: 9, K: 10, L: 11, M: 12, N: 13, O: 14, P: 15, Q: 16, R: 17, S: 18, T: 19, U: 20, V: 21, W: 22, X: 23, Y: 24, Z: 25, a: 26, b: 27, c: 28, d: 29, e: 30, f: 31, g: 32, h: 33, i: 34, j: 35, k: 36, l: 37, m: 38, n: 39, o: 40, p: 41, q: 42, r: 43, s: 44, t: 45, u: 46, v: 47, w: 48, x: 49, y: 50, z: 51, "0": 52, "1": 53, "2": 54, "3": 55, "4": 56, "5": 57, "6": 58, "7": 59, "8": 60, "9": 61, "+": 62, "/": 63 };
function packed_word(state) {
  {
    let answer = 0;
    let factor = 1;
    let more = true;
    while (__eliscript_truthy4(more)) {
      {
        let index = state["position"];
        let digit = packed_digits[state["source"][index]];
        state["position"] = index + 1;
        answer = answer + numericMul(numericAnd(digit, 31), factor);
        factor = numericMul(factor, 32), more = numericRelation(">=", digit, 32);
      }
    }
    return answer;
  }
}
function packed_signed(state) {
  {
    let word = packed_word(state);
    let half = numericUshr(word, 1);
    if (numericAnd(word, 1) === 0) {
      return half;
    } else {
      return numericSub(-1, half);
    }
  }
}
function packed_node(state, count) {
  if (count === 0) {
    return null;
  } else {
    {
      let left_count = numericUshr(count, 1);
      let left = packed_node(state, left_count);
      let low = state["end"] + 1 + packed_word(state);
      let high = low + packed_word(state);
      let pattern = state["patterns"][packed_word(state)];
      state["end"] = high;
      return { low, high, pattern, left, right: packed_node(state, numericDecrement(numericSub(count, left_count))) };
    }
  }
}
function packed_root(table) {
  {
    let tree = table["tree"];
    if (!(tree === undefined)) {
      return tree;
    } else {
      {
        let patterns = [];
        let state = { source: table["source"], position: 0, end: 127, patterns };
        let count = packed_word(state);
        let index = 0;
        while (numericRelation("<", index, count)) {
          {
            let tag = packed_word(state);
            let first = packed_signed(state);
            let second = numericRelation("<", tag, 16) ? first : packed_signed(state);
            patterns[index] = { tag, first, second };
          }
          index = index + 1;
        }
        {
          let root = packed_node(state, packed_word(state));
          table["tree"] = root;
          return root;
        }
      }
    }
  }
}
function packed_case(code, ascii, base, override, fallback) {
  if (numericRelation("<", code, 128)) {
    return ascii(code);
  } else {
    {
      let value = override === null ? undefined : packed_lookup(override, code, undefined);
      if (value === undefined) {
        return packed_lookup(base, code, fallback);
      } else {
        return value;
      }
    }
  }
}
function packed_lookup(table, code, fallback) {
  {
    let node = packed_root(table);
    let answer = fallback;
    while (!(node === null)) {
      if (numericRelation("<", code, node["low"])) {
        node = node["left"];
      } else {
        if (numericRelation(">", code, node["high"])) {
          node = node["right"];
        } else {
          if (numericRelation(">=", code, node["low"]) && numericRelation("<=", code, node["high"])) {
            {
              let pattern = node["pattern"];
              let tag = pattern["tag"];
              let odd = numericRelation(">=", tag, 16) && numericAnd(code, 1) === 1;
              let mode = numericRelation("<", tag, 16) ? tag : __eliscript_truthy4(odd) ? numericAnd(numericUshr(tag, 2), 3) : numericAnd(tag, 3);
              let value = __eliscript_truthy4(odd) ? pattern["second"] : pattern["first"];
              answer = mode === 0 ? code : mode === 1 ? value : code + value;
            }
          }
          node = null;
        }
      }
    }
    return answer;
  }
}
var packed_table_0 = { source: "5ECuuBC3IC/BCyHYABCvOSBACmXC3SCmMCBCiGCmKCikzCCkICwDCDC9ECraC+jVC+hVC4hVC8hVCjNC7MC5MCzMC1MC+0yCC20yCC9MCu2yCCwyyCCo0yCChNClNCu/UCi0yCC6/UCpNCrNCu+UCzNCm0yCC0yyCCpECxNCtEC1NCqxyCCkxyCCoFCSCrCCpCCVC9BC/DC9DC7DCxDC9CCrDCPCrFC/ECOCnHC/FCdC/CCjFCg8FC7mMC5mMCnmMCjmMClmMC3lMCpiMCk8kCCoglCCsuHCwjlCC7kPClkPChkPC/jPCxlPC1DCQC16NC56NC96NCh7NC0ECsFCoGCgICgHC8HCvHC/HCvGC/GCvDCjiOC7iOCpiOCriOC1iOC3iOC1jOC9iOC/iOCpjOCxjOCzjOC5jOC7jOClkOChkOCjkOCzkOCpmOC5kOC7kOCllOC3BCfCzBC1iVCviVC/lOCgDC/5BC/8rCCzr9DC1r9DC3r9DC5r9DC7r9DCjr9DClr9DC986DC/86DCh96DCv86DCl96DCvCCtCC1BCjCjI1BAApBABAWCBGCAADBuBEBAFBEECOGAAHBsBECEGAAIAAJCCECAKDAKFAKCALDAKAAMAANCAOCEECAKEAKCAKDCGCAKDAKBAPFAKAAQBAKAAQBAKAAQBOGAARBQEAASBAKAAQBAKDmBEDQEIAKCBTBAKEIEAAUAAVAAWAAXAAYBBZBAaBAbAAcDAZAAdBAeAAfAAgBAAhBBAiBAAjBAAhBAAkBAAlBCAjBBAmBAAnBCAoBHApBCAqBBArBAAqBDAsBAAqBAAtBABuBAAvBFAwBKAxBAAyBmFAzBrBCEDAKDCOSA0BbA1BAC2BAA3BAQCAA4BAICAA5BAB6BBA7BAA8BDA9BAA+BAA/BBWEAAgCAAhCAAiCAAjCBAkCCAKCAK0BfCAPhCBgBEJ0BECMGAAlCB+CExBlBmCAAnCo6CqBoCCCoC4XF/BikCApCAAqCAArCABsCAAtCAAuCAAvCAAwCBAKuHAxCDAyCQAzCyD0EEAA0CAA1CAA2CAA3CAA4CAA5CF+CEAH6CIF6CKH6CIH6CIF6CKA7CAA6CAA8CAA6CAA9CAA6CAA+CAA6CIH6CIB/CADgDABhDABiDABjDABkDCHlDAHmDAHnDAHoDAHpDAH5BAC6CAAqDAArDBAsDAAtDEAuDBAsDDA6CAAvDAAwDBAxDAAyDEAzDDB6CAA0DAA1DCA2DAA3DIB6CAA2DAA3DAA4DAAiCAA5DAA6DKA6CAA7DAA8DBA9DAA+DEA/DxKAgEhBPhEEAKraZiEm6BvBmCBAKDAjEAAkEBEGGAKCAKKiDEICGEAKMlBlEBAlEFAlEzoesBETaEnEMED8BEKCGCIEEAKECEAAmECSELOEECGCOEaAK8aAnEcvCoEg6TApEAAqEAArEAAsEAAtEAAuEAAvEMAwEAAxEAAyEAAzEAA0EphBZCtmBnB1EoEjB1E7EK2EBO2EBG2EBB2Ej4ByB5B9DVC65CfCgsVfC7BY3EuyehB4E", tree: undefined };
var packed_table_1 = { source: "CCAYAADv6pBAADCBl3xBYA", tree: undefined };
var packed_table_2 = { source: "CCAYAAI7IAAoGAAlxGAAi6iBCBDCBFAA0sZVA1pYYA", tree: undefined };
var packed_table_3 = { source: "UBmFB8EB4wBBwwBBk1CBizBB0wBB8rBVmxBABy5BBk0BBmxBBsEByEB4EBoFBs0CBqzCB2zCB6zCmB/CAApDABmFAC/MADfAD2OAEuoGAFAADABGAAH1FGIpBvBJCCJBBKEAJFCJBBKEAJFBDCAKAADKBDAALBAKAADKCJBBKEAJj42BAMAANAAOABMABPMAQAARAASAAQAAT", tree: undefined };
var packed_table_4 = { source: "GBiwBBgwBBk0BBy5BByEB4EQwYAAfAAh9GABBAABACgDADPADKABAAADACKABAAADACPADr42BAEAAF", tree: undefined };
var packed_table_5 = { source: "3CCgCSCACtMYACCxHCkNC8MCCC6MC+EC0MC2MC+MCmNCiNCqNCsNC0NCyNC2NCEChGCvDCjIC2iVClKCwiVClMCqECuECoHCsCCqCCgEC+DCQC3DCNCgFCeCgDCgmOCg9rCC/7FC97OCPYAPCzECRCrFCnGC/GC/HC7HC51OC9rQCrkQC4BCgBC0BCt/UCruHCt+UC3hVC5/UC9hVC7hVC9jVCnglCCvyyCCn0yCC90yCC10yCCh0yCCjxyCCzyyCCpxyCCg6BC/CCl0yCCvjlCCt2yCChkzCCwCCuCC2BCkC5FgCWABGAhBuBBBACBEBCODCsBBBAEAEDDAFACBBAGAAHBBIAAHCAJAAKAALAAHBAIAAMBANAAOAAHDANAAPBAQAEBBARAAHBARCAHBARAAHBBSACDBATAAHDAHHAUAAHBAUAAHBAUAQDCQBCAUACBBAVAAWAmBBBAXBQBHAYAAHBAZAAaCAHBAbAAcAAdAIBhJCBDAHIAeGAfBCgBBAhBBBiBBQABIAjBAjBIWBFAkBCAHBAlBAAHCCXAPmBAfAwBgBBJ0BBBAnBAMDC+CBClBoBp6ClBpBBApBFApByWvCqBAFjBzkCAHGqBrBCCrBgK0EBJAsBB+CBJHtBIFtBKHtBIHtBIFtBLGuBIHtBYHtBIHtBIHtBIBtBABvBAAwBLDxBAAwBLBtBAByBMBtBABzBAAlBLB0BAB1BAAwBpJA2BDA3BAA4BGA5BtBP6BTAHyZZ7Bw5BvBoBwBAHBA8BAA9BAA+BCEDBA/BAAgCAAhCAAiCBAHCAHIBjCAiDBICDEAHtqesBBTaBnEMBD8BBKCDBAkCAIBEAHBAlCCCBDSBBAmCAAnCAAoCAApCAAmCBAqCAArCAAsCAAtCAOBBAuCAAvCAAwCACDBAxCAOBBAyCYAHr5VZAlmBnBzCoEjBzC8EK0CBO0CBG0CBB0Cq3ByBhB9EVA65CfAgsVfAgCY1CnyehB2C", tree: undefined };
var packed_table_6 = { source: "CCASAADu6pBAADCBr2xBYA", tree: undefined };
var packed_table_7 = { source: "DCASAAaAhkzCIpgHAAh6iBBABAADCBFBBAACzrZVA6pYYA", tree: undefined };
var packed_table_8 = { source: "BBuwBBwFAA", tree: undefined };
var packed_table_9 = { source: "AA", tree: undefined };
var packed_table_10 = { source: "DBCVCAVAC4EqBAAKAAEAAFWABeABiGABDAEvGACiBAHBAeEAgDAAqBDACBACDABAAGCBABABCBASAByCABqEAIlFABlBAJoBA34ClBABAAFAACqBABDAgV1CACFAikCKAFqBACCAgC/FAgC1IACFAClBACFACHABGCAdAC0BABGABAADCABGADDACFAEMAFCABGA0DAANAAQMAlDAAEAACJABAADEAGGBACABFAEAACDAFEAEAARfADBAxZzBA24BkHAGDADBAMlBABAAFAAyoetBASdAkElDADDABsCAUFABCA1ZqBABNAGvCAg6TGAMEApgBZAGZAllBvCAgDjBAEjBA0DKABOABGABBABKABOABGABBAjOAACCABpBABIAlmByBANyBA9CVAKVA64C/BAgrV/BAgBYACYAspZ0CABmCABBACAACBACDABLABCCAFABgCABDACHABGABbABDABEABAADGABzKACYABYABeABYABeABYABeABYABeABYABHA05BJABTAGFAlI9BAykCjCAs/BZAGZAGZA", tree: undefined };
var packed_table_11 = { source: "DBCBAVACG1QAA4ppBBBCCCcABu1xBYBCYB", tree: undefined };
var packed_table_12 = { source: "DBCBAVACK1QAAzvGBBg6iBEBCCCFCBUAB+qZVBKVB6oYYBCYB", tree: undefined };
var packed_table_13 = { source: "DBCVACVCA9NoBAAECBEAACBA3P/FAEBAEAAJBABAA7HGAvGAAFAAxBsBABCBACCACBsBAALFAKKABAAjBAAKUAQAAlDHABJABDAhBCBeaA7CKA6BKAEAACAAYXArBCAsBAAHBAFIApB5BA3BCCEHAEAADGAKBANAAPAA6BAAEDAIAAUBAaAACBA5BAAEBAEBACCADAAeBADAALBA5BAAEEABBAEAAUBAWFABAA6BAACCBACAIAAHBALBAeAA9BAAMAAyBAADAA3BCCABAFCABDAHBALBAdAA6BAACAAGAAFBAUBAcBA5BBAEDAIAAUBAdAAoCAAHCABAA6CAACGALIAiDAACIAJCCAFApCBAbEB3BNABEABBAFKABjBAJAAmDDABFABBACBAZBAECAQDANAACBAGAAPAA+CAAgTCAydCAdBAeBAeBAgCBABGAIAACKADAAFAAtBEAzBAAhCBAiBAA2DCAEBAJAAGCA7GBACAA6BCCAFABCCCHAGJACAAnBAAItBACLAUDAwBCCADABAAFAAoBIAMBAgBDACBABCA4BCCAAADCBABA6BHACBAgCFAyCCABMABGAEAAGAADBAyB+BANAAiBkDA9NCBABALCANCANCANBAMEAIBAKAACAACEAxBEABJABAANAAQMAzBgBAr8CBAxDCA9DAAPAAgDfAvBAA1OAAkBDADEAFAA9CFA9CCA24bAAinBFAuIAAiDDABJABAAcDAwCBAOhBAuCAAXCAmDDADBAIAADAAEAAZBAFAA3EBAaRANAAmBHAZKAuBCAwBAACDACBARAAVBAiCFACBACBAMAAIAAjBAALAAzBCCABACBAFBABAAbAAOBAFBABAAkDEAJCA5DAACAAEAAw5TAAzEQA9RPADAAMPAiBAACAApFAAHAAGAALAAjBCCvBAAtBBAjCAAVCAhQAAiHAA1EEAlgBFABpBABIAmSCABBAFDAoBCAEAAlFBA9RDAmBAAaEABAA7JBAYAA0BFAmCKAxBDA7DAA2BOApBAACBAKCAxBDACBACAAEAAKAAyBCAkBEABHA+BAAMBA0BIAKDACAA/CCACCCAAAGAACAA9EAADHAVBA5BBADAAlBGADEAmCFANECOBA1CHACCABAAXAA0CFABAAEBABBAuHDAGBABBAbBA1CHACCBAAAqDCBCFABAAlDCBCDABEAjIIABBAgIBABAAEAAwEDACBAEAAgBJAoBFACDAIAAJFACCAuBMABBAmGCCABABAApGGABFABAAyCVACGABBABBA6DFADCCACBAFABAAoCBADCBhCAA5IBALBA0BEAFCCXAA1mFQAGOAomLLADCAguCEA7BGAJDA8PCAoBBAiPAA/BQAgCBABBANBA8/PDABGABBA+kDBABDA8yEtBACWAgRCAJPACGAeDA0ECA79B2BAExBAIAAOAAWEABOAwqBGABQACGABBABEAF9BAhBAAgFNAwLAA9BDA7PEA+HBAzHAACAAHBAFAAJAAwOGAtDHAv1CEAhgjYAAe/CAgEvHA", tree: undefined };
var packed_table_14 = { source: "BBAOvyGOACLAlojBAAz2ZAA0BBAkjDEABAAyTAA4wUBAv3dAACAAHBAFAAJAA", tree: undefined };
var packed_table_15 = { source: "CBABCc3gCAA3xEOACLAlojBAA8qZAAaEABAA1KAA0BCA+lBFANEAOBA7ZABhiBEABAAyTAAgMAAjuQLADCAwgDCAoBBAlUBA6vdBAzHAACAAHBAFAAJAA", tree: undefined };
function packed_ascii_0(code) {
  if (numericRelation("<", code, 97)) {
    return code;
  } else {
    if (numericRelation("<=", code, 122)) {
      return numericSub(code, 32);
    } else {
      return code;
    }
  }
}
function packed_ascii_1(code) {
  return 0;
}
function packed_ascii_2(code) {
  if (numericRelation("<", code, 65)) {
    return code;
  } else {
    if (numericRelation("<=", code, 90)) {
      return code + 32;
    } else {
      return code;
    }
  }
}
function packed_ascii_3(code) {
  if (numericRelation("<", code, 97)) {
    if (numericRelation("<", code, 65)) {
      return 0;
    } else {
      if (numericRelation("<=", code, 90)) {
        return 1;
      } else {
        return 0;
      }
    }
  } else {
    if (numericRelation("<=", code, 122)) {
      return 1;
    } else {
      return 0;
    }
  }
}
function packed_ascii_4(code) {
  if (numericRelation("<", code, 94)) {
    if (numericRelation("<", code, 46)) {
      if (numericRelation("<", code, 39)) {
        return 0;
      } else {
        if (numericRelation("<=", code, 39)) {
          return 1;
        } else {
          return 0;
        }
      }
    } else {
      if (numericRelation("<=", code, 46)) {
        return 1;
      } else {
        if (numericRelation("<", code, 58)) {
          return 0;
        } else {
          if (numericRelation("<=", code, 58)) {
            return 1;
          } else {
            return 0;
          }
        }
      }
    }
  } else {
    if (numericRelation("<=", code, 96)) {
      if (numericAnd(numericSub(code, 94), 1) === 0) {
        return 1;
      } else {
        return 0;
      }
    } else {
      return 0;
    }
  }
}
function unicode_case_data_upper_0_17(code) {
  return packed_case(code, packed_ascii_0, packed_table_0, null, code);
}
function unicode_case_data_upper_0_160(code) {
  return packed_case(code, packed_ascii_0, packed_table_0, packed_table_1, code);
}
function unicode_case_data_upper_0_151(code) {
  return packed_case(code, packed_ascii_0, packed_table_0, packed_table_2, code);
}
function unicode_case_data_upper_1_17(code) {
  return packed_case(code, packed_ascii_1, packed_table_3, null, 0);
}
function unicode_case_data_upper_1_160(code) {
  return packed_case(code, packed_ascii_1, packed_table_3, null, 0);
}
function unicode_case_data_upper_1_151(code) {
  return packed_case(code, packed_ascii_1, packed_table_3, null, 0);
}
function unicode_case_data_upper_2_17(code) {
  return packed_case(code, packed_ascii_1, packed_table_4, null, 0);
}
function unicode_case_data_upper_2_160(code) {
  return packed_case(code, packed_ascii_1, packed_table_4, null, 0);
}
function unicode_case_data_upper_2_151(code) {
  return packed_case(code, packed_ascii_1, packed_table_4, null, 0);
}
function unicode_case_data_lower_0_17(code) {
  return packed_case(code, packed_ascii_2, packed_table_5, null, code);
}
function unicode_case_data_lower_0_160(code) {
  return packed_case(code, packed_ascii_2, packed_table_5, packed_table_6, code);
}
function unicode_case_data_lower_0_151(code) {
  return packed_case(code, packed_ascii_2, packed_table_5, packed_table_7, code);
}
function unicode_case_data_lower_1_17(code) {
  return packed_case(code, packed_ascii_1, packed_table_8, null, 0);
}
function unicode_case_data_lower_1_160(code) {
  return packed_case(code, packed_ascii_1, packed_table_8, null, 0);
}
function unicode_case_data_lower_1_151(code) {
  return packed_case(code, packed_ascii_1, packed_table_8, null, 0);
}
function unicode_case_data_lower_2_17(code) {
  return packed_case(code, packed_ascii_1, packed_table_9, null, 0);
}
function unicode_case_data_lower_2_160(code) {
  return packed_case(code, packed_ascii_1, packed_table_9, null, 0);
}
function unicode_case_data_lower_2_151(code) {
  return packed_case(code, packed_ascii_1, packed_table_9, null, 0);
}
function unicode_case_data_cased_17(code) {
  return packed_case(code, packed_ascii_3, packed_table_10, null, 0);
}
function unicode_case_data_cased_160(code) {
  return packed_case(code, packed_ascii_3, packed_table_10, packed_table_11, 0);
}
function unicode_case_data_cased_151(code) {
  return packed_case(code, packed_ascii_3, packed_table_10, packed_table_12, 0);
}
function unicode_case_data_case_ignorable_17(code) {
  return packed_case(code, packed_ascii_4, packed_table_13, null, 0);
}
function unicode_case_data_case_ignorable_160(code) {
  return packed_case(code, packed_ascii_4, packed_table_13, packed_table_14, 0);
}
function unicode_case_data_case_ignorable_151(code) {
  return packed_case(code, packed_ascii_4, packed_table_13, packed_table_15, 0);
}

// node_modules/eliscript/runtime/unicode-case.mjs
var __eliscript_tdz_ready_04;
var __eliscript_tdz_ready_111;
var __eliscript_tdz_ready_25;
var __eliscript_tdz_ready_33;
var __eliscript_tdz_ready_43;
var __eliscript_tdz_ready_53;
var __eliscript_tdz_ready_63;
var __eliscript_tdz_ready_73;
var __eliscript_tdz_ready_83;
var __eliscript_tdz_ready_93;
var __eliscript_truthy5 = (value) => value !== false && value != null;
var installed = new globalThis.WeakMap;
__eliscript_tdz_ready_04 = true;
var apply_native = Reflect.apply;
__eliscript_tdz_ready_111 = true;
var intrinsic_array_join = globalThis.Array["prototype"]["join"];
__eliscript_tdz_ready_25 = true;
var intrinsic_string = globalThis.String;
__eliscript_tdz_ready_33 = true;
var intrinsic_code_point = intrinsic_string["prototype"]["codePointAt"];
__eliscript_tdz_ready_43 = true;
var intrinsic_from_code_point = intrinsic_string["fromCodePoint"];
__eliscript_tdz_ready_53 = true;
var intrinsic_regexp_exec = globalThis.RegExp["prototype"]["exec"];
__eliscript_tdz_ready_63 = true;
var non_ascii = new globalThis.RegExp("[^\\x00-\\x7f]");
__eliscript_tdz_ready_73 = true;
var ascii_upper = new globalThis.RegExp("[A-Z]");
__eliscript_tdz_ready_83 = true;
var ascii_lower = new globalThis.RegExp("[a-z]");
__eliscript_tdz_ready_93 = true;
function case_pattern_QMARK_(pattern, text) {
  return !((__eliscript_tdz_ready_111 === true ? apply_native : tdz("apply_native"))(__eliscript_tdz_ready_63 === true ? intrinsic_regexp_exec : tdz("intrinsic_regexp_exec"), pattern, [text]) === null);
}
function point(text, index) {
  return (__eliscript_tdz_ready_111 === true ? apply_native : tdz("apply_native"))(__eliscript_tdz_ready_43 === true ? intrinsic_code_point : tdz("intrinsic_code_point"), text, [index]);
}
function characters(code) {
  return (__eliscript_tdz_ready_111 === true ? apply_native : tdz("apply_native"))(__eliscript_tdz_ready_53 === true ? intrinsic_from_code_point : tdz("intrinsic_from_code_point"), __eliscript_tdz_ready_33 === true ? intrinsic_string : tdz("intrinsic_string"), [code]);
}
function tables(version) {
  if (version === 15.1) {
    return { upper: [unicode_case_data_upper_0_151, unicode_case_data_upper_1_151, unicode_case_data_upper_2_151], lower: [unicode_case_data_lower_0_151, unicode_case_data_lower_1_151, unicode_case_data_lower_2_151], cased: unicode_case_data_cased_151, ignorable: unicode_case_data_case_ignorable_151 };
  } else {
    if (version === 16) {
      return { upper: [unicode_case_data_upper_0_160, unicode_case_data_upper_1_160, unicode_case_data_upper_2_160], lower: [unicode_case_data_lower_0_160, unicode_case_data_lower_1_160, unicode_case_data_lower_2_160], cased: unicode_case_data_cased_160, ignorable: unicode_case_data_case_ignorable_160 };
    } else {
      if (version === 17) {
        return { upper: [unicode_case_data_upper_0_17, unicode_case_data_upper_1_17, unicode_case_data_upper_2_17], lower: [unicode_case_data_lower_0_17, unicode_case_data_lower_1_17, unicode_case_data_lower_2_17], cased: unicode_case_data_cased_17, ignorable: unicode_case_data_case_ignorable_17 };
      } else {
        return ((__eliscript_value_1) => {
          throw __eliscript_value_1;
        })(new globalThis.TypeError("Unicode case profile must be 15.1, 16, or 17"));
      }
    }
  }
}
function final_sigma(text, index, before, rules) {
  {
    let result = before;
    let done = false;
    while (before === 1 && !__eliscript_truthy5(done) && numericRelation("<", index, (text ?? []).length)) {
      {
        let code = point(text, index);
        if (rules["ignorable"](code) === 0) {
          done = true;
          if (rules["cased"](code) === 1) {
            result = 0;
          }
        }
        index = index + (numericRelation(">", code, 65535) ? 2 : 1);
      }
    }
    return result;
  }
}
function convert_profile(text, upper, rules) {
  {
    let mapping = rules[__eliscript_truthy5(upper) ? "upper" : "lower"];
    let first_map = mapping[0];
    let second_map = mapping[1];
    let third_map = mapping[2];
    let pieces = [];
    let chunk = "";
    let index = 0;
    let before = 0;
    while (numericRelation("<", index, (text ?? []).length)) {
      {
        let code = point(text, index);
        let step = numericRelation(">", code, 65535) ? 2 : 1;
        let first = first_map(code);
        let second = second_map(code);
        let third = third_map(code);
        if (!__eliscript_truthy5(upper) && code === 931 && final_sigma(text, index + step, before, rules) === 1) {
          first = 962;
        }
        chunk = chunk + characters(first);
        if (second !== 0) {
          chunk = chunk + characters(second);
        }
        if (third !== 0) {
          chunk = chunk + characters(third);
        }
        if (numericRelation(">=", (chunk ?? []).length, 4096)) {
          pieces["push"](chunk);
          chunk = "";
        }
        if (!__eliscript_truthy5(upper) && rules["ignorable"](code) === 0) {
          before = rules["cased"](code);
        }
        index = index + step;
      }
    }
    if (numericRelation(">", (chunk ?? []).length, 0)) {
      pieces["push"](chunk);
    }
    return (__eliscript_tdz_ready_111 === true ? apply_native : tdz("apply_native"))(__eliscript_tdz_ready_25 === true ? intrinsic_array_join : tdz("intrinsic_array_join"), pieces, [""]);
  }
}
function convert(text, upper, rules) {
  if (__eliscript_truthy5(case_pattern_QMARK_(__eliscript_tdz_ready_73 === true ? non_ascii : tdz("non_ascii"), text)) || __eliscript_truthy5(case_pattern_QMARK_(__eliscript_truthy5(upper) ? __eliscript_tdz_ready_93 === true ? ascii_lower : tdz("ascii_lower") : __eliscript_tdz_ready_83 === true ? ascii_upper : tdz("ascii_upper"), text))) {
    return convert_profile(text, upper, rules);
  } else {
    return text;
  }
}
function profile_method(name, upper, rules, string_constructor, function_prototype, type_error) {
  {
    let target = () => {
      return;
    };
    Object.setPrototypeOf(target, function_prototype);
    Object.defineProperty(target, "name", { value: name, configurable: true });
    Object.defineProperty(target, "length", { value: 0, configurable: true });
    return new globalThis.Proxy(target, { apply: (ignored, receiver, arguments$) => {
      if (receiver == null) {
        ((__eliscript_value_2) => {
          throw __eliscript_value_2;
        })(new type_error("String.prototype." + name + " called on null or undefined"));
      }
      if (valueType(receiver) === "symbol") {
        ((__eliscript_value_3) => {
          throw __eliscript_value_3;
        })(new type_error("Cannot convert a Symbol value to a string"));
      }
      {
        let text = (__eliscript_tdz_ready_111 === true ? apply_native : tdz("apply_native"))(string_constructor, undefined, [receiver]);
        return convert(text, upper, rules);
      }
    } });
  }
}
function installUnicodeCaseProfile(version, ...arguments$) {
  {
    let rules = tables(version);
    let requested_realm = (arguments$ ?? []).length === 0 ? undefined : arguments$[0];
    let realm = requested_realm === undefined ? globalThis.globalThis : requested_realm;
    if (!(__eliscript_truthy5(realm) && valueType(realm["String"]) === "function" && valueType(realm["Function"]) === "function" && valueType(realm["TypeError"]) === "function")) {
      ((__eliscript_value_4) => {
        throw __eliscript_value_4;
      })(new globalThis.TypeError("Unicode case profile requires a real String realm"));
    }
    {
      let string_constructor = realm["String"];
      let prototype = string_constructor["prototype"];
      let function_prototype = realm["Function"]["prototype"];
      let type_error = realm["TypeError"];
      let previous = (__eliscript_tdz_ready_04 === true ? installed : tdz("installed"))["get"](prototype);
      if (__eliscript_truthy5(previous) && previous["version"] === version) {
        return previous;
      } else {
        {
          let names = ["toUpperCase", "toLowerCase"];
          let index = 0;
          while (numericRelation("<", index, 2)) {
            {
              let descriptor = Object.getOwnPropertyDescriptor(prototype, names[index]);
              if (__eliscript_truthy5(__eliscript_truthy5(descriptor) ? !__eliscript_truthy5(descriptor["configurable"]) : !__eliscript_truthy5(Object.isExtensible(prototype)))) {
                ((__eliscript_value_5) => {
                  throw __eliscript_value_5;
                })(new type_error("Unicode case profile cannot replace a fixed String method"));
              }
            }
            index = index + 1;
          }
          {
            let upper = profile_method("toUpperCase", true, rules, string_constructor, function_prototype, type_error);
            let lower = profile_method("toLowerCase", false, rules, string_constructor, function_prototype, type_error);
            let state = Object.freeze({ version, upper, lower });
            Object.defineProperty(prototype, "toUpperCase", { value: upper, writable: true, enumerable: false, configurable: true });
            Object.defineProperty(prototype, "toLowerCase", { value: lower, writable: true, enumerable: false, configurable: true });
            (__eliscript_tdz_ready_04 === true ? installed : tdz("installed"))["set"](prototype, state);
            return state;
          }
        }
      }
    }
  }
}
installUnicodeCaseProfile(17);

// node_modules/eliscript/runtime/math.mjs
var __eliscript_truthy6 = (value) => value !== false && value != null;
var namespace = Reflect.get(globalThis.globalThis, "Math");
var apply_native2 = Reflect.apply;
var define_native = Object.defineProperty;
var same_native = Object.is;
var object_native = globalThis.Object;
var boolean_native = globalThis.Boolean;
var finite_native = Number.isFinite;
var nan_native = Number.isNaN;
var floor_native = namespace["floor"];
var power_native = namespace["pow"];
var sqrt_native = namespace["sqrt"];
var numbers_constructor = globalThis.Float64Array;
var type_error_native = globalThis.TypeError;
var range_error_native = globalThis.RangeError;
var iterator_key = globalThis.Symbol.iterator;
var words_constructor = globalThis.Uint32Array;
var view = new globalThis.DataView(new globalThis.ArrayBuffer(8));
var get_word = globalThis.DataView.prototype["getUint32"];
var set_word = globalThis.DataView.prototype["setUint32"];
var get_number = globalThis.DataView.prototype["getFloat64"];
var set_number = globalThis.DataView.prototype["setFloat64"];
function word_at(offset) {
  return apply_native2(get_word, view, [offset, true]);
}
function number_from_words(low, high) {
  apply_native2(set_word, view, [0, low, true]);
  apply_native2(set_word, view, [4, high, true]);
  return apply_native2(get_number, view, [0, true]);
}
function round_significand(significand, shift) {
  {
    let divisor = power_native(2, shift);
    let quotient = floor_native(numericDiv(significand, divisor));
    let remainder = numericSub(significand, numericMul(quotient, divisor));
    let half = numericDiv(divisor, 2);
    return quotient + (numericRelation(">", remainder, half) || remainder === half && numericRem(quotient, 2) === 1 ? 1 : 0);
  }
}
var f16round = (input) => {
  apply_native2(set_number, view, [0, input, true]);
  {
    let number = apply_native2(get_number, view, [0, true]);
    let low = word_at(0);
    let high = word_at(4);
    let negative = numericAnd(high, 2147483648) !== 0;
    let exponent = numericAnd(numericUshr(high, 20), 2047);
    let fraction = numericAnd(high, 1048575);
    if (exponent === 2047 || number === 0) {
      return number;
    } else {
      {
        let half_exponent = 0;
        let half_fraction = 0;
        let significand = numericMul(fraction + 1048576, 4294967296) + low;
        if (numericRelation(">=", exponent, 1039)) {
          half_exponent = 31;
        } else {
          if (numericRelation(">=", exponent, 1009)) {
            {
              let rounded = round_significand(significand, 42);
              half_exponent = numericSub(exponent, 1008);
              if (rounded === 2048) {
                rounded = 1024, half_exponent = half_exponent + 1;
              }
              half_fraction = numericRem(rounded, 1024);
            }
          } else {
            if (numericRelation(">=", exponent, 998)) {
              half_fraction = round_significand(significand, numericSub(1051, exponent));
              if (half_fraction === 1024) {
                half_exponent = 1, half_fraction = 0;
              }
            }
          }
        }
        {
          let magnitude = half_exponent === 31 ? globalThis.Infinity : half_exponent === 0 ? numericMul(half_fraction, power_native(2, -24)) : numericMul(1024 + half_fraction, power_native(2, numericSub(half_exponent, 25)));
          if (__eliscript_truthy6(negative)) {
            return numericNeg(magnitude);
          } else {
            return magnitude;
          }
        }
      }
    }
  }
};
function add_word(accumulator, index, value) {
  while (numericRelation(">", value, 0)) {
    {
      let total = accumulator[index] + numericRem(value, 65536);
      accumulator[index] = numericRem(total, 65536);
      value = floor_native(numericDiv(value, 65536)) + floor_native(numericDiv(total, 65536));
    }
    index = index + 1;
  }
  return null;
}
function add_number(accumulator, low, high, exponent) {
  {
    let shift = exponent === 0 ? 0 : numericDecrement(exponent);
    let index = floor_native(numericDiv(shift, 16));
    let scale = power_native(2, numericRem(shift, 16));
    let upper = numericOr(numericAnd(high, 1048575), exponent === 0 ? 0 : 1048576);
    add_word(accumulator, index, numericMul(numericAnd(low, 65535), scale));
    add_word(accumulator, index + 1, numericMul(numericUshr(low, 16), scale));
    add_word(accumulator, index + 2, numericMul(numericAnd(upper, 65535), scale));
    return add_word(accumulator, index + 3, numericMul(numericUshr(upper, 16), scale));
  }
}
function accumulator_bit(accumulator, position) {
  return numericAnd(numericUshr(accumulator[floor_native(numericDiv(position, 16))], numericRem(position, 16)), 1);
}
function finish_sum(positive, negative, all_minus_zero) {
  {
    let index = 134;
    let comparison = 0;
    while (numericRelation(">=", index, 0) && comparison === 0) {
      {
        let left = positive[index];
        let right = negative[index];
        if (left !== right) {
          comparison = numericRelation(">", left, right) ? 1 : -1;
        }
      }
      index = numericDecrement(index);
    }
    if (comparison === 0) {
      if (__eliscript_truthy6(all_minus_zero)) {
        return -0;
      } else {
        return 0;
      }
    } else {
      {
        let large = numericRelation(">", comparison, 0) ? positive : negative;
        let small = numericRelation(">", comparison, 0) ? negative : positive;
        let sign = numericRelation("<", comparison, 0) ? 2147483648 : 0;
        let borrow = 0;
        index = 0;
        while (numericRelation("<", index, 135)) {
          {
            let difference = numericSub(numericSub(large[index], small[index]), borrow);
            borrow = numericRelation("<", difference, 0) ? 1 : 0;
            large[index] = numericRelation("<", difference, 0) ? difference + 65536 : difference;
          }
          index = index + 1;
        }
        index = 134;
        while (large[index] === 0) {
          index = numericDecrement(index);
        }
        {
          let length = numericMul(index, 16);
          let top = large[index];
          while (numericRelation(">", top, 0)) {
            length = length + 1, top = numericUshr(top, 1);
          }
          if (numericRelation("<=", length, 52)) {
            return number_from_words(large[0] + numericMul(large[1], 65536), sign + large[2] + numericMul(large[3], 65536));
          } else {
            if (numericRelation(">", length, 2098)) {
              return number_from_words(0, sign + 2146435072);
            } else {
              {
                let shift = numericSub(length, 53);
                let significand = 0;
                let position = numericDecrement(length);
                let sticky = false;
                while (numericRelation(">=", position, shift)) {
                  significand = numericMul(significand, 2) + accumulator_bit(large, position), position = numericDecrement(position);
                }
                if (numericRelation(">", shift, 0)) {
                  position = numericSub(shift, 2);
                  while (numericRelation(">=", position, 0) && !__eliscript_truthy6(sticky)) {
                    if (accumulator_bit(large, position) === 1) {
                      sticky = true;
                    }
                    position = numericDecrement(position);
                  }
                  if (accumulator_bit(large, numericDecrement(shift)) === 1 && (__eliscript_truthy6(sticky) || numericRem(significand, 2) === 1)) {
                    significand = significand + 1;
                  }
                }
                if (significand === 9007199254740992) {
                  significand = 4503599627370496, shift = shift + 1;
                }
                if (numericRelation(">=", shift, 2046)) {
                  return number_from_words(0, sign + 2146435072);
                } else {
                  return number_from_words(numericRem(significand, 4294967296), sign + numericMul(shift + 1, 1048576) + numericSub(floor_native(numericDiv(significand, 4294967296)), 1048576));
                }
              }
            }
          }
        }
      }
    }
  }
}
function object_p2(value) {
  return ((__eliscript_value_1) => __eliscript_truthy6(__eliscript_value_1) ? same_native(object_native(value), value) : __eliscript_value_1)(!(value == null));
}
function number_p(value) {
  return ((__eliscript_value_2) => __eliscript_truthy6(__eliscript_value_2) ? __eliscript_value_2 : ((__eliscript_value_3) => __eliscript_truthy6(__eliscript_value_3) ? __eliscript_value_3 : ((__eliscript_value_4) => __eliscript_truthy6(__eliscript_value_4) ? __eliscript_value_4 : same_native(value, numericNeg(globalThis.Infinity)))(same_native(value, globalThis.Infinity)))(nan_native(value)))(finite_native(value));
}
function close_abrupt(iterator, error) {
  try {
    {
      let method = iterator["return"];
      if (!(method == null)) {
        {
          let result = apply_native2(method, iterator, []);
          if (!__eliscript_truthy6(object_p2(result))) {
            ((__eliscript_value_5) => {
              throw __eliscript_value_5;
            })(new type_error_native("iterator return must be an object"));
          }
        }
      }
    }
  } catch (ignored) {}
  return ((__eliscript_value_6) => {
    throw __eliscript_value_6;
  })(error);
}
var sumPrecise = (items) => {
  {
    let method = items[iterator_key];
    let iterator = apply_native2(method, items, []);
    if (!__eliscript_truthy6(object_p2(iterator))) {
      ((__eliscript_value_7) => {
        throw __eliscript_value_7;
      })(new type_error_native("iterator must be an object"));
    }
    {
      let next = iterator["next"];
      let positive = new words_constructor(135);
      let negative = new words_constructor(135);
      let all_minus_zero = true;
      let nan = false;
      let positive_infinity = false;
      let negative_infinity = false;
      let count = 0;
      let done = false;
      while (!__eliscript_truthy6(done)) {
        {
          let step = apply_native2(next, iterator, []);
          if (!__eliscript_truthy6(object_p2(step))) {
            ((__eliscript_value_8) => {
              throw __eliscript_value_8;
            })(new type_error_native("iterator result must be an object"));
          }
          if (__eliscript_truthy6(boolean_native(step["done"]))) {
            done = true;
          } else {
            {
              let item = step["value"];
              if (numericRelation(">=", count, 9007199254740991)) {
                close_abrupt(iterator, new range_error_native("too many sumPrecise elements"));
              }
              if (!__eliscript_truthy6(number_p(item))) {
                close_abrupt(iterator, new type_error_native("sumPrecise requires Number elements"));
              }
              count = count + 1;
              all_minus_zero = ((__eliscript_value_9) => __eliscript_truthy6(__eliscript_value_9) ? same_native(item, -0) : __eliscript_value_9)(all_minus_zero);
              if (__eliscript_truthy6(nan_native(item))) {
                nan = true;
              } else {
                if (__eliscript_truthy6(same_native(item, globalThis.Infinity))) {
                  positive_infinity = true;
                } else {
                  if (__eliscript_truthy6(same_native(item, numericNeg(globalThis.Infinity)))) {
                    negative_infinity = true;
                  } else {
                    if (!(__eliscript_truthy6(nan) || __eliscript_truthy6(positive_infinity) || __eliscript_truthy6(negative_infinity))) {
                      apply_native2(set_number, view, [0, item, true]);
                      {
                        let low = word_at(0);
                        let high = word_at(4);
                        let exponent = numericAnd(numericUshr(high, 20), 2047);
                        add_number(numericAnd(high, 2147483648) !== 0 ? negative : positive, low, high, exponent);
                      }
                    }
                  }
                }
              }
            }
          }
        }
      }
      if (__eliscript_truthy6(nan) || __eliscript_truthy6(positive_infinity) && __eliscript_truthy6(negative_infinity)) {
        return globalThis.NaN;
      } else {
        if (__eliscript_truthy6(positive_infinity)) {
          return globalThis.Infinity;
        } else {
          if (__eliscript_truthy6(negative_infinity)) {
            return numericNeg(globalThis.Infinity);
          } else {
            return finish_sum(positive, negative, all_minus_zero);
          }
        }
      }
    }
  }
};
define_native(f16round, "name", { value: "f16round", writable: false, enumerable: false, configurable: true });
define_native(f16round, "length", { value: 1, writable: false, enumerable: false, configurable: true });
define_native(sumPrecise, "name", { value: "sumPrecise", writable: false, enumerable: false, configurable: true });
define_native(sumPrecise, "length", { value: 1, writable: false, enumerable: false, configurable: true });
var hypot = (...inputs) => {
  {
    let values = new numbers_constructor((inputs ?? []).length);
    let maximum = 0;
    let infinite = false;
    let nan = false;
    let index = 0;
    let sum = 0;
    let correction = 0;
    while (numericRelation("<", index, (inputs ?? []).length)) {
      apply_native2(set_number, view, [0, inputs[index], true]);
      {
        let number = apply_native2(get_number, view, [0, true]);
        let magnitude = numericRelation("<", number, 0) ? numericNeg(number) : number;
        values[index] = magnitude;
        if (magnitude !== magnitude) {
          nan = true;
        } else {
          if (magnitude === numericDiv(1, 0)) {
            infinite = true;
          } else {
            if (numericRelation(">", magnitude, maximum)) {
              maximum = magnitude;
            }
          }
        }
      }
      index = index + 1;
    }
    if (__eliscript_truthy6(infinite)) {
      return numericDiv(1, 0);
    } else {
      if (__eliscript_truthy6(nan)) {
        return numericDiv(0, 0);
      } else {
        if (maximum === 0) {
          return 0;
        } else {
          index = 0;
          while (numericRelation("<", index, (values ?? []).length)) {
            {
              let ratio = numericDiv(values[index], maximum);
              let term = numericSub(numericMul(ratio, ratio), correction);
              let next = sum + term;
              correction = numericSub(numericSub(next, sum), term);
              sum = next;
            }
            index = index + 1;
          }
          return numericMul(maximum, sqrt_native(sum));
        }
      }
    }
  }
};
var pow = (base, exponent) => {
  apply_native2(set_number, view, [0, base, true]);
  {
    let x = apply_native2(get_number, view, [0, true]);
    apply_native2(set_number, view, [0, exponent, true]);
    {
      let y = apply_native2(get_number, view, [0, true]);
      let scratch_view = new globalThis.DataView(new globalThis.ArrayBuffer(32));
      {
        let pow_load_f64 = null;
        let pow_store_f64 = null;
        let pow_load_u32 = null;
        let pow_store_u32 = null;
        let pow_literal = null;
        let pow_abs = null;
        let pow_neg = null;
        let pow_sqrt = null;
        let pow_and = null;
        let pow_or = null;
        let pow_xor = null;
        let pow_shl = null;
        let pow_shr = null;
        let heap_math_exp_unsigned = null;
        let heap_math_exp_scale = null;
        let heap_math_kernel_pow = null;
        pow_load_f64 = (offset) => {
          return apply_native2(get_number, scratch_view, [offset, true]);
        };
        pow_store_f64 = (offset, value) => {
          return apply_native2(set_number, scratch_view, [offset, value, true]);
        };
        pow_load_u32 = (offset) => {
          return apply_native2(get_word, scratch_view, [offset, true]);
        };
        pow_store_u32 = (offset, value) => {
          return apply_native2(set_word, scratch_view, [offset, value, true]);
        };
        pow_literal = (value) => {
          return value;
        };
        pow_abs = (value) => {
          if (value === 0) {
            return 0;
          } else {
            if (numericRelation("<", value, 0)) {
              return numericNeg(value);
            } else {
              return value;
            }
          }
        };
        pow_neg = (value) => {
          return numericNeg(value);
        };
        pow_sqrt = (value) => {
          return sqrt_native(value);
        };
        pow_and = (a, b) => {
          return numericUshr(numericAnd(a, b), 0);
        };
        pow_or = (a, b) => {
          return numericUshr(numericOr(a, b), 0);
        };
        pow_xor = (a, b) => {
          return numericUshr(numericXor(a, b), 0);
        };
        pow_shl = (a, b) => {
          return numericUshr(numericShl(a, b), 0);
        };
        pow_shr = (a, b) => {
          return numericUshr(a, b);
        };
        heap_math_exp_unsigned = (scratch) => {
          pow_store_u32(scratch + 16, pow_load_u32(scratch + 24));
          pow_store_u32(scratch + 20, 1127219200);
          pow_store_f64(scratch + 16, numericSub(pow_load_f64(scratch + 16), pow_literal(4503599627370496)));
          return 0;
        };
        heap_math_exp_scale = (scratch) => {
          {
            let x = pow_load_f64(scratch);
            let high = pow_load_u32(scratch + 4);
            let n = pow_load_u32(scratch + 8);
            let exponent = pow_and(pow_shr(high, 20), 2047);
            let result = x;
            if (x === pow_literal(0) || exponent === 2047) {
              result = x + x;
            } else {
              if (exponent === 0) {
                x = numericMul(x, pow_literal(18014398509481984)), n = numericSub(n, 54);
                pow_store_f64(scratch + 16, x);
                high = pow_load_u32(scratch + 20);
                exponent = pow_and(pow_shr(high, 20), 2047);
              }
              {
                let target = exponent + n;
                if (numericRelation(">=", target, 4095)) {
                  result = numericMul(pow_and(high, 2147483648) !== 0 ? pow_literal(-1) : pow_literal(1), numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)));
                } else {
                  if (numericRelation(">", target, 2048)) {
                    pow_store_f64(scratch + 16, x);
                    pow_store_u32(scratch + 20, pow_or(pow_and(high, 2148532223), pow_shl(numericSub(target, 2048), 20)));
                    result = pow_load_f64(scratch + 16);
                  } else {
                    if (numericRelation("<=", target, 1994)) {
                      result = numericMul(pow_and(high, 2147483648) !== 0 ? pow_literal(-1) : pow_literal(1), numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001)));
                    } else {
                      pow_store_f64(scratch + 16, x);
                      pow_store_u32(scratch + 20, pow_or(pow_and(high, 2148532223), pow_shl(numericSub(target, 1994), 20)));
                      result = numericMul(pow_load_f64(scratch + 16), pow_literal(0.00000000000000005551115123125783));
                    }
                  }
                }
              }
            }
            pow_store_f64(scratch, result);
          }
          return 0;
        };
        heap_math_kernel_pow = (scratch) => {
          {
            let x = pow_load_f64(scratch);
            let y = pow_load_f64(scratch + 8);
            let hx = pow_load_u32(scratch + 4);
            let lx = pow_load_u32(scratch);
            let hy = pow_load_u32(scratch + 12);
            let ly = pow_load_u32(scratch + 8);
            let ix = pow_and(hx, 2147483647);
            let iy = pow_and(hy, 2147483647);
            let nx = pow_shr(hx, 31);
            let ny = pow_shr(hy, 31);
            let yisint = 0;
            let ax = pow_abs(x);
            let sign = pow_literal(1);
            let result = pow_literal(0);
            let done = 0;
            if (nx !== 0) {
              if (numericRelation(">=", iy, 1128267776)) {
                yisint = 2;
              } else {
                if (numericRelation(">=", iy, 1072693248)) {
                  {
                    let k = numericSub(pow_shr(iy, 20), 1023);
                    let j = 0;
                    if (numericRelation(">", k, 20)) {
                      j = pow_shr(ly, numericSub(52, k));
                      if (pow_shl(j, numericSub(52, k)) === ly) {
                        yisint = numericSub(2, pow_and(j, 1));
                      }
                    } else {
                      if (ly === 0) {
                        j = pow_shr(iy, numericSub(20, k));
                        if (pow_shl(j, numericSub(20, k)) === iy) {
                          yisint = numericSub(2, pow_and(j, 1));
                        }
                      }
                    }
                  }
                }
              }
            }
            if (pow_or(iy, ly) === 0) {
              result = pow_literal(1), done = 1;
            } else {
              if (x !== x || y !== y) {
                result = x + y, done = 1;
              } else {
                if (iy === 2146435072 && ly === 0) {
                  result = ax === pow_literal(1) ? numericDiv(pow_literal(0), pow_literal(0)) : numericRelation(">", ax, pow_literal(1)) ? ny === 0 ? pow_abs(y) : pow_literal(0) : ny !== 0 ? pow_abs(y) : pow_literal(0), done = 1;
                } else {
                  if (iy === 1072693248 && ly === 0) {
                    result = ny === 0 ? x : numericDiv(pow_literal(1), x), done = 1;
                  } else {
                    if (hy === 1073741824 && ly === 0) {
                      result = numericMul(x, x), done = 1;
                    } else {
                      if (hy === 1074266112 && ly === 0) {
                        result = numericMul(numericMul(x, x), x), done = 1;
                      } else {
                        if (hy === 1074790400 && ly === 0) {
                          {
                            let square = numericMul(x, x);
                            result = numericMul(square, square), done = 1;
                          }
                        } else {
                          if (hy === 1071644672 && ly === 0 && nx === 0) {
                            result = pow_sqrt(x), done = 1;
                          } else {
                            if (lx === 0 && (ix === 0 || ix === 2146435072 || ix === 1072693248)) {
                              result = ny === 0 ? ax : numericDiv(pow_literal(1), ax), done = 1;
                              if (nx !== 0) {
                                if (ix === 1072693248 && yisint === 0) {
                                  result = numericDiv(pow_literal(0), pow_literal(0));
                                } else {
                                  if (yisint === 1) {
                                    result = pow_neg(result);
                                  }
                                }
                              }
                            } else {
                              if (nx !== 0 && yisint === 0) {
                                result = numericDiv(pow_literal(0), pow_literal(0)), done = 1;
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
            if (done === 0) {
              if (nx !== 0 && yisint === 1) {
                sign = pow_literal(-1);
              }
              {
                let t1 = pow_literal(0);
                let t2 = pow_literal(0);
                let u = pow_literal(0);
                let v = pow_literal(0);
                let w = pow_literal(0);
                let t0 = pow_literal(0);
                let r = pow_literal(0);
                let ph = pow_literal(0);
                let pl = pow_literal(0);
                let z = pow_literal(0);
                let n = 2048;
                if (numericRelation(">", iy, 1105199104)) {
                  if (numericRelation(">", iy, 1139802112) && numericRelation("<=", ix, 1072693247)) {
                    result = ny !== 0 ? numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)) : numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001)), done = 1;
                  } else {
                    if (numericRelation(">", iy, 1139802112) && numericRelation(">=", ix, 1072693248)) {
                      result = ny === 0 ? numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)) : numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001)), done = 1;
                    } else {
                      if (numericRelation("<", ix, 1072693247)) {
                        result = numericMul(sign, ny !== 0 ? numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)) : numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001))), done = 1;
                      } else {
                        if (numericRelation(">", ix, 1072693248)) {
                          result = numericMul(sign, ny === 0 ? numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)) : numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001))), done = 1;
                        }
                      }
                    }
                  }
                  if (done === 0) {
                    t0 = numericSub(ax, pow_literal(1));
                    w = numericMul(numericMul(t0, t0), numericSub(pow_literal(0.5), numericMul(t0, numericSub(pow_literal(0.3333333333333333), numericMul(t0, pow_literal(0.25))))));
                    u = numericMul(pow_literal(1.4426950216293335), t0);
                    v = numericSub(numericMul(t0, pow_literal(0.000000019259629911266175)), numericMul(w, pow_literal(1.4426950408889634)));
                    t1 = u + v;
                    pow_store_f64(scratch + 16, t1);
                    pow_store_u32(scratch + 16, 0);
                    t1 = pow_load_f64(scratch + 16);
                    t2 = numericSub(v, numericSub(t1, u));
                  }
                } else {
                  {
                    let k = 0;
                    let j = 0;
                    let ss = pow_literal(0);
                    let s2 = pow_literal(0);
                    let sh = pow_literal(0);
                    let sl = pow_literal(0);
                    let th = pow_literal(0);
                    let tl = pow_literal(0);
                    let bp = pow_literal(1);
                    let dph = pow_literal(0);
                    let dpl = pow_literal(0);
                    let zh = pow_literal(0);
                    let zl = pow_literal(0);
                    let dn = pow_literal(0);
                    if (numericRelation("<", ix, 1048576)) {
                      ax = numericMul(ax, pow_literal(9007199254740992)), n = 1995;
                      pow_store_f64(scratch + 16, ax);
                      ix = pow_load_u32(scratch + 20);
                    }
                    n = n + numericSub(pow_shr(ix, 20), 1023), j = pow_and(ix, 1048575), ix = pow_or(j, 1072693248);
                    if (numericRelation("<=", j, 235662)) {
                      k = 0;
                    } else {
                      if (numericRelation("<", j, 767610)) {
                        k = 1;
                      } else {
                        k = 0, n = n + 1, ix = numericSub(ix, 1048576);
                      }
                    }
                    if (k === 1) {
                      bp = pow_literal(1.5), dph = pow_literal(0.5849624872207642), dpl = pow_literal(0.00000001350039202129749);
                    }
                    pow_store_f64(scratch + 16, ax);
                    pow_store_u32(scratch + 20, ix);
                    ax = pow_load_f64(scratch + 16);
                    u = numericSub(ax, bp), v = numericDiv(pow_literal(1), ax + bp), ss = numericMul(u, v), sh = ss;
                    pow_store_f64(scratch + 16, sh);
                    pow_store_u32(scratch + 16, 0);
                    sh = pow_load_f64(scratch + 16);
                    pow_store_u32(scratch + 16, 0);
                    pow_store_u32(scratch + 20, pow_or(pow_shr(ix, 1), 536870912) + 524288 + pow_shl(k, 18));
                    th = pow_load_f64(scratch + 16), tl = numericSub(ax, numericSub(th, bp));
                    sl = numericMul(v, numericSub(numericSub(u, numericMul(sh, th)), numericMul(sh, tl))), s2 = numericMul(ss, ss);
                    r = pow_literal(0.20697501780033842);
                    r = pow_literal(0.23066074577556175) + numericMul(s2, r);
                    r = pow_literal(0.272728123808534) + numericMul(s2, r);
                    r = pow_literal(0.33333332981837743) + numericMul(s2, r);
                    r = pow_literal(0.4285714285785502) + numericMul(s2, r);
                    r = numericMul(numericMul(s2, s2), pow_literal(0.5999999999999946) + numericMul(s2, r));
                    r = r + numericMul(sl, sh + ss), s2 = numericMul(sh, sh), th = pow_literal(3) + s2 + r;
                    pow_store_f64(scratch + 16, th);
                    pow_store_u32(scratch + 16, 0);
                    th = pow_load_f64(scratch + 16);
                    tl = numericSub(r, numericSub(numericSub(th, pow_literal(3)), s2)), u = numericMul(sh, th), v = numericMul(sl, th) + numericMul(tl, ss), ph = u + v;
                    pow_store_f64(scratch + 16, ph);
                    pow_store_u32(scratch + 16, 0);
                    ph = pow_load_f64(scratch + 16);
                    pl = numericSub(v, numericSub(ph, u)), zh = numericMul(pow_literal(0.9617967009544373), ph);
                    zl = numericMul(pow_literal(-0.000000007028461650952758), ph) + numericMul(pl, pow_literal(0.9617966939259756)) + dpl;
                    pow_store_u32(scratch + 24, n);
                    heap_math_exp_unsigned(scratch);
                    dn = numericSub(pow_load_f64(scratch + 16), pow_literal(2048));
                    t1 = zh + zl + dph + dn;
                    pow_store_f64(scratch + 16, t1);
                    pow_store_u32(scratch + 16, 0);
                    t1 = pow_load_f64(scratch + 16);
                    t2 = numericSub(zl, numericSub(numericSub(numericSub(t1, dn), dph), zh));
                  }
                }
                if (done === 0) {
                  pow_store_f64(scratch + 16, y);
                  pow_store_u32(scratch + 16, 0);
                  {
                    let y1 = pow_load_f64(scratch + 16);
                    pl = numericMul(numericSub(y, y1), t1) + numericMul(y, t2), ph = numericMul(y1, t1), z = pl + ph;
                  }
                  if (numericRelation(">", z, pow_literal(1024)) || z === pow_literal(1024) && numericRelation(">", pl + pow_literal(0.00000000000000008008566259537294), numericSub(z, ph))) {
                    result = numericMul(sign, numericMul(pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000), pow_literal(1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000))), done = 1;
                  } else {
                    if (numericRelation("<", z, pow_literal(-1075)) || z === pow_literal(-1075) && numericRelation("<=", pl, numericSub(z, ph))) {
                      result = numericMul(sign, numericMul(pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001), pow_literal(0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001))), done = 1;
                    }
                  }
                  if (done === 0) {
                    n = 2048;
                    pow_store_f64(scratch + 16, z);
                    {
                      let j = pow_load_u32(scratch + 20);
                      let i = pow_and(j, 2147483647);
                      if (numericRelation(">", i, 1071644672)) {
                        {
                          let rounded = j + pow_shr(1048576, numericSub(pow_shr(i, 20), 1022));
                          let exponent = numericSub(pow_shr(pow_and(rounded, 2147483647), 20), 1023);
                          let magnitude = pow_shr(pow_or(pow_and(rounded, 1048575), 1048576), numericSub(20, exponent));
                          pow_store_u32(scratch + 16, 0);
                          pow_store_u32(scratch + 20, pow_and(rounded, pow_xor(pow_shr(1048575, exponent), 4294967295)));
                          t0 = pow_load_f64(scratch + 16), n = pow_and(j, 2147483648) !== 0 ? numericSub(2048, magnitude) : 2048 + magnitude;
                          ph = numericSub(ph, t0);
                        }
                      }
                    }
                    t0 = pl + ph;
                    pow_store_f64(scratch + 16, t0);
                    pow_store_u32(scratch + 16, 0);
                    t0 = pow_load_f64(scratch + 16);
                    u = numericMul(t0, pow_literal(0.6931471824645996));
                    v = numericMul(numericSub(pl, numericSub(t0, ph)), pow_literal(0.6931471805599453)) + numericMul(t0, pow_literal(-0.000000001904654299957768));
                    z = u + v, w = numericSub(v, numericSub(z, u)), t0 = numericMul(z, z);
                    r = pow_literal(0.000000041381367970572385);
                    r = pow_literal(-0.0000016533902205465252) + numericMul(t0, r);
                    r = pow_literal(0.00006613756321437934) + numericMul(t0, r);
                    r = pow_literal(-0.0027777777777015593) + numericMul(t0, r);
                    t1 = numericSub(z, numericMul(t0, pow_literal(0.16666666666666602) + numericMul(t0, r)));
                    r = numericSub(numericDiv(numericMul(z, t1), numericSub(t1, pow_literal(2))), w + numericMul(z, w));
                    z = numericSub(pow_literal(1), numericSub(r, z));
                    pow_store_f64(scratch, z);
                    pow_store_u32(scratch + 8, n);
                    heap_math_exp_scale(scratch);
                    result = numericMul(sign, pow_load_f64(scratch));
                  }
                }
              }
            }
            pow_store_f64(scratch, result);
          }
          return 0;
        };
        pow_store_f64(0, x);
        pow_store_f64(8, y);
        heap_math_kernel_pow(0);
        return pow_load_f64(0);
      }
    }
  }
};
define_native(pow, "name", { value: "pow", writable: false, enumerable: false, configurable: true });
define_native(pow, "length", { value: 2, writable: false, enumerable: false, configurable: true });
define_native(namespace, "pow", { value: pow, writable: true, enumerable: false, configurable: true });
define_native(hypot, "name", { value: "hypot", writable: false, enumerable: false, configurable: true });
define_native(hypot, "length", { value: 2, writable: false, enumerable: false, configurable: true });
define_native(namespace, "hypot", { value: hypot, writable: true, enumerable: false, configurable: true });
define_native(namespace, "f16round", { value: f16round, writable: true, enumerable: false, configurable: true });
define_native(namespace, "sumPrecise", { value: sumPrecise, writable: true, enumerable: false, configurable: true });

// assets/raw/mobile.mjs
var __eliscript_truthy7 = (value) => value !== false && value != null;
function isMobileViewport(width, breakpoint) {
  {
    let bp = __eliscript_truthy7(breakpoint) ? breakpoint : 768;
    return numericRelation("<=", width, bp);
  }
}
function selectTabState(tabs, activeId) {
  {
    let result = [];
    let idx = 0;
    while (numericRelation("<", idx, (tabs ?? []).length)) {
      {
        let tab = tabs[idx];
        let id = tab["id"];
        result["push"]({ id, active: id === activeId });
      }
      idx = idx + 1;
    }
    return result;
  }
}
function setTheme(theme, rootEl) {
  {
    const __eliscript_value_1 = __eliscript_truthy7(rootEl) ? rootEl : document.documentElement;
    {
      let target = __eliscript_value_1;
      if (__eliscript_truthy7(target)) {
        if (theme === "light" || theme === "dark") {
          target["setAttribute"]("data-theme", theme);
        } else {
          target["removeAttribute"]("data-theme");
        }
      }
      return theme;
    }
  }
}
function installKeyboardInset(win, doc) {
  {
    const __eliscript_value_2 = __eliscript_truthy7(win) ? win : window;
    {
      let targetWin = __eliscript_value_2;
      {
        const __eliscript_value_3 = __eliscript_truthy7(doc) ? doc : document;
        {
          let targetDoc = __eliscript_value_3;
          {
            let vv = ((__eliscript_value_4) => __eliscript_truthy7(__eliscript_value_4) ? targetWin["visualViewport"] : __eliscript_value_4)(targetWin);
            let updateInset = () => {
              if (__eliscript_truthy7(vv) && __eliscript_truthy7(targetDoc) && __eliscript_truthy7(targetDoc["documentElement"])) {
                {
                  let raw = numericSub(targetWin["innerHeight"], vv["height"] + vv["offsetTop"]);
                  let inset = globalThis.Math["max"](0, globalThis.Math["round"](raw));
                  return targetDoc["documentElement"]["style"]["setProperty"]("--webx-kb-inset", String(inset) + String("px"));
                }
              } else {
                return null;
              }
            };
            if (__eliscript_truthy7(vv)) {
              vv["addEventListener"]("resize", updateInset);
              vv["addEventListener"]("scroll", updateInset);
              updateInset();
            }
            return () => {
              if (__eliscript_truthy7(vv) && typeof vv.removeEventListener === "function") {
                vv["removeEventListener"]("resize", updateInset);
                return vv["removeEventListener"]("scroll", updateInset);
              } else {
                return null;
              }
            };
          }
        }
      }
    }
  }
}
function initMobileShell(options) {
  {
    const __eliscript_value_5 = __eliscript_truthy7(options) ? options : {};
    {
      let opts = __eliscript_value_5;
      {
        const __eliscript_value_6 = __eliscript_truthy7(opts["document"]) ? opts["document"] : document;
        {
          let doc = __eliscript_value_6;
          {
            const __eliscript_value_7 = __eliscript_truthy7(opts["window"]) ? opts["window"] : window;
            {
              let win = __eliscript_value_7;
              {
                let keepPanelsVisible = !!__eliscript_truthy7(opts["keepPanelsVisible"]);
                let onActivate = opts["onActivate"];
                let tabs = doc["querySelectorAll"]("[data-webx-tab]");
                let panels = doc["querySelectorAll"]("[data-webx-panel]");
                let tabCleanups = [];
                let activate = null;
                let toggleDrawer = null;
                let updateInset = null;
                let destroyInset = null;
                let destroy = null;
                activate = (id) => {
                  {
                    let i = 0;
                    let j = 0;
                    while (numericRelation("<", i, (tabs ?? []).length)) {
                      {
                        let tab = tabs[i];
                        if (tab["getAttribute"]("data-webx-tab") === id) {
                          tab["setAttribute"]("aria-current", "page");
                        } else {
                          tab["removeAttribute"]("aria-current");
                        }
                      }
                      i = i + 1;
                    }
                    if (!__eliscript_truthy7(keepPanelsVisible)) {
                      while (numericRelation("<", j, (panels ?? []).length)) {
                        {
                          let panel = panels[j];
                          panel["hidden"] = !(panel["getAttribute"]("data-webx-panel") === id);
                        }
                        j = j + 1;
                      }
                    }
                    if (__eliscript_truthy7(onActivate)) {
                      return onActivate(id);
                    } else {
                      return null;
                    }
                  }
                };
                toggleDrawer = (drawerId, force) => {
                  {
                    let el = doc["querySelector"](String('[data-webx-drawer="') + String(drawerId) + String('"]'));
                    if (__eliscript_truthy7(el)) {
                      {
                        const __eliscript_value_8 = el["getAttribute"]("data-open") === "true";
                        {
                          let cur = __eliscript_value_8;
                          {
                            const __eliscript_value_9 = typeof force === "boolean" ? force : !__eliscript_truthy7(cur);
                            {
                              let next = __eliscript_value_9;
                              el["setAttribute"]("data-open", __eliscript_truthy7(next) ? "true" : "false");
                              return next;
                            }
                          }
                        }
                      }
                    } else {
                      return null;
                    }
                  }
                };
                updateInset = () => {
                  {
                    let vv = win["visualViewport"];
                    if (__eliscript_truthy7(vv) && __eliscript_truthy7(doc["documentElement"])) {
                      {
                        let raw = numericSub(win["innerHeight"], vv["height"] + vv["offsetTop"]);
                        let inset = globalThis.Math["max"](0, globalThis.Math["round"](raw));
                        return doc["documentElement"]["style"]["setProperty"]("--webx-kb-inset", String(inset) + String("px"));
                      }
                    } else {
                      return null;
                    }
                  }
                };
                {
                  let k = 0;
                  while (numericRelation("<", k, (tabs ?? []).length)) {
                    {
                      let tab = tabs[k];
                      let id = tab["getAttribute"]("data-webx-tab");
                      if (__eliscript_truthy7(id)) {
                        {
                          let handler = () => {
                            return activate(id);
                          };
                          tab["addEventListener"]("click", handler);
                          tabCleanups["push"](() => {
                            if (typeof tab.removeEventListener === "function") {
                              return tab["removeEventListener"]("click", handler);
                            } else {
                              return null;
                            }
                          });
                        }
                      }
                    }
                    k = k + 1;
                  }
                }
                destroyInset = installKeyboardInset(win, doc);
                destroy = () => {
                  {
                    let m = 0;
                    while (numericRelation("<", m, (tabCleanups ?? []).length)) {
                      tabCleanups[m]();
                      m = m + 1;
                    }
                  }
                  if (__eliscript_truthy7(destroyInset)) {
                    return destroyInset();
                  } else {
                    return null;
                  }
                };
                return { activate, toggleDrawer, updateInset, destroy };
              }
            }
          }
        }
      }
    }
  }
}
function initDisplayMenu(options) {
  {
    const __eliscript_value_10 = ((__eliscript_value_11) => __eliscript_truthy7(__eliscript_value_11) ? __eliscript_value_11 : {})(options);
    {
      let opts = __eliscript_value_10;
      {
        const __eliscript_value_12 = ((__eliscript_value_13) => __eliscript_truthy7(__eliscript_value_13) ? __eliscript_value_13 : document)(opts["document"]);
        {
          let doc = __eliscript_value_12;
          {
            const __eliscript_value_14 = ((__eliscript_value_15) => __eliscript_truthy7(__eliscript_value_15) ? __eliscript_value_15 : window)(opts["window"]);
            {
              let win = __eliscript_value_14;
              {
                let root = ((__eliscript_value_16) => __eliscript_truthy7(__eliscript_value_16) ? __eliscript_value_16 : doc["documentElement"])(opts["root"]);
                let extraRoot = opts["extraRoot"];
                let menu = ((__eliscript_value_17) => __eliscript_truthy7(__eliscript_value_17) ? __eliscript_value_17 : doc["querySelector"](".webx-display-menu"))(opts["menu"]);
                let storagePrefix = ((__eliscript_value_18) => __eliscript_truthy7(__eliscript_value_18) ? __eliscript_value_18 : "webx-display")(opts["storageKey"]);
                let customRestore = opts["restore"];
                let onChange = opts["onChange"];
                let themeBtns = doc["querySelectorAll"]("[data-webx-theme-choice]");
                let fontBtns = doc["querySelectorAll"]("[data-webx-font-choice]");
                let ctrlBtns = doc["querySelectorAll"]("[data-webx-controls-choice]");
                let applyChoice = null;
                let restore = null;
                let save = null;
                let bindGroup = null;
                save = (key, val) => {
                  if (__eliscript_truthy7(win) && __eliscript_truthy7(win["localStorage"])) {
                    try {
                      return win["localStorage"]["setItem"](String(storagePrefix) + String(":") + String(key), val);
                    } catch (_err) {
                      return null;
                    }
                  } else {
                    return null;
                  }
                };
                restore = (key) => {
                  if (__eliscript_truthy7(customRestore)) {
                    return customRestore(key);
                  } else {
                    if (__eliscript_truthy7(win) && __eliscript_truthy7(win["localStorage"])) {
                      try {
                        return win["localStorage"]["getItem"](String(storagePrefix) + String(":") + String(key));
                      } catch (_err) {
                        return null;
                      }
                    } else {
                      return null;
                    }
                  }
                };
                applyChoice = (attr, buttons, value, persist) => {
                  if (__eliscript_truthy7(root) && __eliscript_truthy7(value)) {
                    root["setAttribute"](attr, value);
                  }
                  if (__eliscript_truthy7(extraRoot) && __eliscript_truthy7(value) && attr === "data-theme") {
                    extraRoot["setAttribute"](attr, value);
                  }
                  {
                    let i = 0;
                    while (numericRelation("<", i, (buttons ?? []).length)) {
                      {
                        let btn = buttons[i];
                        let match = btn["getAttribute"](String("data-webx-") + String(attr === "data-theme" ? "theme" : attr === "data-font" ? "font" : "controls") + String("-choice")) === value;
                        btn["setAttribute"]("aria-checked", __eliscript_truthy7(match) ? "true" : "false");
                        btn["setAttribute"]("aria-pressed", __eliscript_truthy7(match) ? "true" : "false");
                      }
                      i = i + 1;
                    }
                  }
                  if (__eliscript_truthy7(persist)) {
                    if (__eliscript_truthy7(onChange)) {
                      return onChange(attr, value);
                    } else {
                      return save(attr, value);
                    }
                  } else {
                    return null;
                  }
                };
                bindGroup = (attr, dataAttr, buttons, fallback) => {
                  {
                    let saved = restore(attr);
                    let existing = ((__eliscript_value_19) => __eliscript_truthy7(__eliscript_value_19) ? root["getAttribute"](attr) : __eliscript_value_19)(root);
                    let initial = ((__eliscript_value_20) => __eliscript_truthy7(__eliscript_value_20) ? __eliscript_value_20 : ((__eliscript_value_21) => __eliscript_truthy7(__eliscript_value_21) ? __eliscript_value_21 : attr === "data-theme" ? null : fallback)(existing))(saved);
                    if (__eliscript_truthy7(initial)) {
                      applyChoice(attr, buttons, initial, false);
                    }
                    {
                      let i = 0;
                      while (numericRelation("<", i, (buttons ?? []).length)) {
                        {
                          let btn = buttons[i];
                          btn["addEventListener"]("click", () => {
                            return applyChoice(attr, buttons, btn["getAttribute"](dataAttr), true);
                          });
                        }
                        i = i + 1;
                      }
                      return null;
                    }
                  }
                };
                if (__eliscript_truthy7(menu) && __eliscript_truthy7(root)) {
                  bindGroup("data-theme", "data-webx-theme-choice", themeBtns, "light");
                  bindGroup("data-font", "data-webx-font-choice", fontBtns, "serif");
                  bindGroup("data-controls-display", "data-webx-controls-choice", ctrlBtns, "both");
                  doc["addEventListener"]("keydown", (ev) => {
                    if (ev["key"] === "Escape" && __eliscript_truthy7(menu["open"])) {
                      menu["open"] = false;
                      menu["removeAttribute"]("open");
                      {
                        let sum = menu["querySelector"]("summary");
                        if (__eliscript_truthy7(sum)) {
                          return sum["focus"]();
                        } else {
                          return null;
                        }
                      }
                    } else {
                      return null;
                    }
                  });
                  doc["addEventListener"]("click", (ev) => {
                    if (__eliscript_truthy7(menu["open"]) && __eliscript_truthy7(ev["target"]) && !__eliscript_truthy7(menu["contains"](ev["target"]))) {
                      menu["open"] = false;
                      return menu["removeAttribute"]("open");
                    } else {
                      return null;
                    }
                  });
                }
                return { applyTheme: (v) => {
                  return applyChoice("data-theme", themeBtns, v, true);
                }, applyFont: (v) => {
                  return applyChoice("data-font", fontBtns, v, true);
                }, applyControls: (v) => {
                  return applyChoice("data-controls-display", ctrlBtns, v, true);
                } };
              }
            }
          }
        }
      }
    }
  }
}
export {
  initDisplayMenu,
  initMobileShell,
  installKeyboardInset,
  isMobileViewport,
  selectTabState,
  setTheme
};

//# debugId=1B47CDC01BBE0EAB64756E2164756E21
//# sourceMappingURL=mobile.mjs.map
