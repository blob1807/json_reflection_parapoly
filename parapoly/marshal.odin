package json_parapoly

import "base:runtime"
import ir "base:intrinsics"

import "core:math"
import "core:strconv"
import "core:unicode/utf8"
import "core:unicode/utf16"

import "core:fmt"


Marshal_State :: struct {
    buf: [dynamic]u8,
    depth: int,
    indent: string,
}

// Type-ID, Type-Info, Mulit-pointers, Procedure Pointers, & any aren't handled
marshal :: proc(v: $T, indent := "    ", alloc := context.allocator) -> (string, bool) {
    s := Marshal_State {
        buf = make([dynamic]u8, alloc),
        depth = 0,
        indent = indent,
    }
    ok := marshal_value(&s, v)
    shrink(&s.buf)
    return string(s.buf[:]), ok
}


marshal_value :: proc(s: ^Marshal_State, v_in: $T) -> bool 
where !ir.type_is_any(T), !ir.type_is_multi_pointer(T), !ir.type_is_typeid(T), !ir.type_is_proc(T) {
    when ir.type_is_dereferenceable(T) {
        return marshal_value(s, v_in^)

    } else when ir.type_is_rune(T) {
        append(&s.buf, '"')
        marshal_rune(s, rune(v_in))
        append(&s.buf, '"')

     } else when ir.type_is_integer(T) {
        SIGNED :: ir.type_is_unsigned(T) == false
        buf: [40]byte
        when size_of(T) <= 64 {
            str := strconv.write_bits(buf[:], u64(v_in), 10, SIGNED, size_of(T)*8, "0123456789", nil)
        } else {
            str := strconv.write_bits_128(buf[:], u128(v_in), 10, SIGNED, size_of(T)*8, "0123456789", nil)
        }
        append(&s.buf, str)

    } else when ir.type_is_float(T) {
        f := f64(v_in)
        #partial switch math.classify(f) {
        case .Neg_Inf: append(&s.buf, "-Infinity"); return true
        case .Inf: append(&s.buf, "Infinity"); return true
        case .NaN: append(&s.buf, "NaN"); return true
        }

        buf: [64]byte
        str := strconv.write_float(buf[1:], f, 'g', 2*size_of(T), 8*size_of(T))
        if str[0] == '+' {
            str = str[1:]
        }
        append(&s.buf, str)

     } else when ir.type_is_complex(T) {
        append(&s.buf, '[')
        marshal_value(s, real(v_in)) or_return
        append(&s.buf, ", ")
        marshal_value(s, imag(v_in)) or_return
        append(&s.buf, ']')

     } else when ir.type_is_quaternion(T) {
        append(&s.buf, '[')
        marshal_value(s, imag(v_in)) or_return
        append(&s.buf, ", ")
        marshal_value(s, jmag(v_in)) or_return
        append(&s.buf, ", ")
        marshal_value(s, kmag(v_in)) or_return
        append(&s.buf, ", ")
        marshal_value(s, real(v_in)) or_return
        append(&s.buf, ']')

    } else when ir.type_is_boolean(T) {
        append(&s.buf, "true" if v_in else "false")

    } else when ir.type_is_enum(T) {
        en: string
        info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Enum)
        ev := runtime.Type_Info_Enum_Value(v_in)
        for val, idx in info.values {
            if val == ev {
                en = info.names[idx]
                break
            }
        }
        if en == "" {
            return marshal_value(s, (ir.type_core_type(T))(v_in))
        }
        marshal_string(s, en)

     } else when ir.type_is_string(T) {
        when ir.type_is_cstring(T) {
            marshal_string(string(s), v_int)
        } else when ir.type_is_cstring16(T) { 
            marshal_string(string16(s), v_int)
        } else { 
            marshal_string(s, v_in)
        }
        return true
    
    } else when ir.type_is_struct(T) {
        return marshal_struct(s, v_in)

    } else when ir.type_is_slice(T) || ir.type_is_dynamic_array(T) {
        return marshal_array(s, v[:])

    }  else when ir.type_is_array(T) || ir.type_is_fixed_capacity_dynamic_array(T) {
        v := (^T)(any(v_in).data)
        return marshal_array(s, v[:])

    } else when ir.type_is_simd_vector(T) {
        arr := transmute([len(T)]ir.type_elem_type(T))v_in
        return marshal_array(s, arr[:])

    } else when ir.type_is_enumerated_array(T) {
        return marshal_enum_array(s, v_in)

    } else when ir.type_is_union(T) {
        return marshal_union(s, v_in)
    
    } else when ir.type_is_matrix(T) {
        return marshal_matrix(s, v_in)

    } else when ir.type_is_map(T) {
        return marshal_map(s, v_in)

    } else when ir.type_is_bit_set(T) {
        first := true
        append(&s.buf, '[')
        for val in v_in {
            if !first {
                append(&s.buf, ", ")
            }
            first = false
            marshal_value(s, val) or_return
        }
        append(&s.buf, ']')

        return true

    } else when ir.type_is_bit_field(T) {
        return marshal_bit_field(s, v_in)

    } else {
        #panic("Unsupported type")
    }

    return true
}


marshal_array :: proc(s: ^Marshal_State, data: []$T) -> bool {
    IS_OBJ :: ir.type_is_struct(T) || ir.type_is_map(T) || ir.type_is_bit_field(T) || ir.type_is_enumerated_array(T)
    when IS_OBJ { s.depth += 1 }
    append(&s.buf, '[')
    for elm, i in data {
        if i != 0 { append(&s.buf, ", ") }
        when IS_OBJ {
            append(&s.buf, "\n")
            marshal_indent(s)
        }
        marshal_value(s, elm) or_return
    }
    when IS_OBJ {
        s.depth -= 1
        append(&s.buf, "\n")
        marshal_indent(s)
    }
    append(&s.buf, ']')
    return true
}


marshal_indent :: proc(s: ^Marshal_State) {
    for _ in 0..<s.depth {
        append(&s.buf, s.indent)
    }
}


marshal_key :: proc(s: ^Marshal_State, key: $T) where ir.type_is_string(T) {
    marshal_string(s, key)
    append(&s.buf, ": ")
}


marshal_string :: proc(s: ^Marshal_State, str: $T) where ir.type_is_string(T) {
    append(&s.buf, '"')
    for r in str {
        marshal_rune(s, r)
    }
    append(&s.buf, '"')
} 


marshal_rune :: proc(s: ^Marshal_State, r: rune) {
    is_printable :: proc(r: rune) -> bool {
		if r <= 0xff {
			switch r {
			case 0x20..=0x7e:
				return true
			case 0xa1..=0xff:
                // ¡ through ÿ except for the soft hyphen
				return r != 0xad
			}
		}
		return false
	}

    DIGITS := "0123456789abcdef" // "0123456789ABCDEF"

    if r == '"' || r == '\\' {
        append(&s.buf, '\\')
        append(&s.buf, byte(r))
        return
    }

    switch r {
	case '\a': append(&s.buf, `\a`)
	case '\b': append(&s.buf, `\b`)
	case '\e': append(&s.buf, `\e`)
	case '\f': append(&s.buf, `\f`)
	case '\n': append(&s.buf, `\n`)
	case '\r': append(&s.buf, `\r`)
	case '\t': append(&s.buf, `\t`)
	case '\v': append(&s.buf, `\v`)
    case:
        if is_printable(r) {
            if r < 32 {
                buf: [4]u8
                str := strconv.write_bits(buf[:], u64(r), 16, false, 32, DIGITS, {})
                switch len(str) {
                case 0: buf = '0'
                case 1: buf.xw  = buf.wx;  buf.xyz = '0'
                case 2: buf.zw  = buf.xy;  buf.xy  = '0'
                case 3: buf.yzw = buf.xyz; buf.x   = '0'
                }
                append(&s.buf, `\u`)
                append(&s.buf, ..buf[:])

            } else {
                buf, n := utf8.encode_rune(r)
                append(&s.buf, ..buf[:n])
            }
            return
        }

        switch c := r; {
        case r > utf16.MAX_RUNE:
            c = 0xfffd
			fallthrough
        case c < 0x10000:
            append(&s.buf, `\u`)
            for i := 12; i >= 0; i -= 4 {
                append(&s.buf, DIGITS[c>>uint(i) & 0xf])
            }
        case:
            buf: [2]u16
            utf16.encode(buf[:], []rune{c})
            for bc in buf {
                append(&s.buf, `\u`)
                for i := 12; i >= 0; i -= 4 {
                    append(&s.buf, DIGITS[bc>>uint(i) & 0xf])
                }
            }
        }
    }
}


marshal_enum_array :: proc(s: ^Marshal_State, arr: $T/[$E]$V) -> bool where ir.type_is_enum(E) {
    enum_t := type_info_of(ir.type_base_type(E)).variant.(^runtime.Type_Info_Enum)

    append(&s.buf, "{\n")
    s.depth += 1
    
    for elm, e_val in v_in {
        name: string
        for v, idx in enum_t.values {
            if v == runtime.Type_Info_Enum_Value(e_val) {
                name = enum_t.names[idx]
                break
            }
        }
        if name == "" { return false }

        marshal_indent(s)
        marshal_key(s, name)
        marshal_value(s, elm) or_return

        if i < len(v_in) { append(&s.buf, ',') }
        append(&s.buf, '\n')
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')

    return false
}


marshal_matrix :: proc(s: ^Marshal_State, m: $T/matrix[$R, $C]$E) -> bool {
    append(&s.buf, "[\n")
    s.depth += 1

    for row in 0..<R {
        marshal_indent(s)
        append(&s.buf, '[')
        for col in 0..<C {
            if col != 0 { append(&s.buf, ", ") }
            marshal_value(s, m[row, col]) or_return
        }
        append(&s.buf, ']')
        if row != R-1 { append(&s.buf, ',') }
        append(&s.buf, '\n')
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, ']')

    return true
}

marshal_map :: proc(s: ^Marshal_State, m: $T/map[$K]$V) -> bool where ir.type_is_string(K) || ir.type_is_integer(K) {
    append(&s.buf, "{\n")
    s.depth += 1
    i: int
    for key, val in m {
        if i != 0 { marshal_indent(s) }

        when ir.type_is_string(K) {
            when ir.type_is_cstring(K) {
                marshal_key(s, string(key))
            } else when ir.type_is_cstring16(K) {
                marshal_key(s, string16(key))
            } else {
                marshal_key(s, key)
            }

        } else {
            SIGNED :: ir.type_is_unsigned(T) == false
            buf: [40]byte
            when size_of(K) <= 64 {
                str := strconv.write_bits(buf[:], u64(key), 10, SIGNED, size_of(K)*8, "0123456789", nil)
            } else {
                str := strconv.write_bits_128(buf[:], u128(key), 10, SIGNED, size_of(K)*8, "0123456789", nil)
            }
            marshal_key(s, str)
        }
        
        marshal_value(s, val) or_return
        i += 1
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')
    
    return true
}


marshal_union :: proc(s: ^Marshal_State, u: $T) -> bool where intrinsics.type_is_union(T) {
    VARS :: ir.type_union_variant_count(T)
    when VARS == 0 {
        append(&s.buf, "null")
        return true

    } else when VARS == 1 {
        if v, ok := u.?; ok {
            return marshal_value(s, v)
        }
        append(&s.buf, "null")
        return true

    } else {
        RAW :: struct {
            _:   [ir.type_union_tag_offset(T)]byte, 
            tag: ir.type_union_tag_type(T),
        }
        tag := (transmute(RAW)u).tag
        when intrinsics.type_has_nil(T) {
            if tag == 0 {
                append(&s.buf, "null")
                return true
            }
            tag -= 1
        }

        return marshal_union_value(s, u, u64(tag), 0, alloc)
    }
}

marshal_union_value :: proc(s: ^Marshal_State, u: $T, tag: u64, $IDX: u64) -> bool where intrinsics.type_is_union(T) {
    VT :: intrinsics.type_variant_type_of(T, IDX)
    if tag != IDX {
        when IDX+1 < intrinsics.type_union_variant_count(T) { 
            return unmarshal_union_value(s, u, tag, IDX + 1)
        } else {
            return false
        }
    }
    if v, ok := u.(VT); ok {
        return marshal_value(s, v)
    }
    return false
}

marshal_struct :: proc(s: ^Marshal_State, val: $T) -> bool where ir.type_is_struct(T) {
    info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Struct)
    assert(info.soa_kind != .Fixed_Capacity_Dynamic)
    if .raw_union in info.flags {
        return false
    }

    when ir.type_has_nil(T) {
        field_count := info.field_count
        length := int(info.soa_len)
        v := any(val)

        if info.soa_kind == .Slice {
            field_count = info.field_count-1 // len
            length = (^int)(uintptr(v.data) + info.offsets[field_count])^

        } else if info.soa_kind == .Dynamic {
            field_count = info.field_count-3 // len, cap, allocator
            length = (^int)(uintptr(v.data) + info.offsets[field_count])^
        }
        soa_info := SOA_Field_Info{ info, int(field_count), length }
    }

    append(&s.buf, "{\n")
    s.depth += 1

    FIELDS :: ir.type_struct_field_count(T)
    when FIELDS == 0 {

    } else when FIELDS == 1 && ir.type_has_nil(T) == false {
        FT :: type_of(compress_values(expand_values(val)))
        name := info.names[0]
        ptr := uintptr(any(val).data) + info.offsets[0]

        marshal_indent(s)
        marshal_key(s, name)

        when ir.type_has_nil(T) {
            marshal_array(s, (FT)(ptr)[:length]) or_return
        } else {
            marshal_value(s, (^FT)(ptr)^) or_return
        }
        append(&s.buf, '\n')
    
    } else {
        COM :: type_of(compress_values(expand_values(val)))
        ptr := (^T)(any(val).data)

        when ir.type_has_nil(T) {
            marshal_soa_field(s, ptr, soa_info, 0, COM) or_return
        } else {
            marshal_struct_field(s, ptr, info, 0, COM) or_return
        }
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')
    return true
}

SOA_Field_Info :: struct {
    info: ^runtime.Type_Info_Struct, 
    count: int, 
    length: int,
}

marshal_soa_field :: proc(s: ^Marshal_State, v: ^$T, info: SOA_Field_Info, $IDX: u64, $COM: typeid) -> bool where ir.type_is_struct(T), ir.type_is_struct(COM) {
    NAME :: ir.type_canonical_name([IDX][0]u8)
    STR  :: NAME[1: len(NAME)-6]
    FT   :: distinct ir.type_field_type(COM, "v" + STR)

    when ir.type_is_multi_pointer(FT) {
        name := info.info.names[IDX]
        ptr := (^FT)(uintptr(v) + info.info.offsets[IDX])

        marshal_indent(s)
        marshal_key(s, name)
        marshal_array(s, ptr[:info.length]) or_return

        if int(IDX) != info.count - 1 { append(&s.buf, ',') }
        append(&s.buf, '\n')
        fmt.println(IDX)
        when IDX+1 < ir.type_struct_field_count(T) {
            return marshal_soa_field(s, v, info, IDX + 1, COM)
        } else {
            return false
        }
    
    } else {
        return true
    }
}

marshal_struct_field :: proc(s: ^Marshal_State, v: ^$T, info: ^runtime.Type_Info_Struct, $IDX: u64, $COM: typeid) -> bool where ir.type_is_struct(T), ir.type_is_struct(COM) {
    NAME :: ir.type_canonical_name([IDX][0]u8)
    STR  :: NAME[1: len(NAME)-6]
    FT   :: distinct ir.type_field_type(COM, "v" + STR)

    name := info.names[IDX]
    ptr := (^FT)(uintptr(v) + info.offsets[IDX])

    marshal_indent(s)
    marshal_key(s, name)
    marshal_value(s, ptr^) or_return

    when IDX != ir.type_struct_field_count(T)-1 { append(&s.buf, ',') }
    append(&s.buf, '\n')

    when IDX+1 < ir.type_struct_field_count(T) {
        return marshal_struct_field(s, v, info, IDX + 1, COM)
    } else {
        return true
    }
}

marshal_bit_field :: proc(s: ^Marshal_State, val: $T) -> bool where ir.type_is_bit_field(T) {
    info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Bit_Field)
    v := val
    ptr := ([^]byte)(&v)

    append(&s.buf, "{\n")
    s.depth += 1

    for idx in 0..<info.field_count {
        marshal_indent(s)
        marshal_key(s, info.names[idx])
        bit_offset := info.bit_offsets[idx]
        bit_size := info.bit_sizes[idx]

        value: u64
        for i in 0..<bit_size {
            j := i + bit_offset
            k := j & 7
            B := u64(ptr[j / 8])
            value |= B >> k & 1 << i
        }

        type := info.types[idx]
        if is_endian_big(type) {
            value <<= u64(8*type.size) - u64(bit_size)
        }

        c_info := runtime.type_info_base(runtime.type_info_core(type))
        #partial switch i in c_info.variant {
        case ^runtime.Type_Info_Integer: 
            if i.signed {
                // Sign extention
                m := u64(1 << (bit_size - 1))
                value = (value ~ m) - m
            }
        }

        b_info := runtime.type_info_base(type)
        check: #partial switch i in b_info.variant {
        case ^runtime.Type_Info_Integer: 
            if i.signed {
                marshal_value(s, i64(value)) or_return
            } else {
                marshal_value(s, value) or_return
            }
            
        case ^runtime.Type_Info_Enum:
            for val, pos in i.values {
                if val == runtime.Type_Info_Enum_Value(value) {
                    marshal_string(s, i.names[pos])
                    break check
                }
            }
            marshal_value(s, value) or_return

        case ^runtime.Type_Info_Rune:
            marshal_value(s, rune(value)) or_return
            
        case:
            return false
        }

        if idx != info.field_count-1 { append(&s.buf, ",") }
        append(&s.buf, '\n')
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')

    return  true
}
