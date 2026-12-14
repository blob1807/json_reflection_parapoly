package json_reflection

import "base:runtime"
import "base:intrinsics"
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

// Type-ID, Type-Info, Mulit-pointers & Procedure Pointers aren't handled.  
// Doesn't use any struct tags.
marshal :: proc(v: any, indent := "    ", alloc := context.allocator) -> (string, bool) {
    s := Marshal_State {
        buf = make([dynamic]u8, alloc),
        indent = indent,
    }
    ok := marshal_value(&s, v)
    shrink(&s.buf)
    return string(s.buf[:]), ok
}


marshal_value :: proc(s: ^Marshal_State, v_in: any) -> bool {
    ti := runtime.type_info_base(type_info_of(v_in.id))
    v := any{v_in.data, ti.id}

    switch info in ti.variant {
    case ^runtime.Type_Info_Named: return false
    case ^runtime.Type_Info_Any:
        return marshal_value(s, (^any)(v.data)^)

    case ^runtime.Type_Info_Pointer:
        ptr := (^rawptr)(v.data)
        return marshal_value(s, any{ptr, info.elem.id})

    case ^runtime.Type_Info_Integer:
        buf: [40]byte
        str: string
        if ti.size <= 64 {
            u := cast_to_u64(v)
            str = strconv.write_bits(buf[:], u, 10, info.signed, 8*ti.size, "0123456789", nil)
        } else {
            u := cast_to_u128(v)
            str = strconv.write_bits_128(buf[:], u, 10, info.signed, 8*ti.size, "0123456789", nil)
        }
        append(&s.buf, str)

    case ^runtime.Type_Info_Float: 
        f: f64
        switch i in v {
        case f16:   f = f64(i)
        case f16be: f = f64(i)
        case f16le: f = f64(i)
        case f32:   f = f64(i)
        case f32be: f = f64(i)
        case f32le: f = f64(i)
        case f64:   f = f64(i)
        case f64be: f = f64(i)
        case f64le: f = f64(i)
        case: return false
        }
        #partial switch math.classify(f) {
        case .Neg_Inf: append(&s.buf, "-Infinity"); return true
        case .Inf: append(&s.buf, "Infinity"); return true
        case .NaN: append(&s.buf, "NaN"); return true
        }

        buf: [64]byte
        str := strconv.write_float(buf[1:], f, 'g', 2*ti.size, 8*ti.size)
        if str[0] == '+' {
            str = str[1:]
        }
        append(&s.buf, str)

    case ^runtime.Type_Info_Complex:
        r, i: f64
        switch c in v {
        case complex32:  r, i = f64(real(c)), f64(imag(c))
        case complex64:  r, i = f64(real(c)), f64(imag(c))
        case complex128: r, i = f64(real(c)), f64(imag(c))
        case: return false
        }
        append(&s.buf, '[')
        marshal_value(s, any{&r, typeid_of(f64)}) or_return
        append(&s.buf, ", ")
        marshal_value(s, any{&i, typeid_of(f64)}) or_return
        append(&s.buf, ']')

    case ^runtime.Type_Info_Quaternion:
        qv: [4]f64
        switch q in v {
        case quaternion64:  qv = ([4]f64)(transmute([4]f16)q)
        case quaternion128: qv = ([4]f64)(transmute([4]f32)q)
        case quaternion256: qv = transmute([4]f64)q
        case: return false
        }

        append(&s.buf, '[')
        marshal_value(s, any{&qv.x, typeid_of(f64)}) or_return
        append(&s.buf, ", ")
        marshal_value(s, any{&qv.y, typeid_of(f64)}) or_return
        append(&s.buf, ", ")
        marshal_value(s, any{&qv.z, typeid_of(f64)}) or_return
        append(&s.buf, ", ")
        marshal_value(s, any{&qv.w, typeid_of(f64)}) or_return
        append(&s.buf, ']')

    case ^runtime.Type_Info_Boolean:
        val: bool
        switch b in v {
        case bool: val = bool(b)
        case b8:   val = bool(b)
        case b16:  val = bool(b)
        case b32:  val = bool(b)
        case b64:  val = bool(b)
        case: return false
        }
        append(&s.buf, "true" if val else "false")

    case ^runtime.Type_Info_Rune:
        append(&s.buf, '"')
        marshal_rune(s, v.(rune) or_return)
        append(&s.buf, '"')

    case ^runtime.Type_Info_Enum:
        en: string
        base := any{v.data, runtime.typeid_core(v.id)}
        ev := runtime.Type_Info_Enum_Value(cast_to_u64(base))
        for val, idx in info.values {
            if val == ev {
                en = info.names[idx]
                break
            }
        }
        if en == "" {
            return marshal_value(s, base)
        }
        marshal_string(s, en)

    case ^runtime.Type_Info_Bit_Set:
        return marshal_bitset(s, v, info)

    case ^runtime.Type_Info_String:
        switch str in v {
        case string:    marshal_string(s, str)
        case cstring:   marshal_string(s, string(str))
        case string16:  marshal_string(s, str)
        case cstring16: marshal_string(s, string16(str))
        case: return false
        }

    case ^runtime.Type_Info_Array:
        return marshal_array(s, v.data, info.count, info.elem)

    case ^runtime.Type_Info_Simd_Vector:
        return marshal_array(s, v.data, info.count, info.elem)

    case ^runtime.Type_Info_Dynamic_Array:
        arr := (^runtime.Raw_Dynamic_Array)(v.data)
        return marshal_array(s, arr.data, arr.len, info.elem)

    case ^runtime.Type_Info_Slice:
        arr := (^runtime.Raw_Slice)(v.data)
        return marshal_array(s, arr.data, arr.len, info.elem)

    case ^runtime.Type_Info_Fixed_Capacity_Dynamic_Array:
        len := (^int)(uintptr(v.data) + info.len_offset)^
        return marshal_array(s, v.data, len, info.elem)

    case ^runtime.Type_Info_Enumerated_Array:
        return marshal_enum_array(s, v, info)

    case ^runtime.Type_Info_Union:
        return marshal_union(s, v, info)

    case ^runtime.Type_Info_Struct:
        return marshal_struct(s, v, info)

    case ^runtime.Type_Info_Matrix:
        return marshal_matrix(s, v, info)

    case ^runtime.Type_Info_Bit_Field:
        return marshal_bit_field(s, v, info)

    case ^runtime.Type_Info_Map:
        return marshal_map(s, v, info)

    case ^runtime.Type_Info_Soa_Pointer:
        return marshal_soa_pointer(s, v, info)

    case ^runtime.Type_Info_Parameters, ^runtime.Type_Info_Type_Id, 
         ^runtime.Type_Info_Multi_Pointer, ^runtime.Type_Info_Procedure:
        return false

    case:
        return false
    }

    return true
}


marshal_array :: proc(s: ^Marshal_State, data: rawptr, length: int, elem: ^runtime.Type_Info) -> bool {
    is_obj := is_obj(elem)
    if is_obj { s.depth += 1 }
    append(&s.buf, '[')
    for i in 0..<length {
        if i != 0 { append(&s.buf, ", ") }
        if is_obj {
            append(&s.buf, "\n")
            marshal_indent(s)
        }
        elm := uintptr(data) + uintptr(i * elem.size)
        marshal_value(s, any{rawptr(elm), elem.id}) or_return
    }
    if is_obj {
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


marshal_key :: proc(s: ^Marshal_State, key: $T) where T == string || T == string16 {
    marshal_string(s, key)
    append(&s.buf, ": ")
}


marshal_string :: proc(s: ^Marshal_State, str: $T) where T == string || T == string16 {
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

marshal_bitset :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Bit_Set) -> bool {
    ti := type_info_of(v.id)

    do_byte_swap: bool
    bit_data: u128
    bit_size := i64(8*ti.size)

    if info.underlying != nil {
        #partial switch _ in runtime.type_info_base(info.underlying).variant {
        case ^runtime.Type_Info_Array:

            et := runtime.type_info_base(info.elem)
            e, is_enum := et.variant.(^runtime.Type_Info_Enum)

            bytes := ([^]u8)(v.data)
            first: bool = true

            append(&s.buf, '[')
            for bit_idx in 0..<bit_size {
                if (bytes[bit_idx/8] >> uint(bit_idx & 7)) & 1 == 0 {
                    continue
                }
                val := bit_idx + info.lower
                if !first {
                    append(&s.buf, ", ")
                }
                first = false

                if is_enum {
                    marshal_value(s, any{&val, et.id}) or_return
                } else {
                    marshal_value(s, val) or_return
                }
            }
            append(&s.buf, ']')

            return true
        }

        t := runtime.type_info_base(ti)
        #partial switch info in t.variant {
        case ^runtime.Type_Info_Integer:
            switch info.endianness {
            case .Platform: do_byte_swap = false
            case .Little:   do_byte_swap = ODIN_ENDIAN != .Little
            case .Big:      do_byte_swap = ODIN_ENDIAN != .Big
            case: return false
            }
        }
    }

    switch bit_size {
    case  0: bit_data = 0
    case  8:
        x := (^u8)(v.data)^
        bit_data = u128(x)
    case 16:
        x := (^u16)(v.data)^
        if do_byte_swap { x = intrinsics.byte_swap(x) }
        bit_data = u128(x)
    case 32:
        x := (^u32)(v.data)^
        if do_byte_swap { x = intrinsics.byte_swap(x) }
        bit_data = u128(x)
    case 64:
        x := (^u64)(v.data)^
        if do_byte_swap { x = intrinsics.byte_swap(x) }
        bit_data = u128(x)
    case 128:
        x := (^u128)(v.data)^
        if do_byte_swap { x = intrinsics.byte_swap(x) }
        bit_data = u128(x)
    case: return false
    }

    et := runtime.type_info_base(info.elem)
    e, is_enum := et.variant.(^runtime.Type_Info_Enum)
    first: bool = true

    append(&s.buf, '[')
    for val, bit_idx in info.lower..=info.upper {
        if (bit_data >> u64(bit_idx)) & 1 == 0 { 
            continue
        }
        if !first {
            append(&s.buf, ", ")
        }
        first = false

        val := val
        if is_enum {
            marshal_value(s, any{&val, et.id}) or_return
        } else {
            marshal_value(s, val) or_return
        }
    }
    append(&s.buf, ']')

    return true
}

marshal_enum_array :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Enumerated_Array) -> bool {
    idx_t := runtime.type_info_base(info.index)
    enum_t := idx_t.variant.(^runtime.Type_Info_Enum)

    append(&s.buf, "{\n")
    s.depth += 1
    for i in 0..<info.count {
        val := runtime.Type_Info_Enum_Value(i)
        idx: int; found: bool
        for e_val, e_idx in enum_t.values {
            if e_val == val {
                idx = e_idx
                found = true
                break
            }
        }
        if !found { continue }

        marshal_indent(s)
        marshal_key(s, enum_t.names[idx])
        data := uintptr(v.data) + uintptr(i*info.elem_size)
        marshal_value(s, any{rawptr(data), info.elem.id}) or_return

        if i != info.count-1 { append(&s.buf, ',') }
        append(&s.buf, '\n')
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')

    return true
}

marshal_union :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Union) -> bool {
    is_pointer :: proc(info: ^runtime.Type_Info) -> bool {
        if info == nil { return false }
        #partial switch v in runtime.type_info_base(info).variant {
        case ^runtime.Type_Info_Pointer,
                ^runtime.Type_Info_Multi_Pointer,
                ^runtime.Type_Info_Procedure:
            return true
        case ^runtime.Type_Info_String:
            return v.is_cstring
        }
        return false
    }
    if len(info.variants) == 0 || v.data == nil {
        append(&s.buf, "null")
        return true
    }

    tag := i64(v.data != nil)
    tag_ptr := uintptr(v.data) + info.tag_offset
    tag_any := any{rawptr(tag_ptr), info.tag_type.id}
    if !(len(info.variants) == 1 && is_pointer(info.variants[0])) {
        switch i in tag_any {
        case u8:  tag = i64(i)
        case i8:  tag = i64(i)
        case u16: tag = i64(i)
        case i16: tag = i64(i)
        case u32: tag = i64(i)
        case i32: tag = i64(i)
        case u64: tag = i64(i)
        case i64: tag = i64(i)
        case: return false
        }
    }

    if !info.no_nil {
        if tag == 0 {
            append(&s.buf, "null")
            return true
        }
        tag -= 1
    }
    id := info.variants[tag].id
    return marshal_value(s, any{v.data, id})
}

marshal_struct :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Struct) -> bool {
    ti := type_info_of(v.id)
    if .raw_union in info.flags {
        return false
    }
    append(&s.buf, "{\n")
    s.depth += 1
    assert(info.soa_kind != .Fixed_Capacity_Dynamic)

    if info.soa_kind == .Slice || info.soa_kind == .Dynamic {
        field_count := info.field_count
        n := int(info.soa_len)

        if info.soa_kind == .Slice {
            field_count = info.field_count-1 // len
            n = (^int)(uintptr(v.data) + info.offsets[field_count])^

        } else if info.soa_kind == .Dynamic {
            field_count = info.field_count-3 // len, cap, allocator
            n = (^int)(uintptr(v.data) + info.offsets[field_count])^
        }

        for field in 0..<field_count {
            name := info.names[field]

            ti := info.types[field]
            f_info := ti.variant.(^runtime.Type_Info_Multi_Pointer) or_return
            data := (^rawptr)(uintptr(v.data) + info.offsets[field])^

            marshal_indent(s)
            marshal_key(s, name)
            marshal_array(s, data, n, f_info.elem) or_return
            
            if field != field_count - 1 { append(&s.buf, ',') }
            append(&s.buf, '\n')
        }

    } else {
        for idx in 0..<info.field_count {
            name := info.names[idx]

            id := info.types[idx].id
            data := rawptr(uintptr(v.data) + info.offsets[idx])

            marshal_indent(s)
            marshal_key(s, name)
            marshal_value(s, any{data, id}) or_return
            
            if idx != info.field_count - 1 { append(&s.buf, ',') }
            append(&s.buf, '\n')
        }
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')

    return true
}

marshal_matrix :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Matrix) -> bool {
    append(&s.buf, "[\n")
    s.depth += 1

    for row in 0..<info.row_count {
        marshal_indent(s)
        append(&s.buf, '[')
        for col in 0..< info.column_count {
            if col != 0 { append(&s.buf, ", ") }
            
            offset: int
            switch info.layout {
            case .Column_Major: offset = (row + col*info.elem_stride)*info.elem_size
            case .Row_Major:    offset = (col + row*info.elem_stride)*info.elem_size
            case: return false
            }
            data := uintptr(v.data) + uintptr(offset)
            marshal_value(s, any{rawptr(data), info.elem.id}) or_return
        }
        append(&s.buf, ']')
        if row != info.row_count-1 { append(&s.buf, ',') }
        append(&s.buf, '\n')
    }
    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, ']')
    return true
}

marshal_bit_field :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Bit_Field) -> bool {
    append(&s.buf, "{\n")
    s.depth += 1
    for idx in 0..<info.field_count {
        marshal_indent(s)
        marshal_key(s, info.names[idx])
        bit_offset := info.bit_offsets[idx]
        bit_size := info.bit_sizes[idx]

        value: u64
        ptr := ([^]byte)(v.data)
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

        c_info := runtime.type_info_core(type)
        if c_info != nil {
            #partial switch i in runtime.type_info_base(c_info).variant {
            case ^runtime.Type_Info_Integer: 
                if i.signed {
                    // Sign extention
                    m := u64(1 << (bit_size - 1))
                    value = (value ~ m) - m
                }
            }
        }

        marshal_value(s, any{&value, type.id})
        if idx != info.field_count-1 { append(&s.buf, ",") }
        append(&s.buf, '\n')
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')
    return true
}

marshal_map :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Map) -> bool {
    m := (^runtime.Raw_Map)(v.data)

    append(&s.buf, "{\n")
    s.depth += 1
    if m != nil {
        if info.map_info == nil {
            return false
        }
        map_cap := uintptr(runtime.map_cap(m^))
        ks, vs, hs, _, _ := runtime.map_kvh_data_dynamic(m^, info.map_info)

        i: int
        for bucket_index in 0..<map_cap {
            runtime.map_hash_is_valid(hs[bucket_index]) or_continue
            key   := rawptr(runtime.map_cell_index_dynamic(ks, info.map_info.ks, bucket_index))
            value := rawptr(runtime.map_cell_index_dynamic(vs, info.map_info.vs, bucket_index))

            // check for string type
            kv  := any{key, info.key.id}
            kti := runtime.type_info_base(type_info_of(kv.id))
            ka  := any{kv.data, kti.id}

            if i != 0 { marshal_indent(s) }

            #partial switch info in kti.variant {
            case ^runtime.Type_Info_String:
                switch str in ka {
                case string:    marshal_key(s, str)
                case cstring:   marshal_key(s, string(str))
                case string16:  marshal_key(s, str)
                case cstring16: marshal_key(s, string16(str))
                case: return false
                }

            case ^runtime.Type_Info_Integer:
                buf: [40]byte
                name: string
                if kti.size <= 64 {
                    u := cast_to_u64(ka)
                    name = strconv.write_bits(buf[:], u, 10, info.signed, 8*kti.size, "0123456789", nil)
                } else {
                    u := cast_to_u128(ka)
                    name = strconv.write_bits_128(buf[:], u, 10, info.signed, 8*kti.size, "0123456789", nil)
                }
                marshal_key(s, name)

            case: return false
            }
            
            marshal_value(s, any{value, info.value.id}) or_return
            i += 1
        }
    }

    s.depth -= 1
    marshal_indent(s)
    append(&s.buf, '}')
    return true
}

marshal_soa_pointer :: proc(s: ^Marshal_State, v: any, info: ^runtime.Type_Info_Soa_Pointer) -> bool {
    soa_ti := info.elem.variant.(^runtime.Type_Info_Struct) or_return
    raw := (^runtime.Raw_Soa_Pointer)(v.data)

    field_count := int(soa_ti.field_count)
    soa_len := int(soa_ti.soa_len)
    soa_cap := int(soa_ti.soa_len)
    
    switch soa_ti.soa_kind {
    case .None: unreachable()
    case .Fixed:
        if soa_len < 0 { return false }
    
    case .Fixed_Capacity_Dynamic:
        if soa_len < 0 { return false }
        field_count -= 1
        offset := soa_ti.offsets[field_count]
        soa_len = (^int)(([^]byte)(raw.data)[offset:])^

    case .Slice:
        field_count -= 1
        offset := soa_ti.offsets[field_count]
        soa_len = (^int)(([^]byte)(raw.data)[offset:])^
        soa_cap = soa_len

    case .Dynamic:
        field_count -= 3
        offset := soa_ti.offsets[field_count]
        footer := (^runtime.Raw_SOA_Footer_Dynamic_Array)(([^]byte)(raw.data)[offset:])
        soa_len = footer.len
        soa_cap = footer.cap
    }

    if raw.index >= soa_len || raw.index >= soa_cap {
        return false
    }

    switch soa_ti.soa_kind {
    case .None: unreachable()

    case .Fixed, .Fixed_Capacity_Dynamic:
        base_ptr := ([^]byte)(raw.data)
        #partial switch soa_base in soa_ti.soa_base_type.variant {
        case ^runtime.Type_Info_Array:
            is_obj := is_obj(soa_base.elem)
            if is_obj { s.depth += 1 }
            append(&s.buf, '[')
            for f, i in 0..<field_count {
                offset := soa_ti.offsets[f]
                ptr := base_ptr[offset:]
                type := soa_ti.types[f].variant.(^runtime.Type_Info_Array) or_return
                val := any{ptr[raw.index * type.elem.size:], type.elem.id}
                if i != 0 { append(&s.buf, ", ") }
                if is_obj {
                    append(&s.buf, "\n")
                    marshal_indent(s)
                }
                marshal_value(s, val) or_return
            }
            if is_obj {
                s.depth -= 1
                append(&s.buf, "\n")
                marshal_indent(s)
            }
            append(&s.buf, ']')

        case ^runtime.Type_Info_Struct:
            append(&s.buf, "{\n")
            s.depth += 1
            for f, i in 0..<field_count {
                offset := soa_ti.offsets[f]
                ptr := base_ptr[offset:]
                type := soa_ti.types[f].variant.(^runtime.Type_Info_Array) or_return
                val := any{ptr[raw.index * type.elem.size:], type.elem.id}
                name := soa_ti.names[f]

                marshal_indent(s)
                marshal_key(s, name)
                marshal_value(s, val) or_return
                if f != field_count - 1 { append(&s.buf, ',') }
                append(&s.buf, '\n')
            }
            s.depth -= 1
            marshal_indent(s)
            append(&s.buf, '}')

        case:
            return false
        }

    case .Slice, .Dynamic:
        base_ptr := ([^][^]byte)(raw.data)
        #partial switch soa_base in soa_ti.soa_base_type.variant {
        case ^runtime.Type_Info_Array:
            is_obj := is_obj(soa_base.elem)
            if is_obj { s.depth += 1 }
            append(&s.buf, '[')

            for f, i in 0..<field_count {
                ptr := base_ptr[f]
                type := soa_ti.types[f].variant.(^runtime.Type_Info_Multi_Pointer) or_return
                val := any{ptr[raw.index * type.elem.size:], type.elem.id}
                if i != 0 { append(&s.buf, ", ") }
                if is_obj {
                    append(&s.buf, "\n")
                    marshal_indent(s)
                }
                marshal_value(s, val) or_return
            }
            if is_obj {
                s.depth -= 1
                append(&s.buf, "\n")
                marshal_indent(s)
            }
            append(&s.buf, ']')

        case ^runtime.Type_Info_Struct:
            append(&s.buf, "{\n")
            s.depth += 1
            for f in 0..<field_count {
                ptr := base_ptr[f]
                type := soa_ti.types[f].variant.(^runtime.Type_Info_Multi_Pointer) or_return
                val := any{ptr[raw.index * type.elem.size:], type.elem.id}
                name := soa_ti.names[f]

                marshal_indent(s)
                marshal_key(s, name)
                marshal_value(s, val) or_return
                if f != field_count - 1 { append(&s.buf, ',') }
                append(&s.buf, '\n')
            }
            s.depth -= 1
            marshal_indent(s)
            append(&s.buf, '}')

        case:
            return false 
        }
    }
    return true
}



cast_to_u64 :: proc(int_value: any) -> u64 {
    u: u64 = 0
    switch i in int_value {
	case i8:      u = u64(i)
	case i16:     u = u64(i)
	case i32:     u = u64(i)
	case i64:     u = u64(i)
	case int:     u = u64(i)

	case u8:      u = u64(i)
	case u16:     u = u64(i)
	case u32:     u = u64(i)
	case u64:     u = u64(i)
	case uint:    u = u64(i)
	case uintptr: u = u64(i)

	case i16le:  u = u64(i)
	case i32le:  u = u64(i)
	case i64le:  u = u64(i)
	case u16le:  u = u64(i)
	case u32le:  u = u64(i)
	case u64le:  u = u64(i)

	case i16be:  u = u64(i)
	case i32be:  u = u64(i)
	case i64be:  u = u64(i)
	case u16be:  u = u64(i)
	case u32be:  u = u64(i)
	case u64be:  u = u64(i)
	}
    return u
}


cast_to_u128 :: proc(int_value: any) -> u128 {
	u: u128 = 0
    switch i in int_value {
    case i128:   u = u128(i)
    case u128:   u = u128(i)
    case i128le: u = u128(i)
    case u128le: u = u128(i)
    case i128be: u = u128(i)
    case u128be: u = u128(i)
    case:        u = u128(cast_to_u64(int_value))
	}

	return u
}



is_obj :: proc(info: ^runtime.Type_Info) -> bool {
    info := runtime.type_info_base(info)
    #partial switch _ in info.variant {
    case ^runtime.Type_Info_Struct,
         ^runtime.Type_Info_Map, 
         ^runtime.Type_Info_Bit_Field, 
         ^runtime.Type_Info_Enumerated_Array:
        return true
    }
    return false
}
