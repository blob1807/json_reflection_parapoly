package json_reflection

import "base:runtime"
import "base:intrinsics"
import "core:strings"
import "core:strconv"
import "core:reflect"
import "core:slice"
import "core:encoding/json"
import "core:unicode/utf8"

import "core:fmt"


// Type-ID, Type-Info, Pointers, Mulit-pointers, SOA Pointers, Procedure Pointers, & any aren't handled.
// Doesn't use any struct tags.
unmarshal :: proc(a: ^$T, data: string, alloc := context.allocator) -> bool {
    return unmarshal_any(a, data, alloc)
}


unmarshal_any :: proc(a: any, data: string, alloc := context.allocator) -> bool {
    if a == nil { return false }

    ti := runtime.type_info_base(type_info_of(a.id))
    ptr := ti.variant.(^runtime.Type_Info_Pointer) or_return
    dst := any{(^rawptr)(a.data)^, ptr.elem.id}

    val, err := json.parse(data, .JSON5, true, alloc)
    if err != nil { return false }

    return unmarshal_value(dst, val, alloc)
}


unmarshal_value :: proc(val: any, j_val: json.Value, alloc: runtime.Allocator) -> bool {
    switch &dst in val {
    case json.Value:
        dst = j_val
        return true
    }

    ti := runtime.type_info_base(type_info_of(val.id))
    v := any{val.data, ti.id}

    _, is_null := j_val.(json.Null)
    if u, ok := ti.variant.(^runtime.Type_Info_Union); ok && !is_null {
        if len(u.variants) == 1 {
            var := u.variants[0]
            v := any{v.data, var.id}
            ti := runtime.type_info_base(var)

            unmarshal_value(v, j_val, alloc) or_return
            tag := any{rawptr(uintptr(v.data) + u.tag_offset), u.tag_type.id}
            return unmarshal_int(tag, 1)
        }

        for var, n in u.variants {
            var_any := any{v.data, var.id}
            unmarshal_value(var_any, j_val, alloc) or_continue
            tag := any{rawptr(uintptr(v.data) + u.tag_offset), u.tag_type.id}
            raw_tag := n if u.no_nil else n + 1
            return unmarshal_int(tag, raw_tag)
        }
    }


    switch j_v in j_val {
    case json.Null: return true
    case json.Integer:
        if unmarshal_int(v, j_v) {
            return true
        }
        return unmarshal_float(v, j_v)

    case json.Float:
        if unmarshal_float(v, j_v) {
            return true
        }
        return unmarshal_int(v, j_v)

    case json.Boolean:
        switch &dst in v {
        case bool: dst = j_v
        case b8:   dst = b8(j_v)
        case b16:  dst = b16(j_v)
        case b32:  dst = b32(j_v)
        case b64:  dst = b64(j_v)
        case: return false
        }
        return true

    case json.String: return unmarshal_string(v, j_v, alloc)
    case json.Array:  return unmarshal_array(v, j_v, alloc)
    case json.Object: return unmarshal_obj(v, j_v, alloc)
    }

    return false
}


unmarshal_int :: proc(dst: any, val: $T) -> bool {
    ti := runtime.type_info_core(type_info_of(dst.id))
    v := any{dst.data, ti.id}
    switch &n in v {
	case i8:       n = i8(val) 
	case i16:      n = i16(val) 
	case i32:      n = i32(val) 
	case i64:      n = i64(val) 
	case int:      n = int(val) 
    case i128:     n = i128(val) 
	case u8:       n = u8(val) 
	case u16:      n = u16(val) 
	case u32:      n = u32(val) 
	case u64:      n = u64(val) 
	case uint:     n = uint(val) 
	case uintptr:  n = uintptr(val) 
    case u128:     n = u128(val) 
	case i16le:    n = i16le(val) 
	case i32le:    n = i32le(val) 
	case i64le:    n = i64le(val) 
    case i128le:   n = i128le(val) 
	case u16le:    n = u16le(val) 
	case u32le:    n = u32le(val) 
	case u64le:    n = u64le(val) 
    case u128le:   n = u128le(val) 
	case i16be:    n = i16be(val) 
	case i32be:    n = i32be(val) 
	case i64be:    n = i64be(val) 
    case i128be:   n = i128be(val) 
	case u16be:    n = u16be(val) 
	case u32be:    n = u32be(val) 
    case u64be:    n = u64be(val) 
    case u128be:   n = u128be(val) 
    case:
        set := ti.variant.(^runtime.Type_Info_Bit_Set) or_return
        do_byte_swap: bool
        if set.underlying != nil {
            #partial switch info in set.underlying.variant {
            case ^runtime.Type_Info_Integer:
                switch info.endianness {
                case .Platform: do_byte_swap = false
                case .Little:   do_byte_swap = ODIN_ENDIAN != .Little
                case .Big:      do_byte_swap = ODIN_ENDIAN != .Big
                }
            }
        }

        switch ti.size * 8 {
        case 0: // no-op
        case 8:
            x := (^u8)(v.data)
            x^ = u8(val)
        case 16:
            x := (^u16)(v.data)
            x^ = do_byte_swap ? intrinsics.byte_swap(u16(val)) : u16(val)
        case 32:
            x := (^u32)(v.data)
            x^ = do_byte_swap ? intrinsics.byte_swap(u32(val)) : u32(val)
        case 64:
            x := (^u64)(v.data)
            x^ = do_byte_swap ? intrinsics.byte_swap(u64(val)) : u64(val)
        case 128:
            x := (^u128)(v.data)
            x^ = do_byte_swap ? intrinsics.byte_swap(u128(val)) : u128(val)
        case:
            return false
        }
	}

    return true
}

unmarshal_float :: proc(val: any, f: $T) -> bool {
    ti := runtime.type_info_core(type_info_of(val.id))
    v := any{val.data, ti.id}
    switch &dst in v {
    case f16:     dst = f16  (f)
    case f16le:   dst = f16le(f)
    case f16be:   dst = f16be(f)
    case f32:     dst = f32  (f)
    case f32le:   dst = f32le(f)
    case f32be:   dst = f32be(f)
    case f64:     dst = f64  (f)
    case f64le:   dst = f64le(f)
    case f64be:   dst = f64be(f)

    case complex32:  dst = complex(f16(f), 0)
    case complex64:  dst = complex(f32(f), 0)
    case complex128: dst = complex(f64(f), 0)

    case quaternion64:  dst = quaternion(w=f16(f), x=0, y=0, z=0)
    case quaternion128: dst = quaternion(w=f32(f), x=0, y=0, z=0)
    case quaternion256: dst = quaternion(w=f64(f), x=0, y=0, z=0)

    case: return false
    }
    return true
}


unmarshal_string :: proc(val: any, str: string, alloc: runtime.Allocator) -> bool {
    ti := runtime.type_info_base(type_info_of(val.id))
    val := any{val.data, ti.id}

    #partial switch var in ti.variant {
    case ^runtime.Type_Info_Rune:
        r, n := utf8.decode_rune(str)
        if n != len(str) { return false }
        dst := (&val.(rune)) or_return
        dst^ = r

    case ^runtime.Type_Info_String:
        err: runtime.Allocator_Error
        switch &dst in val {
        case string: 
            dst = str
            return true
            
        case cstring:
            dst, err = strings.clone_to_cstring(str, alloc)
            return err == nil
            
        case string16:
            data, err := clone_to_utf16(str, alloc)
            dst = string16(data)
            return err == nil

        case cstring16:
            data, err := clone_to_utf16(str, alloc)
            dst = (cstring16)(raw_data(data))
            return err == nil

        case: return false
        }
        return true

    case ^runtime.Type_Info_Enum:
        for name, n in var.names {
            if strings.equal_fold(str, name) {
                return unmarshal_int(val, var.values[n])
            }
        }
        return false

    case ^runtime.Type_Info_Integer:
        if ti.size <= 64 {
            n := strconv.parse_i64(str) or_return
            return unmarshal_int(val, n)
        }
        n := strconv.parse_i128(str) or_return
        return unmarshal_int(val, n)

    case ^runtime.Type_Info_Float:
        f := strconv.parse_f64(str) or_return
        return unmarshal_float(val, f)
    
    case ^runtime.Type_Info_Complex:
        com := strconv.parse_complex128(str) or_return
        switch &dst in val {
        case complex128: dst = com
        case complex64:  dst = complex64(com)
        case complex32:  dst = complex32(com)
        case: return false
        }
        return true

    case ^runtime.Type_Info_Quaternion:
        quart := strconv.parse_quaternion256(str) or_return
        switch &dst in val {
        case quaternion256: dst = quart
        case quaternion128: dst = quaternion128(quart)
        case quaternion64:  dst = quaternion64(quart)
        case: return false
        }
        return true
    }

    return false
}


unmarshal_array :: proc(val: any, arr: json.Array, alloc: runtime.Allocator) -> bool {
    ti := runtime.type_info_base(type_info_of(val.id))
    val := any{val.data, ti.id}

    #partial switch info in ti.variant {
    case ^runtime.Type_Info_Array:
        if info.count < len(arr) { return false }
        buf := ([^]byte)(val.data)[:info.count * info.elem_size]
        return unmarshal_array_data(buf, info.elem, arr, alloc)

    case ^runtime.Type_Info_Simd_Vector:
        if info.count < len(arr) { return false }
        buf := ([^]byte)(val.data)[:info.count * info.elem_size]
        return unmarshal_array_data(buf, info.elem, arr, alloc)

    case ^runtime.Type_Info_Fixed_Capacity_Dynamic_Array:
        if info.capacity < len(arr) { return false }
        buf := ([^]byte)(val.data)[:info.capacity * info.elem_size]
        unmarshal_array_data(buf, info.elem, arr, alloc) or_return
        ptr := ([^]u8)(val.data)[info.len_offset:]
        (^int)(ptr)^ = len(arr)
        return true

    case ^runtime.Type_Info_Complex:
        if 2 < len(arr) { return false }
        buf: []byte
        ptr := ([^]byte)(val.data)
        switch _ in val {
        case complex128: buf = ptr[:size_of(complex128)]; ti = type_info_of(complex128)
        case complex64:  buf = ptr[:size_of(complex64)];  ti = type_info_of(complex64)
        case complex32:  buf = ptr[:size_of(complex32)];  ti = type_info_of(complex32)
        case: return false
        }
        return unmarshal_array_data(buf, ti, arr, alloc)

    case ^runtime.Type_Info_Quaternion:
        if 4 < len(arr) { return false }
        buf: []byte
        ptr := ([^]byte)(val.data)
        switch &dst in val {
        case quaternion256: buf = ptr[:size_of(quaternion256)]; ti = type_info_of(quaternion256)
        case quaternion128: buf = ptr[:size_of(quaternion128)]; ti = type_info_of(quaternion128)
        case quaternion64:  buf = ptr[:size_of(quaternion64)];  ti = type_info_of(quaternion64)
        case: return false
        }
        return unmarshal_array_data(buf, ti, arr, alloc)

    case ^runtime.Type_Info_Matrix:
        if info.row_count < len(arr) { return false }
        ptr := ([^]byte)(val.data)

        for row, row_n in arr {
            col_arr := row.(json.Array) or_return
            for elm, col_n in col_arr {
                offset: int
                switch info.layout {
                case .Column_Major: offset = (row_n + col_n*info.elem_stride)*info.elem_size
                case .Row_Major:    offset = (col_n + row_n*info.elem_stride)*info.elem_size
                case: return false
                }
                v := any{rawptr(uintptr(val.data) + uintptr(offset)), info.elem.id} 
                unmarshal_value(v, elm, alloc) or_return
            } 
        }

    case ^runtime.Type_Info_Slice:
        buf, err := make_aligned([]byte, len(arr) * info.elem_size, info.elem.align, alloc)
        if err != nil { return false }
        ok := unmarshal_array_data(buf, info.elem, arr, alloc)
        if !ok {
            delete(buf, alloc)
            return false
        }
        (^runtime.Raw_Slice)(val.data)^ = {
            data = raw_data(buf), len = len(arr),
        }

    case ^runtime.Type_Info_Dynamic_Array:
        buf, err := make_aligned([]byte, len(arr) * info.elem_size, info.elem.align, alloc)
        if err != nil { return false }
        ok := unmarshal_array_data(buf, info.elem, arr, alloc)
        if !ok {
            delete(buf, alloc)
            return false
        }
        (^runtime.Raw_Dynamic_Array)(val.data)^ = {
            data = raw_data(buf), 
            len = len(arr), cap = len(arr),
            allocator = alloc
        }
    
    case ^runtime.Type_Info_Bit_Set:
        range := int(info.upper - info.lower + 1)
        if range < len(arr) { return false }

        bit_size := 8 * ti.size
        et := runtime.type_info_base(info.elem)
        e, is_enum := et.variant.(^runtime.Type_Info_Enum)
        bytes := ([^]byte)(val.data)

        loop: for elm, pos in arr {
            bit_idx: i64 = 0
            check: #partial switch j_val in elm {
            case json.String:
                if !is_enum { return false }
                for name, n_pos in e.names {
                    if strings.equal_fold(j_val, name) {
                        bit_idx = i64(e.values[n_pos])
                        break check
                    }
                }
                return false

            case json.Integer: bit_idx = j_val
            case: return false
            }

            bit_idx -= info.lower
            if bit_idx < 0 { return false }
            bytes[bit_idx / 8] |= 1 << uint(bit_idx & 7)
        }

    case:
        return false
    }

    return true
}

unmarshal_array_data :: proc(data: []byte, elem: ^runtime.Type_Info, arr: json.Array, alloc: runtime.Allocator) -> bool {
    for val, n in arr {
        if elem.size * n > len(data) {
            return false
        }
        v := any{&data[elem.size * n], elem.id}
        unmarshal_value(v, val, alloc) or_return
    }
    return true
}


unmarshal_obj :: proc(v: any, obj: json.Object, alloc: runtime.Allocator) -> (ok: bool) {
    ti := runtime.type_info_base(type_info_of(v.id))
    v := any{v.data, ti.id}

    #partial switch info in ti.variant {
    case ^runtime.Type_Info_Enumerated_Array:
        e_ti := runtime.type_info_base(info.index)
        e := e_ti.variant.(^runtime.Type_Info_Enum) or_return
        for name, pos in e.names {
            val := obj[name] or_return

            idx := int(e.values[pos] - info.min_value)
            if idx < 0 || idx >= info.count {
                return false
            }

            data := uintptr(v.data) + uintptr(idx * info.elem_size)
            unmarshal_value(any{rawptr(data), info.elem.id}, val, alloc) or_return
        }
    
    case ^runtime.Type_Info_Bit_Field:
        return unmarshal_bit_field(v, obj, info, alloc)

    case ^runtime.Type_Info_Struct:
        return unmarshal_struct(v, obj, info, alloc)

    case ^runtime.Type_Info_Map:
        return unmarshal_map(v, obj, info, alloc)
    }
    
    return true
}


unmarshal_bit_field :: proc(v: any, obj: json.Object, info: ^runtime.Type_Info_Bit_Field, alloc: runtime.Allocator) -> (ok: bool) {
    for name, idx in info.names[:info.field_count] {
        val := obj[name] or_return
        bit_offset := info.bit_offsets[idx]
        bit_size := info.bit_sizes[idx]
        type := runtime.type_info_base(info.types[idx])

        value: u64
        check: #partial switch v in val {
        case json.Integer: 
            #partial switch _ in type.variant {
            case ^runtime.Type_Info_Rune, ^runtime.Type_Info_Integer:
            case ^runtime.Type_Info_Enum, ^runtime.Type_Info_Boolean:
            case: return false
            }
            value = u64(v)

        case json.Boolean:
            #partial switch _ in type.variant {
            case ^runtime.Type_Info_Integer, ^runtime.Type_Info_Boolean:
            case: return false
            }
            value = u64(v)

        case json.String:
            #partial switch var in type.variant {
            case ^runtime.Type_Info_Enum:
                for name, n in var.names {
                    if strings.equal_fold(v, name) {
                        value = u64(var.values[n])
                        break check
                    }
                }
                return false

            case ^runtime.Type_Info_Rune:
                r, n := utf8.decode_rune(v)
                if n != len(v) { return false }
                value = u64(r)
            }
        } 

        if is_endian_big(type) {
            value >>= u64(8*type.size) - u64(bit_size)
            panic("TODO: Support big endian bit fields")
        }

        ptr := ([^]byte)(v.data)
        for i in 0..<bit_size {
            j := i + bit_offset
            k := j & 7
            ptr[j / 8] |= u8((value >> i & 1) << k)
        }
    }

    return true
}


unmarshal_struct :: proc(v: any, obj: json.Object, info: ^runtime.Type_Info_Struct, alloc: runtime.Allocator) -> (ok: bool) {
    if info.soa_kind == .Slice || info.soa_kind == .Dynamic {
        size: int
        for _, val in obj {
            arr := val.(json.Array)
            size = max(size, len(arr))
        }

        field_count := info.field_count
        switch info.soa_kind {
        case .Slice, .Fixed_Capacity_Dynamic:
            field_count = info.field_count-1 // len
        case .Dynamic:
            field_count = info.field_count-3 // len, cap, allocator
        case .None, .Fixed:
        }
        assert(info.soa_kind != .Fixed_Capacity_Dynamic)

        for name, idx in info.names[:field_count] {
            val := obj[name] or_continue
            p_ti := info.types[idx].variant.(^runtime.Type_Info_Multi_Pointer) or_return
            f_ti := p_ti.elem

            data, err := make_aligned([]u8, size * f_ti.size, f_ti.align, alloc)
            if err != nil { return false }
            defer if !ok { delete(data, alloc) }

            unmarshal_array_data(data, f_ti, val.(json.Array), alloc) or_return

            field := (^rawptr)(uintptr(v.data) + info.offsets[idx])
            field^ = raw_data(data)
        } 

        field := uintptr(v.data) + info.offsets[field_count]
        if info.soa_kind == .Slice {
            footer := (^runtime.Raw_SOA_Footer_Slice)(field)
            footer.len = size

        } else if info.soa_kind == .Dynamic {
            footer := (^runtime.Raw_SOA_Footer_Dynamic_Array)(field)
            footer^ = {
                len = size, cap = size,
                allocator = alloc
            }
        } 

    } else {
        for name, idx in info.names[:info.field_count] {
            val := obj[name] or_continue
            data := rawptr(uintptr(v.data) + info.offsets[idx])
            unmarshal_value(any{data, info.types[idx].id}, val, alloc) or_return
        } 
    }
    return true
}

unmarshal_map :: proc(v: any, obj: json.Object, info: ^runtime.Type_Info_Map, alloc: runtime.Allocator) -> (ok: bool) { 
    k_ti := runtime.type_info_base(info.key)
    #partial switch _ in k_ti.variant {
    case ^runtime.Type_Info_Integer, ^runtime.Type_Info_String:
    case: return false
    }

    raw_map := (^runtime.Raw_Map)(v.data)
    if raw_map.allocator.procedure == nil {
        raw_map.allocator = alloc
    }

    backing: [256]u8 = ---
    elem_buf: []byte

    elem_on_heap := info.value.size > size_of(backing) || info.value.align > align_of(u64)
    if elem_on_heap {
        err: runtime.Allocator_Error
        elem_buf, err = make_aligned([]byte, info.value.size, info.value.align, alloc)
        if err != nil { return }

    } else {
        elem_buf = backing[:info.value.size]
    }

    defer if elem_on_heap {
        delete(elem_buf, alloc)
    }

    for k, v in obj {
        slice.zero(elem_buf)
        unmarshal_value(any{raw_data(elem_buf), info.value.id}, v, alloc) or_return

        key := k
        key_ptr: rawptr
        key_16: []u16; key_i64: i64; key_i128: i128

        #partial switch tk in k_ti.variant {
        case ^runtime.Type_Info_Integer:
            if k_ti.size <= 64 {
                key_i64 = strconv.parse_i64(k) or_return
                key_ptr = &key_i64
            } else {
                key_i128 = strconv.parse_i128(k) or_return
                key_ptr = &key_i128
            }

        case ^runtime.Type_Info_String:
            switch tk.encoding {
            case .UTF_8: key_ptr = &key
            case .UTF_16:
                err: runtime.Allocator_Error
                key_16, err = clone_to_utf16(key, alloc)
                if err != nil { return false }
                key_ptr = & key_16
            }

        case: return false
        }
        defer if !ok && key_16 != nil { delete(key_16, alloc) }

        v_ptr, err := runtime.__dynamic_map_set_without_hash(raw_map, info.map_info, key_ptr, raw_data(elem_buf))
        if v_ptr == nil || err != nil {
            return false
        }
    }
    return true
}
