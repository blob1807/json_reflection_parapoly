package json_parapoly

import "base:runtime"
import ir "base:intrinsics"

import "core:slice"
import "core:strings"
import "core:strconv"
import "core:encoding/json"
import "core:unicode/utf8"

import "core:fmt"



// Type-ID, Type-Info, Pointers, Mulit-pointers, Procedure Pointers, & any aren't handled
unmarshal :: proc(a: ^$T, data: string, alloc := context.allocator) -> bool {
    if a == nil { return false }

    val, err := json.parse(data, .JSON5, true, alloc)
    if err != nil { return false }

    return unmarshal_value(a, val, alloc)
}


unmarshal_value :: proc(val: ^$T, j_val: json.Value, alloc: runtime.Allocator) -> bool {
    when T == json.Value {
        val^ = j_val
        return true
        
    } else when ir.type_is_union(T) {
        return unmarshal_union(val, j_val, alloc)

    } else {
        BT :: ir.type_base_type(T)
        val := (^BT)(val)

        switch j_v in j_val {
        case json.Null: return true
        case json.Integer:
            when ir.type_is_integer(ir.type_core_type(T)) {
                return unmarshal_int(val, j_v)
            } else when ir.type_is_float(T) || ir.type_is_complex(T) || ir.type_is_quaternion(T) {
                return unmarshal_float(val, j_v)
            }

        case json.Float:
            when ir.type_is_integer(ir.type_core_type(T)) {
                return unmarshal_int(val, j_v)
            } else when ir.type_is_float(T) || ir.type_is_complex(T) || ir.type_is_quaternion(T) {
                return unmarshal_float(val, j_v)
            }

        case json.Boolean:
            when ir.type_is_boolean(T) {
                val^ = T(j_v)
                return true
            }
        case json.String:
            return unmarshal_string(val, j_v, alloc)
        case json.Array:
            return unmarshal_array(val, j_v, alloc)
        case json.Object:
            return unmarshal_obj(val, j_v, alloc)
        }
    }

    return false
}


unmarshal_int :: proc(dst: ^$T, val: $I) -> bool 
    where ir.type_is_integer(ir.type_core_type(T)) || ir.type_is_bit_set(T)
{
    when ir.type_is_integer(ir.type_core_type(T)) {
        dst^ = T(val)
        return true
    
    } else when ir.type_is_bit_set(T) {
        UT :: ir.type_bit_set_underlying_type(T)
        when ir.type_is_endian_big(UT) {
            DO_BYTE_SWAP :: ODIN_ENDIAN != .Big
        } else when ir.type_is_endian_little(UT) {
            DO_BYTE_SWAP :: ODIN_ENDIAN != .Little
        } else {
            DO_BYTE_SWAP :: false
        }

        UT_SIZE :: size_of(T) * 8
        dst := (^UT)(dst)

             when UT_SIZE == 0 { /* no-op */ }
        else when UT_SIZE == 8 { dst^ = UT(val) }
        else when UT_SIZE <= 128 {
            dst^ = ir.byte_swap(UT(val)) when DO_BYTE_SWAP else UT(val)
        } else {
            #panic("Invalid bitset size.")
        }
        return true
	}

    return false
}

unmarshal_float :: proc(val: ^$T, f: $I) -> bool 
    where ir.type_is_float(T) || ir.type_is_complex(T) || ir.type_is_quaternion(T)
{
    when ir.type_is_float(T) {
        val^ = T(f)
    } else when ir.type_is_complex(T) {
        val^ = complex((ir.type_elem_type(T))(f), 0)
    } else when ir.type_is_quaternion(T) {
        ET :: ir.type_elem_type(T)
        val^ = quaternion(w=ET(f), x=0, y=0, z=0)
    } else {
        return false
    }
    return true
}


unmarshal_string :: proc(val: ^$T, str: string, alloc: runtime.Allocator) -> bool {
    BT :: ir.type_base_type(T)
    dst := (^BT)(val)

    when ir.type_is_rune(T) {
        r, n := utf8.decode_rune(str)
        if n != len(str) { return false }
        dst^ = r
        return true

    } else when ir.type_is_string(T) {

        when BT == string {
            dst^ = str
            return true
            
        } else when BT == cstring {
            err: runtime.Allocator_Error
            dst^, err = strings.clone_to_cstring(str, alloc)
            return err == nil
            
        } else when BT == string16 {
            data, err := clone_to_utf16(str, alloc)
            dst^ = string16(data)
            return err == nil

        } else when BT == cstring16 {
            data, err := clone_to_utf16(str, alloc)
            dst^ = (cstring16)(raw_data(data))
            return err == nil

        } else { 
            return false
        }

    } else when ir.type_is_enum(T) {
        info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Enum)
        for name, n in info.names {
            if strings.equal_fold(str, name) {
                return unmarshal_int(dst, info.values[n])
            }
        }
        return false

    } else when ir.type_is_integer(T) {
        when size_of(T) <= 64 {
            n := strconv.parse_i64(str) or_return
            return unmarshal_int(dst, n)
        } else {
            n := strconv.parse_i128(str) or_return
            return unmarshal_int(dst, n)
        }

    } else when ir.type_is_float(T) {
        f := strconv.parse_f64(str) or_return
        return unmarshal_float(dst, f)
    
     } else when ir.type_is_complex(T){
        com := strconv.parse_complex128(str) or_return
        val^ = T(com)
        return true

     } else when ir.type_is_quaternion(T) {
        quart := strconv.parse_quaternion256(str) or_return
        val^ = T(quart)
        return true
    }

    return false
}


unmarshal_array :: proc(val: ^$T, arr: json.Array, alloc: runtime.Allocator) -> bool {
    BT :: ir.type_base_type(T)

    when ir.type_is_array(T) {
        if len(T) < len(arr) { return false }
        return unmarshal_array_data(val[:], arr, alloc)

    } else when ir.type_is_simd_vector(T) {
        if len(T) < len(arr) { return false }
        buf := transmute([len(T)]ir.type_elem_type(T))val^
        unmarshal_array_data(arr, buf[:], alloc) or_return
        val^ = transmute(T)buf
        return true

    } else when ir.type_is_fixed_capacity_dynamic_array(T) {
        if cap(T) < len(arr) { return false }
        buf := (^runtime.Raw_Fixed_Capacity_Dynamic_Array(cap(T), ir.type_elem_type(T)))(val)
        unmarshal_array_data(arr, buf.data[:], alloc) or_return
        buf.len = len(arr)
        return true

    } else when ir.type_is_complex(T) {
        if 2 < len(arr) { return false }

             when BT == complex128 { ptr := ([^]f64)(val)[:2] }
        else when BT == complex64  { ptr := ([^]f32)(val)[:2] }
        else when BT == complex32  { ptr := ([^]f16)(val)[:2] }
        else { 
            ptr: [^]byte
            return false
        }

        return unmarshal_array_data(ptr, arr, alloc)

    } else when ir.type_is_quaternion(T) {
        if 4 < len(arr) { return false }
             when BT == quaternion256 { ptr := ([^]f64)(val)[:4] }
        else when BT == quaternion128 { ptr := ([^]f32)(val)[:4] }
        else when BT == quaternion64  { ptr := ([^]f16)(val)[:4] }
        else { return false }
        return unmarshal_array_data(ptr, arr, alloc)

    } else when ir.type_is_matrix(T) {
        return unmarshal_matrix(val, arr, alloc)

    } else when ir.type_is_slice(T) {
        buf, err := make(T, len(arr), alloc)
        if err != nil { return false }

        ok := unmarshal_array_data(arr, buf, info.elem, alloc)
        if !ok {
            delete(buf, alloc)
            return false
        }
        val^ = buf
        return true

    } else when ir.type_is_dynamic_array(T) {
        buf, err := make(T, len(arr), alloc)
        if err != nil { return false }
        ok := unmarshal_array_data(arr, buf[:], info.elem, alloc)
        if !ok {
            delete(buf, alloc)
            return false
        }
        val^ = buf
        return true
    
    } else when ir.type_is_bit_set(T) {
        ET :: ir.type_bit_set_elem_type(T)
        when ir.type_is_enum(ET) {
            range :: int(cap(ET))
        } else {
            info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Bit_Set) or_return
            range := int(info.upper - info.lower + 1)
        }
        if range < len(arr) { return false }

        e, _ := type_info_of(ir.type_base_type(ET)).variant.(^runtime.Type_Info_Enum)

        loop: for elm, pos in arr {
            bit_val: ET
            check: #partial switch j_val in elm {
            case json.String:
                when ir.type_is_enum(ET) {
                    for name, n_pos in e.names {
                        if strings.equal_fold(j_val, name) {
                            bit_val = ET(e.values[n_pos])
                            break check
                        }
                    }
                }
                return false

            case json.Integer: bit_val = ET(j_val)
            case: return false
            }

            val^ += { bit_val }
        }
        return true

    } else {
        return false
    }
}


unmarshal_matrix :: proc(m: ^$T/matrix[$R, $C]$E, arr: json.Array, alloc: runtime.Allocator) -> bool {
    when ir.type_is_matrix_row_major(T) {
        if C < len(arr) { return false }
    } else {
        if R < len(arr) { return false }
    }
    
    for row, row_n in arr {
        col_arr := row.(json.Array) or_return
        for elm, col_n in col_arr {
            unmarshal_value(&m[row_n, col_n], elm, alloc) or_return
        }
    }
    return true
}




unmarshal_array_data :: proc(data: []$T, arr: json.Array, alloc: runtime.Allocator) -> bool {
    length := min(len(arr), len(data))
    for n in 0..<length {
        unmarshal_value(&data[n], arr[n], alloc) or_return
    }
    return true
}


unmarshal_obj :: proc(v: ^$T, obj: json.Object, alloc: runtime.Allocator) -> (ok: bool) {

    when ir.type_is_enumerated_array(T) {
        return unmarshal_enum_array(v, obj, alloc)
    
    } else when ir.type_is_bit_field(T) {
        info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Bit_Field)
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

            ptr := ([^]byte)(v)
            for i in 0..<bit_size {
                j := i + bit_offset
                k := j & 7
                ptr[j / 8] |= u8((value >> i & 1) << k)
            }
        }
        return true

    } else when ir.type_is_struct(T) {
        return unmarshal_struct(v, obj, alloc)

    } else when ir.type_is_map(T) {
        return unmarshal_map(v, obj, alloc)

    } else {
        return false
    }
}


unmarshal_enum_array :: proc(a: ^$T/[$E]$V, obj: json.Object, alloc: runtime.Allocator) -> bool where ir.type_is_enumerated_array(T) {
    e := type_info_of(ir.type_base_type(E)).variant.(^runtime.Type_Info_Enum) or_return
    for name, pos in e.names {
        j_val := obj[name] or_return
        e_val := e.values[pos]

        idx := int(e_val - info.min_value)
        if idx < 0 || idx >= len(T) {
            return false
        }

        unmarshal_value(&a[e_val], val, alloc) or_return
    }
    return true
}


unmarshal_map :: proc(m: ^$T/map[$K]$V, obj: json.Object, alloc: runtime.Allocator) -> bool where ir.type_is_string(K) || ir.type_is_integer(K) {
    err: runtime.Allocator_Error
    m^, err = make(T, len(obj), alloc)
    if err != nil { return false }

    for k, val in obj {
        when ir.type_is_integer(K) {
            when size_of(K) <= 64 {
                key := K(strconv.parse_i64(k) or_return)
            } else {
                key := K(strconv.parse_i128(k) or_return)
            }
        } else {
            key := k
        }
        kp, vp, new, err := map_entry(m, key)
        if err != nil || !new {
            return false
        }
        unmarshal_value(vp, val, alloc) or_return
    }

    return true
}


unmarshal_union :: proc(u: ^$T, val: json.Value, alloc: runtime.Allocator) -> bool where intrinsics.type_is_union(T) {
    VARS :: ir.type_union_variant_count(T)
    u^ = {}
    when VARS == 0 {
        return true

    } else when VARS == 1 {
        if v, ok := &u.?; ok {
            return unmarshal_value(s, v)
        }
        return true

    } else {
        tag := (^ir.type_union_tag_type(T))(uintptr(u) + ir.type_union_tag_offset(T))^
        when intrinsics.type_has_nil(T) {
            if tag == 0 { return true }
            tag -= 1
        }

        return unmarshal_union_value(s, u, u64(tag), 0, alloc)
    }
}

unmarshal_union_value :: proc(u: ^$T, val: json.Value, tag: u64, $IDX: u64, alloc: runtime.Allocator) -> bool where intrinsics.type_is_union(T) {
    VT :: intrinsics.type_variant_type_of(T, IDX)
    if tag != IDX {
        when IDX+1 < intrinsics.type_union_variant_count(T) { 
            return unmarshal_union_value(u, val, tag, IDX + 1, alloc)
        } else {
            return false
        }
    }
    if v, ok := &u.(VT); ok {
        return unmarshal_value(v, val, alloc)
    }
    return false
}


unmarshal_struct :: proc(s: ^$T, obj: json.Object, alloc: runtime.Allocator) -> bool where ir.type_is_struct(T) {
    IS_SOA :: ir.type_has_nil(T)
    info := type_info_of(ir.type_base_type(T)).variant.(^runtime.Type_Info_Struct)
    assert(info.soa_kind != .Fixed_Capacity_Dynamic)
    if .raw_union in info.flags {
        return false
    }
    ti := info.soa_base_type

    si := Unmarshal_Struct_Info {
        obj = obj, info = info, alloc = alloc, 
        soa_count = int(info.field_count), soa_len = 0,
        soa_data = nil,
    }

    when IS_SOA {
        for _, val in obj {
            #partial switch arr in val {
            case json.Array:
                si.soa_len = max(si.soa_len, len(arr))
            case:
                return false
            }
        }

        if info.soa_kind == .Slice {
            si.soa_count = si.soa_count-1 // len
        } else if info.soa_kind == .Dynamic {
            si.soa_count = si.soa_count-3 // len, cap, allocator
        } else {
            return false
        }

        size: int
        for type in info.types[:si.soa_count] {
            elm := type.variant.(^runtime.Type_Info_Multi_Pointer).elem
            size += elm.size * si.soa_len
            size = runtime.align_forward_int(size, ti.align)
        }

        foot := (^runtime.Raw_SOA_Footer_Dynamic_Array)(([^]rawptr)(s)[si.soa_count:])
        foot.len = si.soa_len
        if info.soa_kind == .Dynamic {
            foot.cap = si.soa_len
            foot.allocator = alloc
        }

        buf, err := make([]byte, size, alloc)
        if err != nil {
            return false
        }
        si.soa_data = buf
    }


    FIELDS :: ir.type_struct_field_count(T)
    when FIELDS == 0 { 
        // Nothing to do
    } else when FIELDS == 1 && IS_SOA {
        FT :: distinct type_of(compress_values(expand_values(s)))
        ptr := uintptr(s) + info.offsets[0]
        return unmarshal_value((^FT)(ptr)^, obj, alloc)
    
    } else {
        COM :: distinct type_of(compress_values(expand_values(s^)))

        when IS_SOA {
            ok := unmarshal_soa_field(s, &si, 0, COM)
            if !ok {
                delete(si.soa_data, alloc)
            }
            return ok

        } else {
            return unmarshal_struct_field(s, &si, 0, COM)
        }
    }
}

Unmarshal_Struct_Info :: struct {
    obj:       json.Object, 
    info:      ^runtime.Type_Info_Struct, 
    alloc:     runtime.Allocator,
    soa_count: int,
    soa_len:   int,
    soa_data:  []byte,
    offset:    int,
}

unmarshal_soa_field :: proc(s: ^$T, info: ^Unmarshal_Struct_Info, $IDX: u64, $COM: typeid) -> bool where ir.type_has_nil(T) {
    NAME :: ir.type_canonical_name([IDX][0]u8)
    STR  :: NAME[1: len(NAME)-6]
    FT   :: ir.type_field_type(COM, "v" + STR)

    when ir.type_is_multi_pointer(FT) == false {
        return true
    } else {
        name := info.info.names[IDX]

        if val, ok := info.obj[name]; ok {
            #partial switch v in val {
            case json.Array:
                info.offset = runtime.align_forward_int(info.offset, info.info.soa_base_type.align)
                raw_buf := info.soa_data[info.offset:]
                buf := (FT)(raw_data(raw_buf))[:info.soa_len]

                unmarshal_array_data(buf, v, info.alloc) or_return

                ptr_t := info.info.types[IDX].variant.(^runtime.Type_Info_Multi_Pointer)
                info.offset += ptr_t.elem.size * info.soa_len
                ([^]rawptr)(s)[IDX] = raw_data(raw_buf)

                when IDX+1 < ir.type_struct_field_count(T) {
                    return unmarshal_soa_field(s, info, IDX + 1, COM)
                } else {
                    return true
                }

            case:
                return false
            }
        }

        info.offset = runtime.align_forward_int(info.offset, info.info.soa_base_type.align)
        ptr_t := info.info.types[IDX].variant.(^runtime.Type_Info_Multi_Pointer)
        info.offset += ptr_t.elem.size * info.soa_len
        when IDX+1 < ir.type_struct_field_count(T) {
            return unmarshal_soa_field(s, info, IDX + 1, COM)
        } else {
            return true
        }
    }
}

unmarshal_struct_field :: proc(s: ^$T, info: ^Unmarshal_Struct_Info, $IDX: u64, $COM: typeid) -> bool {
    NAME :: ir.type_canonical_name([IDX][0]u8)
    STR  :: NAME[1: len(NAME)-6]
    FT   :: ir.type_field_type(COM, "v" + STR)

    name := info.info.names[IDX]
    ptr := (^FT)(uintptr(s) + info.info.offsets[IDX])

    if val, ok := info.obj[name]; ok {
        unmarshal_value(ptr, val, info.alloc) or_return
    }

    when IDX+1 < ir.type_struct_field_count(T) {
        return unmarshal_struct_field(s, info, IDX + 1, COM)
    } else {
        return true
    }
}
