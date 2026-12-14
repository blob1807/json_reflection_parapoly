package json_reflection

import "base:runtime"
import "base:intrinsics"
import "core:unicode/utf16"


is_endian_big :: proc(info: ^runtime.Type_Info) -> bool {
    if info == nil { return false}
    info := runtime.type_info_core(info)
    #partial switch v in info.variant {
    case ^runtime.Type_Info_Integer:
        if v.endianness == .Platform {
            return ODIN_ENDIAN == .Big
        }
        return v.endianness == .Big
    case ^runtime.Type_Info_Float:
        if v.endianness == .Platform {
            return ODIN_ENDIAN == .Big
        }
        return v.endianness == .Big
    case ^runtime.Type_Info_Bit_Set:
        return is_endian_big(v.underlying)
    case ^runtime.Type_Info_Pointer:
        return ODIN_ENDIAN == .Big
    }
    return ODIN_ENDIAN == .Big
}


clone_to_utf16 :: proc(str: string, alloc: runtime.Allocator) -> (res: []u16, err: runtime.Allocator_Error) {
    size := 1
    for r in str {
        switch r {
        case 0..<utf16._surr1, utf16._surr3..<utf16._surr_self:
            size += 1
        case utf16._surr_self..=utf16.MAX_RUNE:
            size += 2
        case:
            size += 1
        }
    }

    res = make([]u16, size, alloc) or_return
    pos: int
    for r in str {
        switch r {
        case 0..<utf16._surr1, utf16._surr3..<utf16._surr_self:
            res[pos] = u16(r); pos += 1

        case utf16._surr_self..=utf16.MAX_RUNE:
            r1, r2 := utf16.encode_surrogate_pair(r)
            res[pos] = u16(r1); pos += 1
            res[pos] = u16(r2); pos += 1
        
        case:
            res[pos] = utf16.REPLACEMENT_CHAR; pos += 1
        }
    }

    return
}
