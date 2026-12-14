package json_reflection_parapoly 

import "core:fmt"
import ref "reflection"
import par "parapoly"

main :: proc() { 
    SOA :: #soa[][2]f32
    E :: enum{A=-5, B, C}
    BF :: bit_field u64 {
        a: i8   | 5,
        b: E    | 16,
        c: rune | 32,
    }
    S :: struct { 
        a: int, b: E, c: string, s: SOA, r: rune, bb: bool,
        q: quaternion256, cc: complex32, 
        cm: #column_major matrix[8, 8]f16,
        rm: #row_major matrix[2, 3]f64,
        bf: BF, bs: bit_set[E]
    }
    
    a := S {
        1, .C, "Hello", make(#soa[][2]f32, 5), 'r', true, 
        1+2i+3j+4k, 2+1i,
        21209, {1, 2, 3, 4, 5, 6},
        {a=-1, b=.A, c='Z'}, {.A, .C},
    }
    for &v, i in a.s { v = {f32(i+1), f32(i+1)*2} }

    rm_res, rm_ok := ref.marshal(a)
    m_res, m_ok := par.marshal(a)
    fmt.println(rm_ok, rm_res)
    fmt.println(m_ok, m_res)
    fmt.println(a)
    assert(rm_res == m_res, "Marshals aren't equal")

    b: S
    // um_ok := ref.unmarshal(&b, m_res)
    um_ok := par.unmarshal(&b, m_res)
    fmt.println(b)
    fmt.println(um_ok)

}
