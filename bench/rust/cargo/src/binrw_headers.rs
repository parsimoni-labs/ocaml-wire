//! The Ethernet, IPv4, TCP and UDP headers described for binrw, as its
//! documentation describes a header: one field per header field, big-endian,
//! and the bits of a word through modular-bitfield with `map`, which
//! binrw's documentation shows. A bit field here maps a big-endian word
//! through its `#[repr]`; modular-bitfield numbers the bits from the least
//! significant, so its fields run from the low end of the word. The checks
//! a header makes on its own fields are `assert` directives; the bounds that
//! depend on the packet around a header are the harness's.

use binrw::{binrw, BinRead, BinWrite};
use modular_bitfield::prelude::*;

#[binrw]
#[brw(big)]
pub struct Ethernet {
    pub dst: [u8; 6],
    pub src: [u8; 6],
    pub ether_type: u16,
}

#[bitfield]
#[repr(u8)]
#[derive(BinRead, BinWrite, Clone, Copy)]
#[br(map = |x: u8| Self::from(x))]
#[bw(map = |&x| u8::from(x))]
pub struct VersionIhl {
    pub ihl: B4,
    pub version: B4,
}

#[bitfield]
#[repr(u16)]
#[derive(BinRead, BinWrite, Clone, Copy)]
#[br(map = |x: u16| Self::from(x))]
#[bw(map = |&x| u16::from(x))]
pub struct FlagsFragment {
    pub frag_offset: B13,
    pub flags: B3,
}

#[binrw]
#[brw(big)]
pub struct Ipv4 {
    #[br(assert(version_ihl.version() == 4 && version_ihl.ihl() >= 5))]
    pub version_ihl: VersionIhl,
    pub dscp_ecn: u8,
    #[br(assert(total_length as usize >= version_ihl.ihl() as usize * 4))]
    pub total_length: u16,
    pub identification: u16,
    pub flags_fragment: FlagsFragment,
    pub ttl: u8,
    pub protocol: u8,
    pub checksum: u16,
    pub src: u32,
    pub dst: u32,
}

#[bitfield]
#[repr(u16)]
#[derive(BinRead, BinWrite, Clone, Copy)]
#[br(map = |x: u16| Self::from(x))]
#[bw(map = |&x| u16::from(x))]
pub struct OffsetFlags {
    // NS, CWR, ECE, URG, ACK, PSH, RST, SYN, FIN.
    pub flags: B9,
    pub reserved: B3,
    pub data_offset: B4,
}

#[binrw]
#[brw(big)]
pub struct Tcp {
    pub src_port: u16,
    pub dst_port: u16,
    pub seq: u32,
    pub ack: u32,
    #[br(assert(offset_flags.data_offset() >= 5))]
    pub offset_flags: OffsetFlags,
    pub window: u16,
    pub checksum: u16,
    pub urgent_ptr: u16,
}

#[binrw]
#[brw(big)]
pub struct Udp {
    pub src_port: u16,
    pub dst_port: u16,
    #[br(assert(length >= 8))]
    pub length: u16,
    pub checksum: u16,
}
