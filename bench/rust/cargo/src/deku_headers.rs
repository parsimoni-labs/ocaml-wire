//! The Ethernet, IPv4, TCP and UDP headers described for deku, as its
//! documentation and its IPv4 example describe a header: one field per
//! header field, big-endian, a bit field by its width in bits. The checks a
//! header makes on its own fields are `assert` attributes; the bounds that
//! depend on the packet around a header are the harness's.

use deku::prelude::*;

#[derive(Debug, PartialEq, DekuRead, DekuWrite)]
#[deku(endian = "big")]
pub struct Ethernet {
    pub dst: [u8; 6],
    pub src: [u8; 6],
    pub ether_type: u16,
}

#[derive(Debug, PartialEq, DekuRead, DekuWrite)]
#[deku(endian = "big")]
pub struct Ipv4 {
    #[deku(bits = 4, assert_eq = "4")]
    pub version: u8,
    #[deku(bits = 4, assert = "*ihl >= 5")]
    pub ihl: u8,
    #[deku(bits = 6)]
    pub dscp: u8,
    #[deku(bits = 2)]
    pub ecn: u8,
    #[deku(assert = "*total_length as usize >= *ihl as usize * 4")]
    pub total_length: u16,
    pub identification: u16,
    #[deku(bits = 3)]
    pub flags: u8,
    #[deku(bits = 13)]
    pub frag_offset: u16,
    pub ttl: u8,
    pub protocol: u8,
    pub checksum: u16,
    pub src: u32,
    pub dst: u32,
}

#[derive(Debug, PartialEq, DekuRead, DekuWrite)]
#[deku(endian = "big")]
pub struct Tcp {
    pub src_port: u16,
    pub dst_port: u16,
    pub seq: u32,
    pub ack: u32,
    #[deku(bits = 4, assert = "*data_offset >= 5")]
    pub data_offset: u8,
    #[deku(bits = 3)]
    pub reserved: u8,
    // NS, CWR, ECE, URG, ACK, PSH, RST, SYN, FIN.
    #[deku(bits = 9)]
    pub flags: u16,
    pub window: u16,
    pub checksum: u16,
    pub urgent_ptr: u16,
}

#[derive(Debug, PartialEq, DekuRead, DekuWrite)]
#[deku(endian = "big")]
pub struct Udp {
    pub src_port: u16,
    pub dst_port: u16,
    #[deku(assert = "*length >= 8")]
    pub length: u16,
    pub checksum: u16,
}
