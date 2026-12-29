//! The space packet primary header described for deku, as deku's own
//! benchmarks describe it: one field per header field, big-endian, a bit
//! field by its width in bits.

use deku::prelude::*;

#[derive(Debug, PartialEq, DekuRead, DekuWrite)]
#[deku(endian = "big")]
pub struct SpacePacket {
    #[deku(bits = 3)]
    pub version: u8,
    #[deku(bits = 1)]
    pub pkt_type: u8,
    #[deku(bits = 1)]
    pub sec_hdr: u8,
    #[deku(bits = 11)]
    pub apid: u16,
    #[deku(bits = 2)]
    pub seq_flags: u8,
    #[deku(bits = 14)]
    pub seq_count: u16,
    pub length: u16,
}
