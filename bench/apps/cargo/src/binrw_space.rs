//! The space packet primary header described for binrw: one field per
//! header word, big-endian, the bits of a word through modular-bitfield with
//! `map`, as binrw's documentation shows. A bit field maps a big-endian word
//! through its `#[repr]`; modular-bitfield numbers the bits from the least
//! significant, so its fields run from the low end of the word.

use binrw::{binrw, BinRead, BinWrite};
use modular_bitfield::prelude::*;

#[bitfield]
#[repr(u16)]
#[derive(BinRead, BinWrite, Clone, Copy)]
#[br(map = |x: u16| Self::from(x))]
#[bw(map = |&x| u16::from(x))]
pub struct PacketId {
    pub apid: B11,
    pub sec_hdr: B1,
    pub pkt_type: B1,
    pub version: B3,
}

#[bitfield]
#[repr(u16)]
#[derive(BinRead, BinWrite, Clone, Copy)]
#[br(map = |x: u16| Self::from(x))]
#[bw(map = |&x| u16::from(x))]
pub struct SequenceControl {
    pub seq_count: B14,
    pub seq_flags: B2,
}

#[binrw]
#[brw(big)]
pub struct SpacePacket {
    pub id: PacketId,
    pub sequence: SequenceControl,
    pub length: u16,
}
