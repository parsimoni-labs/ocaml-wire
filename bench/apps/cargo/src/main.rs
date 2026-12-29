//! The application benchmarks of `bench/routing` and `bench/gateway`, and
//! frame loss over the frames of `bench/gateway`, over the Rust that
//! `Wire_rust` generates from the codecs they use (`Space.packet_codec`,
//! `Space.tm_frame_codec`) and over released crates. Each workload runs the
//! application logic of its OCaml workload on the same input, as a user of
//! each library writes it: one safe loop per workload, the crate rows
//! differing only in the header reader and writer they call, and the
//! generated row calling its fold where the workload walks records back to
//! back.
//!
//! Reading: routing (`Routing_workload.route`), gateway
//! (`Gateway_workload.checksum`) and frame loss
//! (`Gateway_workload.frame_loss`). The generated Rust counts the lost
//! frames through its reduction `frame_loss`, as the OCaml rows call theirs,
//! iterates over the packets of routing with the whole-packet module's
//! `for_each`, and reads the headers of gateway through `check(buf, off)`
//! and `get`, one check per header, then its accessors, as the OCaml rows
//! call `check`, `ok`, `get` and the accessors; it writes through `encode` of
//! a `Record`.
//!
//! Writing: routing re-stamps every packet's header with a sequence count
//! kept per route (`Routing_workload.restamp`) and gateway builds TM frames
//! from a packet stream (`Gateway_workload.frame`); frame loss writes
//! nothing. Each row writes the same bytes into its own output buffer, and
//! its result is the FNV-1a hash of that buffer.
//!
//! Released crates, each the way its docs show:
//! - space packet headers: `spacepackets`, `ccsds_primary_header` and
//!   `gaia-ccsds-c2a`'s `PrimaryHeader`, for routing and for the packets of
//!   gateway, and the descriptions of the header for `deku` and for `binrw`
//!   (`deku_space.rs`, `binrw_space.rs`), for routing and for the packets of
//!   gateway;
//! - TM transfer frame primary headers: `chronus-gateway`'s
//!   `TmFrameHeader`, with `spacepackets` for the packets, and alone for
//!   frame loss;
//! - ITCH 5.0 messages: `itchy`'s `MessageStream`, with the generated OUCH
//!   module for the orders, as no released crate writes OUCH 4.2.
//!
//! ITCH (`market.rs`, `Itch_workload`): a market-data handler updating an
//! order book from each message and sending an OUCH Enter Order on each
//! execution of a watched stock; besides the timed passes, one pass stamps
//! each message, for its latency. It has no writing side of its own.
//!
//! Every row, OCaml ones included, must print the same result.
//!
//! Usage: `wire-bench-apps [run | write] FILE ITEMS RUNS [ROW | --list]`, as
//! `bench.exe (run | write)`, running the workload the file name of FILE
//! names (`routing`, `gateway`, `frame_loss` or `itch`, as `bench.exe
//! inputs` writes them),
//! reading it (`run`, the default) or, with `write`, writing, on
//! its ITEMS items, and printing one `RESULT` line per row over RUNS timed
//! passes. An optional ROW runs only the row of that name, and fails when
//! there is none; `--list` prints the row names.

use std::cell::RefCell;
use std::hint::black_box;
use std::rc::Rc;

#[path = "../../../rust/cargo/src/timing.rs"]
mod timing;

mod binrw_space;
mod deku_space;
#[path = "gen/itch.rs"]
mod itch;
mod market;
#[path = "gen/ouch.rs"]
mod ouch;
#[path = "gen/space_packet.rs"]
mod space_packet;
#[path = "gen/whole_packet.rs"]
mod whole_packet;
#[path = "gen/tm_frame.rs"]
mod tm_frame;

use arbitrary_int::{u11, u14};

// APID demux: as `Routing_workload`, each packet counted on the route of its
// APID.
fn routing_table() -> [u8; 2048] {
    let mut table = [0u8; 2048];
    for (apid, r) in table.iter_mut().enumerate() {
        *r = if apid < 256 {
            0
        } else if apid < 1024 {
            1
        } else if apid < 1536 {
            2
        } else {
            3
        };
    }
    table
}

// The counts of the housekeeping, science, diagnostics and idle routes,
// printed as `Routing_workload.pp_counts` prints them.
struct Counts([u64; 4]);

impl std::fmt::Display for Counts {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let [hk, sci, diag, idle] = self.0;
        write!(f, "(hk={hk} sci={sci} diag={diag} idle={idle})")
    }
}

// The output buffer of a write workload, printed as the FNV-1a hash of its
// bytes, as `Bench_lib` prints the OCaml rows' buffers. The hash is taken
// when the result is printed, outside the timed passes.
struct Written(Rc<RefCell<Vec<u8>>>);

impl std::fmt::Display for Written {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let mut h = FNV_INIT;
        for &b in self.0.borrow().iter() {
            h = hash_int(h, b as u64);
        }
        write!(f, "{h:016x}")
    }
}

// Runs `f` over the output buffer `out`, cleared once, and gives the buffer
// back as the row's result.
fn written(out: &Rc<RefCell<Vec<u8>>>, f: impl FnOnce(&mut [u8])) -> Written {
    f(&mut out.borrow_mut()[..]);
    Written(out.clone())
}

fn output(len: usize) -> Rc<RefCell<Vec<u8>>> {
    Rc::new(RefCell::new(vec![0u8; len]))
}

// {1 Space packet headers}
//
// `header(buf, off)` reads the APID and data length of the header at `off`,
// which the loop has checked to fit; `stamp(out, off, apid, seq, dlen)`
// writes the header of a telemetry packet with a secondary header,
// unsegmented, of these values at `off`.

fn sp_wire_rust(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    let c = space_packet::check(buf, off);
    if !c.is_ok() {
        return None;
    }
    let v = c.get();
    Some((v.apid(), v.datalength()))
}

fn sp_spacepackets(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use spacepackets::{CcsdsPacket, SpHeader};
    let (h, _) = SpHeader::from_be_bytes(&buf[off..]).ok()?;
    Some((h.apid().value(), h.data_len()))
}

fn sp_ccsds_primary_header(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use ccsds_primary_header::primary_header::PrimaryHeader;
    let h = PrimaryHeader::from_slice(&buf[off..])?;
    Some((h.control.apid(), h.length.length_field()))
}

fn sp_gaia(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use gaia_ccsds_c2a::ccsds::space_packet::PrimaryHeader;
    let (h, _) = zerocopy::LayoutVerified::<_, PrimaryHeader>::new_unaligned_from_prefix(&buf[off..])?;
    Some((h.apid(), h.packet_data_length_raw()))
}

fn sp_deku(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use deku::DekuContainerRead;
    let (_, h) = deku_space::SpacePacket::from_bytes((&buf[off..], 0)).ok()?;
    Some((h.apid, h.length))
}

fn sp_binrw(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use binrw::BinRead;
    let h = binrw_space::SpacePacket::read(&mut binrw::io::Cursor::new(&buf[off..])).ok()?;
    Some((h.id.apid(), h.length))
}

fn stamp_wire_rust(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    let r = space_packet::Record { version: 0, type_: 0, sechdrflag: 1, apid, seqflags: 3, seqcount: seq, datalength: dlen };
    space_packet::encode(&r, out, off).ok()
}

fn stamp_spacepackets(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    use spacepackets::{PacketType, SequenceFlags, SpHeader};
    let h = SpHeader::new_from_fields(PacketType::Tm, true, u11::new(apid), SequenceFlags::Unsegmented, u14::new(seq), dlen);
    h.write_to_slice(&mut out[off..]).ok()?;
    Some(())
}

fn stamp_ccsds_primary_header(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    use ccsds_primary_header::primary_header::{PacketType, PrimaryHeader, SecondaryHeaderFlag, SeqFlag};
    let mut h = PrimaryHeader::default();
    h.control.set_version(0);
    h.control.set_packet_type(PacketType::Data);
    h.control.set_secondary_header_flag(SecondaryHeaderFlag::Present);
    h.control.set_apid(apid);
    h.sequence.set_sequence_type(SeqFlag::Unsegmented);
    h.sequence.set_sequence_count(seq);
    h.length.set_length_field(dlen);
    let b = out.get_mut(off..off + 6)?;
    b[0..2].copy_from_slice(&h.control.0);
    b[2..4].copy_from_slice(&h.sequence.0);
    b[4..6].copy_from_slice(&h.length.0);
    Some(())
}

fn stamp_gaia(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    use gaia_ccsds_c2a::ccsds::space_packet::{PacketType, PrimaryHeader, SequenceFlag};
    let h = PrimaryHeader::new()
        .with_version_number(0)
        .with_packet_type(PacketType::Telemetry)
        .with_secondary_header_flag(true)
        .with_apid(apid)
        .with_sequence_flag(SequenceFlag::Unsegmented)
        .with_sequence_count(seq)
        .with_packet_data_length_raw(dlen);
    out.get_mut(off..off + 6)?.copy_from_slice(&h.into_bytes());
    Some(())
}

fn stamp_deku(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    use deku::DekuContainerWrite;
    let h = deku_space::SpacePacket { version: 0, pkt_type: 0, sec_hdr: 1, apid, seq_flags: 3, seq_count: seq, length: dlen };
    h.to_slice(&mut out[off..]).ok()?;
    Some(())
}

fn stamp_binrw(out: &mut [u8], off: usize, apid: u16, seq: u16, dlen: u16) -> Option<()> {
    use binrw::BinWrite;
    use binrw_space::{PacketId, SequenceControl, SpacePacket};
    let h = SpacePacket {
        id: PacketId::new().with_version(0).with_pkt_type(0).with_sec_hdr(1).with_apid(apid),
        sequence: SequenceControl::new().with_seq_flags(3).with_seq_count(seq),
        length: dlen,
    };
    h.write(&mut binrw::io::Cursor::new(&mut out[off..])).ok()
}

// {1 Routing}

// Reads: as `Routing_workload.route`, every whole packet of the stream,
// stopping at the one the end of the buffer cuts. A crate row reads each
// header with its crate, then skips the packet's data field.
fn routing(table: &[u8; 2048], buf: &[u8], header: impl Fn(&[u8], usize) -> Option<(u16, u16)>) -> Counts {
    let hdr = space_packet::FIXED_SIZE;
    let mut counts = [0u64; 4];
    let mut off = 0;
    while let Some((apid, dlen)) = header(buf, off) {
        let end = off + hdr + dlen as usize + 1;
        if end > buf.len() {
            break;
        }
        counts[table[apid as usize] as usize] += 1;
        off = end;
    }
    Counts(counts)
}

// The generated row iterates over the whole packets with the whole-packet
// module's `for_each`, which hands it the APID of each.
fn routing_wire_rust(table: &[u8; 2048], buf: &[u8]) -> Counts {
    let mut counts = [0u64; 4];
    let _ = whole_packet::for_each(buf, whole_packet::Records::BackToBack, None, |apid| {
        counts[table[apid as usize] as usize] += 1;
    });
    Counts(counts)
}

// Writes: as `Routing_workload.restamp`, the header of each packet the
// routing loop reads, written at the same offset of `out` with the packet's
// APID and data length and the next sequence count of its route.
fn restamp(
    table: &[u8; 2048],
    buf: &[u8],
    out: &mut [u8],
    n: usize,
    header: impl Fn(&[u8], usize) -> Option<(u16, u16)>,
    stamp: impl Fn(&mut [u8], usize, u16, u16, u16) -> Option<()>,
) {
    let hdr = space_packet::FIXED_SIZE;
    let mut seqs = [0u16; 4];
    let mut off = 0;
    for _ in 0..n {
        if off + hdr > buf.len() {
            off = 0;
        }
        let Some((apid, dlen)) = header(buf, off) else { break };
        let r = table[apid as usize] as usize;
        let seq = seqs[r];
        seqs[r] = (seq + 1) & 0x3FFF;
        if stamp(out, off, apid, seq, dlen).is_none() {
            break;
        }
        off += hdr + dlen as usize + 1;
    }
}

// {1 Gateway}

// TM frame reassembly: as `Gateway_workload.checksum`, each frame's virtual
// channel and first header pointer, then the APID and sequence count of each
// 70-byte packet starting in its data field, folded into an FNV-1a hash.
const CADU_SIZE: usize = 1115;
const PKT_SIZE: usize = space_packet::FIXED_SIZE + 64;

// FNV-1a modulo 2^63, as `Gateway_workload.hash_int` computes it in OCaml's
// 63-bit `int`: the 64-bit basis and prime reduced modulo 2^63, each product
// masked to its low 63 bits.
const FNV_INIT: u64 = 0x4bf29ce484222325;
const FNV_PRIME: u64 = 0x100000001B3;
const MASK63: u64 = (1 << 63) - 1;

fn hash_int(state: u64, v: u64) -> u64 {
    (state ^ v).wrapping_mul(FNV_PRIME) & MASK63
}

fn gateway(buf: &[u8], frame: impl Fn(&[u8], usize) -> Option<(u8, u16)>, packet: impl Fn(&[u8], usize) -> Option<(u16, u16)>) -> u64 {
    let hdr = tm_frame::FIXED_SIZE;
    let data_field_size = CADU_SIZE - hdr;
    let mut checksum = FNV_INIT;
    for f in 0..buf.len() / CADU_SIZE {
        let base = f * CADU_SIZE;
        let Some((vcid, fhp)) = frame(buf, base) else { break };
        checksum = hash_int(hash_int(checksum, vcid as u64), fhp as u64);
        let data_start = base + hdr;
        let mut off = data_start + fhp as usize;
        while off + PKT_SIZE <= data_start + data_field_size {
            let Some((apid, seq)) = packet(buf, off) else { break };
            checksum = hash_int(hash_int(checksum, apid as u64), seq as u64);
            off += PKT_SIZE;
        }
    }
    checksum
}

fn frame_wire_rust(buf: &[u8], base: usize) -> Option<(u8, u16)> {
    let c = tm_frame::check(buf, base);
    if !c.is_ok() {
        return None;
    }
    let f = c.get();
    Some((f.vcid(), f.firsthdrptr()))
}

// The same over the generated modules, the packets of each frame hashed by
// the reduction `packets_hash` of the space packet module, in slots of
// `PKT_SIZE` bytes from the frame's first header pointer; a refused packet
// ends it, as `gateway` breaks.
fn gateway_wire_rust(buf: &[u8]) -> u64 {
    let hdr = tm_frame::FIXED_SIZE;
    let data_field_size = CADU_SIZE - hdr;
    let mut checksum = FNV_INIT;
    for f in 0..buf.len() / CADU_SIZE {
        let base = f * CADU_SIZE;
        let Some((vcid, fhp)) = frame_wire_rust(buf, base) else { break };
        checksum = hash_int(hash_int(checksum, vcid as u64), fhp as u64);
        let data_start = base + hdr;
        let (off, end) = (data_start + fhp as usize, data_start + data_field_size);
        if off + PKT_SIZE <= end {
            match space_packet::packets_hash(&buf[off..end], space_packet::Records::Slots(PKT_SIZE), Some(checksum as i64)) {
                Ok(h) => checksum = h as u64 & MASK63,
                Err((_, h)) => {
                    checksum = h as u64 & MASK63;
                    break;
                }
            }
        }
    }
    checksum
}

fn frame_chronus(buf: &[u8], base: usize) -> Option<(u8, u16)> {
    let h = chronus_gateway::frames::TmFrameHeader::parse(&buf[base..])?;
    Some((h.vcid, h.first_header_pointer))
}

fn packet_wire_rust(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    let c = space_packet::check(buf, off);
    if !c.is_ok() {
        return None;
    }
    let p = c.get();
    Some((p.apid(), p.seqcount()))
}

fn packet_spacepackets(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use spacepackets::{CcsdsPacket, SpHeader};
    let (h, _) = SpHeader::from_be_bytes(&buf[off..]).ok()?;
    Some((h.apid().value(), h.seq_count().value()))
}

fn packet_deku(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use deku::DekuContainerRead;
    let (_, h) = deku_space::SpacePacket::from_bytes((&buf[off..], 0)).ok()?;
    Some((h.apid, h.seq_count))
}

fn packet_binrw(buf: &[u8], off: usize) -> Option<(u16, u16)> {
    use binrw::BinRead;
    let h = binrw_space::SpacePacket::read(&mut binrw::io::Cursor::new(&buf[off..])).ok()?;
    Some((h.id.apid(), h.sequence.seq_count()))
}

// Writes: as `Gateway_workload.frame`, `frames` frames from a stream of
// 70-byte packets: each frame's primary header (spacecraft 0x1FF, virtual
// channel the frame number modulo 8, OCF flag set, master and virtual
// channel counts, first header pointer), then the header of each packet
// starting in its data field, packet `p` with APID `p mod 2048`, sequence
// count `p mod 16384` and 64 bytes of data. A packet that does not fit the
// frame carries over, as `Gateway_workload.generate_frames` lays them out.
fn frame(
    out: &mut [u8],
    frames: usize,
    frame_header: impl Fn(&mut [u8], usize, u8, u8, u8, u16) -> Option<()>,
    stamp: impl Fn(&mut [u8], usize, u16, u16, u16) -> Option<()>,
) {
    let hdr = tm_frame::FIXED_SIZE;
    let data_field_size = CADU_SIZE - hdr;
    let mut carry = 0usize;
    let mut p = 0usize;
    for f in 0..frames {
        let base = f * CADU_SIZE;
        if frame_header(out, base, (f % 8) as u8, (f % 256) as u8, (f / 8 % 256) as u8, carry as u16).is_none() {
            break;
        }
        let mut off = base + hdr + carry;
        while off + PKT_SIZE <= base + CADU_SIZE {
            if stamp(out, off, (p % 2048) as u16, (p % 16384) as u16, (PKT_SIZE - space_packet::FIXED_SIZE - 1) as u16).is_none() {
                return;
            }
            off += PKT_SIZE;
            p += 1;
        }
        let trailing = data_field_size - (off - (base + hdr));
        carry = if trailing == 0 { 0 } else { PKT_SIZE - trailing };
    }
}

fn frame_header_wire_rust(out: &mut [u8], base: usize, vcid: u8, mc: u8, vc: u8, fhp: u16) -> Option<()> {
    let r = tm_frame::Record {
        version: 0,
        scid: 0x1FF,
        vcid,
        ocfflag: 1,
        mccount: mc,
        vccount: vc,
        sechdrflag: 0,
        syncflag: 0,
        packetorder: 0,
        seglenid: 3,
        firsthdrptr: fhp,
    };
    tm_frame::encode(&r, out, base).ok()
}

// `TmFrameHeader` is `#[non_exhaustive]`: a header is parsed once from six
// zero bytes, then its fields set for each frame. `to_bytes` writes the
// packet order flag 0 and the segment length identifier 3, as this stream
// has them.
fn frame_header_chronus(template: chronus_gateway::frames::TmFrameHeader) -> impl Fn(&mut [u8], usize, u8, u8, u8, u16) -> Option<()> {
    move |out, base, vcid, mc, vc, fhp| {
        let mut h = template;
        h.vcid = vcid;
        h.mc_frame_count = mc;
        h.vc_frame_count = vc;
        h.first_header_pointer = fhp;
        out.get_mut(base..base + 6)?.copy_from_slice(&h.to_bytes());
        Some(())
    }
}

fn chronus_template() -> chronus_gateway::frames::TmFrameHeader {
    let mut h = chronus_gateway::frames::TmFrameHeader::parse(&[0; 6]).expect("six bytes");
    h.spacecraft_id = 0x1FF;
    h.ocf_present = true;
    h
}

// {1 Frame loss}

// Frame loss: as `Gateway_workload.frame_loss`, the frames whose master
// channel frame count is not one past the frame's before, modulo 256, the
// count before the first frame taken as 255: the reduction of the generated
// module over the frames, a slot of `CADU_SIZE` bytes each, a refused frame
// ending it.
fn frame_loss(buf: &[u8]) -> i64 {
    match tm_frame::frame_loss(buf, tm_frame::Records::Slots(CADU_SIZE), None) {
        Ok(lost) | Err((_, lost)) => lost,
    }
}

// The same over `chronus-gateway`'s `TmFrameHeader`, one frame at a time.
fn frame_loss_chronus(buf: &[u8]) -> i64 {
    let mut lost = 0;
    let mut previous: u8 = 255;
    for f in buf.chunks_exact(CADU_SIZE) {
        let Some(h) = chronus_gateway::frames::TmFrameHeader::parse(f) else { break };
        if h.mc_frame_count != previous.wrapping_add(1) {
            lost += 1;
        }
        previous = h.mc_frame_count;
    }
    lost
}

fn read(w: &str, buf: &[u8], items: usize, runs: usize, filter: &timing::Filter, file: &str) {
    match w {
        "routing" => {
            let table = routing_table();
            timing::measure(w, "wire.rust", filter, items, runs, || routing_wire_rust(&table, black_box(buf)));
            timing::measure(w, "spacepackets 0.19", filter, items, runs, || routing(&table, black_box(buf), sp_spacepackets));
            timing::measure(w, "ccsds_primary_header 0.15", filter, items, runs, || {
                routing(&table, black_box(buf), sp_ccsds_primary_header)
            });
            timing::measure(w, "gaia-ccsds-c2a 1.2", filter, items, runs, || routing(&table, black_box(buf), sp_gaia));
            timing::measure(w, "deku 0.21", filter, items, runs, || routing(&table, black_box(buf), sp_deku));
            timing::measure(w, "binrw 0.15", filter, items, runs, || routing(&table, black_box(buf), sp_binrw))
        }
        "gateway" => {
            assert_eq!(buf.len() / CADU_SIZE, items, "{file} does not hold {items} frames");
            timing::measure(w, "wire.rust", filter, items, runs, || gateway_wire_rust(black_box(buf)));
            timing::measure(w, "chronus-gateway 1.0.0-rc.1 + spacepackets 0.19", filter, items, runs, || {
                gateway(black_box(buf), frame_chronus, packet_spacepackets)
            });
            timing::measure(w, "chronus-gateway 1.0.0-rc.1 + deku 0.21", filter, items, runs, || {
                gateway(black_box(buf), frame_chronus, packet_deku)
            });
            timing::measure(w, "chronus-gateway 1.0.0-rc.1 + binrw 0.15", filter, items, runs, || {
                gateway(black_box(buf), frame_chronus, packet_binrw)
            })
        }
        "frame_loss" => {
            assert_eq!(buf.len() / CADU_SIZE, items, "{file} does not hold {items} frames");
            timing::measure(w, "wire.rust", filter, items, runs, || frame_loss(black_box(buf)));
            timing::measure(w, "chronus-gateway 1.0.0-rc.1", filter, items, runs, || frame_loss_chronus(black_box(buf)))
        }
        "itch" => {
            let mut h = market::Handler::new();
            timing::measure_latency(
                w,
                "wire.rust",
                filter,
                items,
                runs,
                &mut h,
                |h| market::wire_rust(h, black_box(buf)),
                |h, a| market::wire_rust_stamped(h, a, black_box(buf)),
                |h| h.to_string(),
            );
            let mut h = market::Handler::new();
            timing::measure_latency(
                w,
                "itchy 0.3.4 + wire.rust OUCH",
                filter,
                items,
                runs,
                &mut h,
                |h| market::itchy(h, black_box(buf)),
                |h, a| market::itchy_stamped(h, a, black_box(buf)),
                |h| h.to_string(),
            )
        }
        _ => panic!("no workload {w}"),
    }
}

fn write(w: &str, buf: &[u8], items: usize, runs: usize, filter: &timing::Filter, file: &str) {
    let corpus = format!("{w}_write");
    let c = corpus.as_str();
    match w {
        "routing" => {
            let table = routing_table();
            macro_rules! row {
                ($name:expr, $header:expr, $stamp:expr) => {{
                    let out = output(buf.len());
                    timing::measure(c, $name, filter, items, runs, || {
                        written(&out, |o| restamp(&table, black_box(buf), o, items, $header, $stamp))
                    })
                }};
            }
            row!("wire.rust", sp_wire_rust, stamp_wire_rust);
            row!("spacepackets 0.19", sp_spacepackets, stamp_spacepackets);
            row!("ccsds_primary_header 0.15", sp_ccsds_primary_header, stamp_ccsds_primary_header);
            row!("gaia-ccsds-c2a 1.2", sp_gaia, stamp_gaia);
            row!("deku 0.21", sp_deku, stamp_deku);
            row!("binrw 0.15", sp_binrw, stamp_binrw)
        }
        "gateway" => {
            assert_eq!(buf.len() / CADU_SIZE, items, "{file} does not hold {items} frames");
            let out = output(items * CADU_SIZE);
            timing::measure(c, "wire.rust", filter, items, runs, || {
                written(&out, |o| frame(o, items, frame_header_wire_rust, stamp_wire_rust))
            });
            let out = output(items * CADU_SIZE);
            let template = chronus_template();
            timing::measure(c, "chronus-gateway 1.0.0-rc.1 + spacepackets 0.19", filter, items, runs, || {
                written(&out, |o| frame(o, items, frame_header_chronus(template), stamp_spacepackets))
            });
            let out = output(items * CADU_SIZE);
            timing::measure(c, "chronus-gateway 1.0.0-rc.1 + deku 0.21", filter, items, runs, || {
                written(&out, |o| frame(o, items, frame_header_chronus(template), stamp_deku))
            });
            let out = output(items * CADU_SIZE);
            timing::measure(c, "chronus-gateway 1.0.0-rc.1 + binrw 0.15", filter, items, runs, || {
                written(&out, |o| frame(o, items, frame_header_chronus(template), stamp_binrw))
            })
        }
        // ITCH writes its orders as it reads: no writing side.
        "itch" => {}
        "frame_loss" => {}
        _ => panic!("no workload {w}"),
    }
}

fn main() {
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    let mode = args.first().map(String::as_str);
    let writing = mode == Some("write");
    if writing || mode == Some("run") {
        args.remove(0);
    }
    let path = std::path::Path::new(&args[0]);
    let buf = std::fs::read(path).expect("input");
    let items: usize = args[1].parse().expect("items");
    let runs: usize = args[2].parse().expect("runs");
    let filter = timing::Filter::new(args.get(3).map(String::as_str));
    let w = path.file_stem().and_then(|s| s.to_str()).expect("workload");
    if writing {
        write(w, &buf, items, runs, &filter, &args[0])
    } else {
        read(w, &buf, items, runs, &filter, &args[0])
    }
    filter.finish();
}
