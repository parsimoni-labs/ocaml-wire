// The validate of a record its window cuts answers the error View.check
// answers on those bytes, and its decode the same error, reading no byte after
// the window; the fields X and x of one record, named x and x_2, each read
// their own byte; a held record and an optional field answer what decode
// gives.

use schemas::{capture, folded, framed, sized};

fn main() {
    let buf = [2u8, 1, 0xAA, 0xBB];
    assert!(!framed::check(&buf, 0, 3).is_ok());
    match framed::validate(&buf, 0, 3) {
        Err(e) => {
            assert_eq!(e.at, 2);
            assert_eq!(e.kind, framed::Kind::UnexpectedEof { expected: 2, got: 1 });
            assert_eq!(e.field.names(), &["body"]);
        }
        Ok(()) => panic!("validate accepts the window check refuses"),
    }
    assert_eq!(framed::decode(&buf, 0, 3).err(), framed::validate(&buf, 0, 3).err());
    assert!(framed::check(&buf, 0, 4).is_ok());
    assert!(framed::validate(&buf, 0, 4).is_ok());
    let r = framed::decode(&buf, 0, 4).expect("the record in its window");
    assert_eq!((r.size, r.kind), (2, 1));
    // A window the buffer does not hold is the end of input at its offset.
    match framed::validate(&buf, 1, 4) {
        Err(e) => {
            assert_eq!(e.at, 1);
            assert_eq!(e.kind, framed::Kind::UnexpectedEof { expected: 2, got: 3 });
        }
        Ok(()) => panic!("validate accepts a window past the buffer"),
    }
    assert_eq!(framed::decode(&buf, 1, 4).err(), framed::validate(&buf, 1, 4).err());
    let buf = [1u8, 2, 3, 4];
    let v = folded::check(&buf, 0).get();
    assert_eq!((v.x(), v.x_2(), v.done(), v.done_()), (1, 2, 3, 4));
    let r = folded::decode(&buf, 0).unwrap();
    assert_eq!((r.x, r.x_2, r.done, r.done_), (1, 2, 3, 4));
    held();
    optional();
}

// A body of n >> 16 squared bytes, present unless that is 1, then a tail.
fn optional() {
    for (n, body) in [(0x0002_0000u32, Some(&[7u8; 4][..])), (0x0001_0000, None)] {
        let mut b = [7u8; 9];
        b[..4].copy_from_slice(&n.to_be_bytes());
        let r = sized::decode(&b, 0, b.len()).expect("the record");
        let c = sized::check(&b, 0, b.len());
        assert!(c.is_ok());
        let v = c.get();
        assert_eq!(v.body(), r.body);
        assert_eq!(v.body(), body);
        assert_eq!(v.tail(), 7);
    }
}

// An Ethernet frame of 54 bytes holding IPv4 and TCP: 10.0.0.1:1234 to
// 10.0.0.2:80, unfragmented.
fn held() {
    let mut b = [0u8; 54];
    b[12] = 0x08;
    b[14] = 0x45;
    b[17] = 40;
    b[18] = 0x12;
    b[19] = 0x34;
    b[20] = 0x40;
    b[22] = 64;
    b[23] = 6;
    b[26..30].copy_from_slice(&[10, 0, 0, 1]);
    b[30..34].copy_from_slice(&[10, 0, 0, 2]);
    b[34..36].copy_from_slice(&1234u16.to_be_bytes());
    b[36..38].copy_from_slice(&80u16.to_be_bytes());
    b[46] = 0x50;
    let r = capture::decode(&b, 0, b.len()).expect("the frame");
    let c = capture::check(&b, 0, b.len());
    assert!(c.is_ok());
    let v = c.get();
    assert_eq!(v.ipv4(), r.ipv4);
    assert_eq!(v.ipv6(), r.ipv6);
    assert!(v.ipv4().is_some() && v.ipv6().is_none());
    assert!(!v.sub_ipv6().is_ok());
    let i = v.sub_ipv4();
    assert!(i.is_ok());
    let i = i.get();
    let ip = r.ipv4.unwrap();
    assert_eq!((i.src(), i.dst(), i.protocol()), (ip.src, ip.dst, ip.protocol));
    assert_eq!(i.tcp(), ip.tcp);
    let t = i.sub_tcp();
    assert!(t.is_ok());
    let tcp = ip.tcp.unwrap();
    assert_eq!((t.get().src_port(), t.get().dst_port()), (tcp.src_port, tcp.dst_port));
    assert_eq!((tcp.src_port, tcp.dst_port), (1234, 80));
}
