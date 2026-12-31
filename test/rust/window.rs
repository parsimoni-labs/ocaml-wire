// The validate of a record its window cuts answers the error View.check
// answers on those bytes, and its decode the same error, reading no byte after
// the window; the fields X and x of one record, named x and x_2, each read
// their own byte; a held record and an optional field answer what decode
// gives.

use schemas::{capture, cases_all, folded, framed, late, sized};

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
    defaults();
}

// The folds of cases with a default, which carries the tag it read, after a
// field of variable size: the answers test/ocaml/test_framed.ml has
// View.iter and View.fold give.
fn defaults() {
    let buf: &[u8] = &[
        1, 1, 0x12, 0x34, 0, 7, 9, 0x55, 2, 2, 7, 0x03, 0xe7, 1, 1, 2, 0xbe, 0xef, 0x55, 9, 3,
        0, 0, 0xde, 0xad, 0xbe, 0xef, 0x55, 1, 0x80, 5, 1, 0, 3, 1, 0x55,
    ];
    let seen = cases_all::fold(buf, cases_all::Records::BackToBack, Vec::new(), None, |mut acc, body, mode, extra| {
        let body = match body {
            cases_all::body::View::Case1(v) => format!("Case_1 {}", v),
            cases_all::body::View::Case2(p) => format!("Case_2 ({}, {})", p.x(), p.y()),
            cases_all::body::View::Case3 => "Case_3".to_string(),
            cases_all::body::View::Default(t, v) => format!("Default ({}, {})", t, v),
        };
        let mode = match mode {
            cases_all::mode::View::Off(v) => format!("Off {}", v),
            cases_all::mode::View::On(v) => format!("On {}", v),
        };
        let extra = match extra {
            cases_all::extra::View::Case1(v) => format!("Case_1 {}", v),
            cases_all::extra::View::Case2(v) => format!("Case_2 {}", v),
            cases_all::extra::View::Default(t, v) => format!("Default ({}, {})", t, v),
        };
        acc.push(format!("{}, {}, {}", body, mode, extra));
        acc
    });
    assert_eq!(
        seen.expect("the cases records"),
        [
            "Case_1 4660, Off 7, Case_1 9",
            "Case_2 (7, 999), On 258, Case_2 48879",
            "Case_3, Off 0, Default (9, 3735928559)",
            "Default (128, 5), On 3, Case_1 1",
        ]
    );
    let buf: &[u8] = &[
        1, b'a', 1, 0x12, 0x34, 5, 11, 3, b'x', b'y', b'z', 2, 7, 0x03, 0xe7, 1, 2, 12, 0, 3,
        b'p', b'q', 0, 9, 13, 2, b'm', b'n', 0x80, 5, 0xbe, 0xef, 14, 1, b'b', 9, 6, 7, 15,
    ];
    let late = |buf: &[u8]| {
        late::fold(buf, late::Records::BackToBack, Vec::new(), None, |mut acc, body, extra, last| {
            let body = match body {
                late::body::View::Case1(v) => format!("Case_1 {}", v),
                late::body::View::Case2(p) => format!("Case_2 ({}, {})", p.x(), p.y()),
                late::body::View::Case3(s) => format!("Case_3 {}", core::str::from_utf8(s).unwrap()),
                late::body::View::Default(t, v) => format!("Default ({}, {})", t, v),
            };
            let extra = match extra {
                late::extra::View::Case1(v) => format!("Case_1 {}", v),
                late::extra::View::Default(t, v) => format!("Default ({}, {})", t, v),
            };
            acc.push(format!("{}, {}, {}", body, extra, last));
            acc
        })
    };
    assert_eq!(
        late(buf).expect("the late records"),
        [
            "Case_1 4660, Case_1 5, 11",
            "Case_2 (7, 999), Default (3, 258), 12",
            "Case_3 pq, Default (0, 9), 13",
            "Default (128, 5), Default (2, 48879), 14",
            "Default (9, 6), Case_1 7, 15",
        ]
    );
    // The last record cut short: the four before it, and the end of input.
    match late(&buf[..buf.len() - 3]) {
        Err((e, acc)) => {
            assert_eq!(acc.len(), 4);
            assert!(matches!(e.kind, late::Kind::UnexpectedEof { .. }));
        }
        Ok(_) => panic!("the fold accepts a record cut short"),
    }
    // A frame the buffer does not hold is the end of input at its offset, with
    // the bytes the buffer holds from there, as validate answers for a window
    // and as the fold of the OCaml module answers (test/ocaml/test_scan.ml).
    let past = [0usize];
    let lens = [buf.len() + 1];
    match late::fold(buf, late::Records::Frames(&past, &lens), 0usize, None, |n, _, _, _| n + 1) {
        Err((e, n)) => {
            assert_eq!((e.at, n), (0, 0));
            assert!(matches!(e.kind, late::Kind::UnexpectedEof { got, .. } if got == buf.len()));
        }
        Ok(_) => panic!("the fold accepts a frame past the buffer"),
    }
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
