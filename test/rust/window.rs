// A record of variable size that its window cuts: check refuses it, and
// validate, given the window check takes, answers the error View.check
// answers on those bytes, "body@2: unexpected EOF: expected 2 bytes, got 1".
// Over the whole buffer both accept it. Then the fields X and x of one
// record, named x and x_2, each read its own byte.

use schemas::{folded, framed};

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
    assert!(framed::check(&buf, 0, 4).is_ok());
    assert!(framed::validate(&buf, 0, 4).is_ok());
    // A window the buffer does not hold is the end of input at its offset.
    match framed::validate(&buf, 1, 4) {
        Err(e) => {
            assert_eq!(e.at, 1);
            assert_eq!(e.kind, framed::Kind::UnexpectedEof { expected: 2, got: 3 });
        }
        Ok(()) => panic!("validate accepts a window past the buffer"),
    }
    let buf = [1u8, 2, 3, 4];
    let v = folded::check(&buf, 0).get();
    assert_eq!((v.x(), v.x_2(), v.done(), v.done_()), (1, 2, 3, 4));
    let r = folded::decode(&buf, 0).unwrap();
    assert_eq!((r.x, r.x_2, r.done, r.done_), (1, 2, 3, 4));
}
