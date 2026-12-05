// A record of variable size that its window cuts: check refuses it, and
// validate, given the window check takes, answers the error View.check
// answers on those bytes, "body@2: unexpected EOF: expected 2 bytes, got 1".
// Over the whole buffer both accept it.

use schemas::framed;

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
}
