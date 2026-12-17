//! The market-data handler of `bench/itch` (`Itch_workload`) in Rust: the
//! order book, the stocks of the day and the ring of OUCH orders, the same
//! columns, hash and probing as the OCaml rows', and the handler of each
//! row: one over the ITCH module `Wire_rust` generates (`for_each`, which
//! hands each message's case, and its accessors), one over the `itchy`
//! crate's `MessageStream`. Both write an OUCH 4.2 Enter Order through the OUCH
//! module `Wire_rust` generates, as no released crate writes OUCH 4.2.

use crate::itch;
use crate::ouch;
use std::time::Instant;

// {1 The order book}
//
// An open-addressing table of the resting orders, linear probing from the
// multiplicative hash of the order reference, a deletion shifting back the
// orders of its probe run: `Itch_workload`'s book.

const BITS: u32 = 17;
const CAPACITY: usize = 1 << BITS;
const MASK: usize = CAPACITY - 1;

pub struct Book {
    keys: Vec<u64>,
    used: Vec<u8>,
    side: Vec<u8>,
    price: Vec<u32>,
    shares: Vec<u32>,
    locate: Vec<u16>,
    live: usize,
}

fn home(k: u64) -> usize {
    (k.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> (64 - BITS)) as usize
}

impl Book {
    fn new() -> Book {
        Book {
            keys: vec![0; CAPACITY],
            used: vec![0; CAPACITY],
            side: vec![0; CAPACITY],
            price: vec![0; CAPACITY],
            shares: vec![0; CAPACITY],
            locate: vec![0; CAPACITY],
            live: 0,
        }
    }

    fn find(&self, k: u64) -> Option<usize> {
        let mut s = home(k);
        while self.used[s] != 0 && self.keys[s] != k {
            s = (s + 1) & MASK;
        }
        if self.used[s] != 0 {
            Some(s)
        } else {
            None
        }
    }

    // Rests the order `k`, or is false when the book is three quarters full.
    fn add(&mut self, k: u64, side: u8, price: u32, shares: u32, locate: u16) -> bool {
        if 4 * self.live >= 3 * CAPACITY {
            return false;
        }
        let mut s = home(k);
        while self.used[s] != 0 {
            s = (s + 1) & MASK;
        }
        self.keys[s] = k;
        self.used[s] = 1;
        self.side[s] = side;
        self.price[s] = price;
        self.shares[s] = shares;
        self.locate[s] = locate;
        self.live += 1;
        true
    }

    fn delete(&mut self, s: usize) {
        let mut hole = s;
        let mut j = (s + 1) & MASK;
        while self.used[j] != 0 {
            let h = home(self.keys[j]);
            // The order at `j` stays unless its home lies cyclically outside
            // (hole, j].
            let stays = if hole <= j { hole < h && h <= j } else { hole < h || h <= j };
            if !stays {
                self.keys[hole] = self.keys[j];
                self.side[hole] = self.side[j];
                self.price[hole] = self.price[j];
                self.shares[hole] = self.shares[j];
                self.locate[hole] = self.locate[j];
                hole = j;
            }
            j = (j + 1) & MASK;
        }
        self.used[hole] = 0;
        self.live -= 1;
    }

    fn reduce(&mut self, s: usize, n: u32) {
        let left = self.shares[s] as i64 - n as i64;
        if left <= 0 {
            self.delete(s)
        } else {
            self.shares[s] = left as u32
        }
    }
}

// {1 The handler}

const RING: usize = 4096;

pub struct Handler {
    book: Book,
    stocks: Vec<[u8; 8]>,
    watched: Vec<bool>,
    out: Vec<u8>,
    orders: usize,
    messages: usize,
    events: usize,
    trades: usize,
    volume: u64,
}

fn opposite(side: u8) -> u8 {
    if side == b'B' {
        b'S'
    } else {
        b'B'
    }
}

impl Handler {
    pub fn new() -> Handler {
        Handler {
            book: Book::new(),
            stocks: vec![[b' '; 8]; 65536],
            watched: vec![false; 65536],
            out: vec![0; RING * ouch::FIXED_SIZE],
            orders: 0,
            messages: 0,
            events: 0,
            trades: 0,
            volume: 0,
        }
    }

    fn reset(&mut self) {
        self.book.used.fill(0);
        self.book.live = 0;
        self.orders = 0;
        self.messages = 0;
        self.events = 0;
        self.trades = 0;
        self.volume = 0;
    }

    fn stock_directory(&mut self, locate: u16, stock: &[u8; 8]) {
        self.stocks[locate as usize] = *stock;
        self.watched[locate as usize] = locate & 7 == 0;
    }

    fn trade(&mut self, shares: u32) {
        self.trades += 1;
        self.volume += shares as u64;
    }

    // The order token of the next order: its number in the day, in 14
    // decimal digits.
    fn token(&self) -> [u8; 14] {
        let mut b = [b'0'; 14];
        let mut n = self.orders;
        for c in b.iter_mut().rev() {
            *c = b'0' + (n % 10) as u8;
            n /= 10;
        }
        b
    }

    // An OUCH Enter Order on the other side of the order in slot `s`, for
    // the shares executed, written at the next place of the ring.
    fn send(&mut self, s: usize, shares: u32, price: u32) -> bool {
        let r = ouch::Record {
            message_type: b'O',
            order_token: self.token(),
            side: opposite(self.book.side[s]),
            shares,
            stock: self.stocks[self.book.locate[s] as usize],
            price,
            time_in_force: 0,
            firm: *b"WIRE",
            display: b'Y',
            capacity: b'P',
            intermarket_sweep: b'N',
            minimum_quantity: 0,
            cross_type: b'N',
            customer_type: b'N',
        };
        let off = self.orders % RING * ouch::FIXED_SIZE;
        self.orders += 1;
        ouch::encode(&r, &mut self.out, off).is_ok()
    }

    fn executed(&mut self, k: u64, shares: u32, price: Option<u32>) -> bool {
        let Some(s) = self.book.find(k) else { return true };
        let price = price.unwrap_or(self.book.price[s]);
        if self.watched[self.book.locate[s] as usize] && !self.send(s, shares, price) {
            return false;
        }
        self.book.reduce(s, shares);
        true
    }

    fn cancel(&mut self, k: u64, shares: u32) {
        if let Some(s) = self.book.find(k) {
            self.book.reduce(s, shares)
        }
    }

    fn delete(&mut self, k: u64) {
        if let Some(s) = self.book.find(k) {
            self.book.delete(s)
        }
    }

    fn replace(&mut self, old: u64, new: u64, shares: u32, price: u32) -> bool {
        let Some(s) = self.book.find(old) else { return true };
        let side = self.book.side[s];
        let locate = self.book.locate[s];
        self.book.delete(s);
        self.book.add(new, side, price, shares, locate)
    }
}

// FNV-1a modulo 2^63, as `Itch_workload.pp` hashes.
const FNV_INIT: u64 = 0x4bf29ce484222325;
const MASK63: u64 = (1 << 63) - 1;

fn hash_int(state: u64, v: u64) -> u64 {
    (state ^ v).wrapping_mul(0x100000001B3) & MASK63
}

// The counts of the day and the hashes of the book, slot by slot, and of the
// ring of orders, printed as `Itch_workload.pp` prints them.
impl std::fmt::Display for Handler {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let b = &self.book;
        let mut h = FNV_INIT;
        for s in 0..CAPACITY {
            if b.used[s] != 0 {
                h = hash_int(h, b.keys[s] & MASK63);
                h = hash_int(h, b.side[s] as u64);
                h = hash_int(h, b.price[s] as u64);
                h = hash_int(h, b.shares[s] as u64);
                h = hash_int(h, b.locate[s] as u64);
            }
        }
        let mut o = FNV_INIT;
        for &c in &self.out {
            o = hash_int(o, c as u64);
        }
        write!(
            f,
            "messages={} events={} live={} book={h:016x} orders={} out={o:016x} trades={} volume={}",
            self.messages, self.events, b.live, self.orders, self.trades, self.volume
        )
    }
}

// {1 The rows}
//
// A pass empties the handler, then handles each message of the stream and
// counts those it handles; a stamped pass also reads the clock around the
// handling of each message, its check outside, up to the length of
// `samples`, and answers how many it stamped.

// The generated module: its `for_each` hands each message's case to
// `wire_rust_message`.
pub fn wire_rust(h: &mut Handler, buf: &[u8]) {
    h.reset();
    let _ = itch::for_each(buf, itch::Records::BackToBack, None, |body| {
        if wire_rust_message(h, body) {
            h.messages += 1
        }
    });
}

pub fn wire_rust_stamped(h: &mut Handler, samples: &mut [u64], buf: &[u8]) -> usize {
    h.reset();
    let mut i = 0;
    let _ = itch::for_each(buf, itch::Records::BackToBack, None, |body| {
        if i < samples.len() {
            let t0 = Instant::now();
            if wire_rust_message(h, body) {
                h.messages += 1
            }
            samples[i] = t0.elapsed().as_nanos() as u64;
            i += 1;
        } else if wire_rust_message(h, body) {
            h.messages += 1
        }
    });
    i
}

// The crate: a `MessageStream` over the bytes, as its docs read a file, each
// message handed to `step_itchy`; a message the stream refuses or the
// handler does not handle ends the pass.
pub fn itchy(h: &mut Handler, buf: &[u8]) {
    h.reset();
    let mut stream = itchy::MessageStream::from_reader(buf);
    while let Some(Ok(m)) = stream.next() {
        if !step_itchy(h, &m) {
            break;
        }
        h.messages += 1
    }
}

pub fn itchy_stamped(h: &mut Handler, samples: &mut [u64], buf: &[u8]) -> usize {
    h.reset();
    let mut i = 0;
    for m in itchy::MessageStream::from_reader(buf) {
        let Ok(m) = m else { break };
        if i == samples.len() {
            break;
        }
        let t0 = Instant::now();
        let handled = step_itchy(h, &m);
        samples[i] = t0.elapsed().as_nanos() as u64;
        i += 1;
        if !handled {
            break;
        }
        h.messages += 1
    }
    i
}

// The case of a message, through the accessors of its view in the generated
// module; false where it is not handled.
pub fn wire_rust_message(h: &mut Handler, body: itch::body::View) -> bool {
    use itch::body::View;
    match body {
        View::AddOrder(r) => h.book.add(r.order_ref(), r.side(), r.price(), r.shares(), r.stock_locate()),
        View::AddOrderMpid(r) => h.book.add(r.order_ref(), r.side(), r.price(), r.shares(), r.stock_locate()),
        View::OrderExecuted(r) => h.executed(r.order_ref(), r.executed_shares(), None),
        View::OrderExecutedPrice(r) => h.executed(r.order_ref(), r.executed_shares(), Some(r.execution_price())),
        View::OrderCancel(r) => {
            h.cancel(r.order_ref(), r.cancelled_shares());
            true
        }
        View::OrderDelete(r) => {
            h.delete(r.order_ref());
            true
        }
        View::OrderReplace(r) => h.replace(r.original_order_ref(), r.new_order_ref(), r.shares(), r.price()),
        View::Trade(r) => {
            h.trade(r.shares());
            true
        }
        View::StockDirectory(r) => {
            h.stock_directory(r.stock_locate(), r.stock());
            true
        }
        View::SystemEvent(_) => {
            h.events += 1;
            true
        }
        View::Default(_) => true,
    }
}

// A message the `itchy` crate's `MessageStream` parsed.
pub fn step_itchy(h: &mut Handler, m: &itchy::Message) -> bool {
    use itchy::{Body, Side};
    let side = |s: Side| match s {
        Side::Buy => b'B',
        Side::Sell => b'S',
    };
    match &m.body {
        Body::AddOrder(a) => h.book.add(a.reference, side(a.side), a.price.raw(), a.shares, m.stock_locate),
        Body::OrderExecuted { reference, executed, .. } => h.executed(*reference, *executed, None),
        Body::OrderExecutedWithPrice { reference, executed, price, .. } => h.executed(*reference, *executed, Some(price.raw())),
        Body::OrderCancelled { reference, cancelled } => {
            h.cancel(*reference, *cancelled);
            true
        }
        Body::DeleteOrder { reference } => {
            h.delete(*reference);
            true
        }
        Body::ReplaceOrder(r) => h.replace(r.old_reference, r.new_reference, r.shares, r.price.raw()),
        Body::NonCrossTrade(t) => {
            h.trade(t.shares);
            true
        }
        Body::StockDirectory(d) => match <&[u8; 8]>::try_from(d.stock.as_bytes()) {
            Ok(stock) => {
                h.stock_directory(m.stock_locate, stock);
                true
            }
            Err(_) => false,
        },
        Body::SystemEvent { .. } => {
            h.events += 1;
            true
        }
        _ => true,
    }
}
