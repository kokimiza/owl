//! 帯域の上限と、上限を待つ列（設計書 9.11.5）。

use std::collections::VecDeque;
use std::time::Duration;

/// 帯域の上限（トークンバケット）。原本とオブジェクト転送で別々に持つ。
#[derive(Debug)]
pub struct RateLimiter {
    rate: u64,
    tokens: u64,
    last: Duration,
}

impl RateLimiter {
    /// 1 秒あたりの上限で作る。最初は 1 秒分まで溜まっている。
    #[must_use]
    pub const fn new(bytes_per_sec: u64) -> Self {
        Self {
            rate: bytes_per_sec,
            tokens: bytes_per_sec,
            last: Duration::ZERO,
        }
    }

    /// `now`（起動からの経過）で `bytes` を送れるか。送れるなら消費する。
    /// 1 秒分より大きいものは、1 秒分が溜まれば送れる（永久に送れないものを作らない）。
    pub fn allow(&mut self, now: Duration, bytes: u64) -> bool {
        let elapsed = now.saturating_sub(self.last).as_micros();
        let refill = u64::try_from(elapsed * u128::from(self.rate) / 1_000_000).unwrap_or(u64::MAX);
        // 1 バイトにも満たない経過は、次の回に数える（細かく呼ばれても目減りしない）
        if refill > 0 {
            self.last = now;
            self.tokens = self.tokens.saturating_add(refill).min(self.rate);
        }
        let cost = self.cost(bytes);
        if cost <= self.tokens {
            self.tokens -= cost;
            true
        } else {
            false
        }
    }

    /// 次に送れるまでの待ち。
    #[must_use]
    pub fn wait(&self, bytes: u64) -> Duration {
        let short = self.cost(bytes).saturating_sub(self.tokens);
        if short == 0 {
            Duration::ZERO
        } else {
            Duration::from_millis(short * 1000 / self.rate + 1)
        }
    }

    fn cost(&self, bytes: u64) -> u64 {
        bytes.min(self.rate)
    }
}

/// 帯域の上限に従って順に送る列。上限を超えた分は捨てずに待たせる（捨てると、次の照合まで届かない）。
#[derive(Debug)]
pub struct Paced<T> {
    limiter: RateLimiter,
    waiting: VecDeque<(u64, T)>,
}

impl<T> Paced<T> {
    /// 1 秒あたりの上限で作る。
    #[must_use]
    pub const fn new(bytes_per_sec: u64) -> Self {
        Self {
            limiter: RateLimiter::new(bytes_per_sec),
            waiting: VecDeque::new(),
        }
    }

    /// 列に加える。`first` なら待っているものより先に送る。
    pub fn push(&mut self, bytes: usize, item: T, first: bool) {
        let entry = (u64::try_from(bytes).unwrap_or(u64::MAX), item);
        if first {
            self.waiting.push_front(entry);
        } else {
            self.waiting.push_back(entry);
        }
    }

    /// いま送れる先頭を取り出す。上限に達していれば `None`。
    pub fn pop(&mut self, now: Duration) -> Option<T> {
        let bytes = self.waiting.front()?.0;
        if self.limiter.allow(now, bytes) {
            self.waiting.pop_front().map(|(_, item)| item)
        } else {
            None
        }
    }

    /// 先頭を送れるまでの待ち。待っているものがなければ `None`。
    #[must_use]
    pub fn wait(&self) -> Option<Duration> {
        self.waiting
            .front()
            .map(|(bytes, _)| self.limiter.wait(*bytes))
    }
}
