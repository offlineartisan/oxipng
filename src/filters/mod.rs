use std::{fmt, fmt::Display, mem::transmute};

mod strategies;
pub use strategies::FilterStrategy;

/// PNG delta filters
#[repr(u8)]
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Clone, Copy, Hash)]
pub enum RowFilter {
    None,
    Sub,
    Up,
    Average,
    Paeth,
}

impl TryFrom<u8> for RowFilter {
    type Error = ();

    fn try_from(value: u8) -> Result<Self, Self::Error> {
        if value > 4 {
            return Err(());
        }
        unsafe { transmute(value as i8) }
    }
}

impl Display for RowFilter {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(
            match self {
                Self::None => "None",
                Self::Sub => "Sub",
                Self::Up => "Up",
                Self::Average => "Average",
                Self::Paeth => "Paeth",
            },
            f,
        )
    }
}

impl RowFilter {
    pub(crate) const ALL: [Self; 5] = [Self::None, Self::Sub, Self::Up, Self::Average, Self::Paeth];

    pub(crate) fn filter_line(
        self,
        bpp: usize,
        data: &mut [u8],
        prev_line: &[u8],
        buf: &mut Vec<u8>,
        alpha_bytes: usize,
    ) {
        assert!(data.len() >= bpp);
        assert_eq!(data.len(), prev_line.len());

        if alpha_bytes != 0 {
            self.optimize_alpha(bpp, data, prev_line, bpp - alpha_bytes);
        }

        buf.reserve(data.len() + 1);
        buf.push(self as u8);
        match self {
            Self::None => {
                buf.extend_from_slice(data);
            }
            Self::Sub => {
                buf.extend_from_slice(&data[0..bpp]);
                buf.extend(
                    data.iter()
                        .skip(bpp)
                        .zip(data.iter())
                        .map(|(cur, last)| cur.wrapping_sub(*last)),
                );
            }
            Self::Up => {
                buf.extend(
                    data.iter()
                        .zip(prev_line.iter())
                        .map(|(cur, last)| cur.wrapping_sub(*last)),
                );
            }
            Self::Average => {
                filter_average(bpp, data, prev_line, extend_zeroed(buf, data.len()));
            }
            Self::Paeth => {
                filter_paeth(bpp, data, prev_line, extend_zeroed(buf, data.len()));
            }
        }
    }

    // Optimize fully transparent pixels of a scanline such that they will be zeroed when filtered
    fn optimize_alpha(self, bpp: usize, data: &mut [u8], prev_line: &[u8], color_bytes: usize) {
        if self == Self::None {
            // Assume transparent pixels already set to 0
            return;
        }

        let mut pixels: Vec<_> = data.chunks_exact_mut(bpp).collect();
        let prev_pixels: Vec<_> = prev_line.chunks_exact(bpp).collect();
        for i in 0..pixels.len() {
            if pixels[i].iter().skip(color_bytes).all(|b| *b == 0) {
                // If the first pixel in the row is transparent, find the next non-transparent pixel and pretend
                // it is the previous one. This can help improve effectiveness of the Sub and Paeth filters.
                let prev = match i {
                    0 => pixels
                        .iter()
                        .position(|px| px.iter().skip(color_bytes).any(|b| *b != 0))
                        .unwrap_or(i),
                    _ => i - 1,
                };

                // These assertions help eliminate a few bounds checks in the slice accesses below
                assert!(prev < pixels.len());
                assert!(i < prev_pixels.len());

                match self {
                    Self::None => unreachable!(),
                    Self::Sub => {
                        // The code below is roughly equivalent to pixels[i][0..color_bytes].copy_from_slice(&pixels[prev][0..color_bytes]),
                        // if such a thing was possible to do without violating Rust aliasing rules. See:
                        // https://users.rust-lang.org/t/problem-borrowing-two-elements-of-vec-mutably/21446/2

                        if prev < i {
                            let (pixels_head, pixels_tail) = pixels.split_at_mut(prev + 1);
                            pixels_tail[i - prev - 1][0..color_bytes]
                                .copy_from_slice(&pixels_head[prev][0..color_bytes]);
                        } else if prev > i {
                            let (pixels_head, pixels_tail) = pixels.split_at_mut(i + 1);
                            pixels_head[i][0..color_bytes]
                                .copy_from_slice(&pixels_tail[prev - i - 1][0..color_bytes]);
                        } else {
                            // If prev == i, we'd be copying the pixels onto themselves, which is useless
                        }
                    }
                    Self::Up => {
                        pixels[i][0..color_bytes].copy_from_slice(&prev_pixels[i][0..color_bytes]);
                    }
                    Self::Average => {
                        for j in 0..color_bytes {
                            pixels[i][j] = match i {
                                0 => prev_pixels[i][j] >> 1,
                                _ => {
                                    ((u16::from(pixels[i - 1][j]) + u16::from(prev_pixels[i][j]))
                                        >> 1) as u8
                                }
                            };
                        }
                    }
                    Self::Paeth => {
                        for j in 0..color_bytes {
                            pixels[i][j] = match i {
                                0 => pixels[prev][j].min(prev_pixels[i][j]),
                                _ => paeth_predictor(
                                    pixels[i - 1][j],
                                    prev_pixels[i][j],
                                    prev_pixels[i - 1][j],
                                ),
                            };
                        }
                    }
                }
            }
        }
    }

    pub(crate) fn unfilter_line(
        self,
        bpp: usize,
        data: &[u8],
        prev_line: &[u8],
        buf: &mut Vec<u8>,
    ) {
        assert!(data.len() >= bpp);
        assert_eq!(data.len(), prev_line.len());
        let offset = buf.len();
        buf.reserve(data.len());
        match self {
            Self::None => {
                buf.extend_from_slice(data);
            }
            Self::Sub => {
                buf.extend_from_slice(&data[0..bpp]);
                for i in bpp..data.len() {
                    let left = buf[offset + i - bpp];
                    buf.push(data[i].wrapping_add(left));
                }
            }
            Self::Up => {
                buf.extend(
                    data.iter()
                        .zip(prev_line)
                        .map(|(&cur, &last)| cur.wrapping_add(last)),
                );
            }
            Self::Average => {
                for (cur, &up) in data.iter().take(bpp).zip(prev_line.iter().take(bpp)) {
                    buf.push(cur.wrapping_add(up >> 1));
                }
                for i in bpp..data.len() {
                    let left = buf[offset + i - bpp];
                    let up = prev_line[i];
                    buf.push(data[i].wrapping_add(((u16::from(left) + u16::from(up)) >> 1) as u8));
                }
            }
            Self::Paeth => {
                for (cur, &up) in data.iter().take(bpp).zip(prev_line.iter().take(bpp)) {
                    buf.push(cur.wrapping_add(up));
                }
                for i in bpp..data.len() {
                    let left = buf[offset + i - bpp];
                    let up = prev_line[i];
                    let left_up = prev_line[i - bpp];
                    buf.push(data[i].wrapping_add(paeth_predictor(left, up, left_up)));
                }
            }
        }
    }
}

/// Append `len` zeroed bytes to `buf` and return them for a filter to overwrite.
#[inline]
fn extend_zeroed(buf: &mut Vec<u8>, len: usize) -> &mut [u8] {
    let start = buf.len();
    buf.resize(start + len, 0);
    &mut buf[start..]
}

#[inline(always)]
fn filter_average_inner(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    for ((o, &cur), &up) in out[..bpp]
        .iter_mut()
        .zip(&data[..bpp])
        .zip(&prev_line[..bpp])
    {
        *o = cur.wrapping_sub(up >> 1);
    }
    // Exact floor((left + up) / 2) = (left & up) + ((left ^ up) >> 1) without widening.
    for (((o, &cur), &left), &up) in out[bpp..]
        .iter_mut()
        .zip(&data[bpp..])
        .zip(data)
        .zip(&prev_line[bpp..])
    {
        let avg = (left & up) + ((left ^ up) >> 1);
        *o = cur.wrapping_sub(avg);
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
fn filter_average_avx2(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    filter_average_inner(bpp, data, prev_line, out);
}

#[inline]
fn filter_average(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    #[cfg(target_arch = "x86_64")]
    if std::arch::is_x86_feature_detected!("avx2") {
        // SAFETY: AVX2 availability was checked immediately above.
        unsafe { filter_average_avx2(bpp, data, prev_line, out) };
        return;
    }
    filter_average_inner(bpp, data, prev_line, out);
}

#[inline(always)]
fn filter_paeth_inner(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    for ((o, &cur), &up) in out[..bpp]
        .iter_mut()
        .zip(&data[..bpp])
        .zip(&prev_line[..bpp])
    {
        *o = cur.wrapping_sub(up);
    }
    for ((((o, &cur), &left), &up), &left_up) in out[bpp..]
        .iter_mut()
        .zip(&data[bpp..])
        .zip(data)
        .zip(&prev_line[bpp..])
        .zip(prev_line)
    {
        *o = cur.wrapping_sub(paeth_predictor(left, up, left_up));
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
fn filter_paeth_avx2(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    filter_paeth_inner(bpp, data, prev_line, out);
}

#[inline]
fn filter_paeth(bpp: usize, data: &[u8], prev_line: &[u8], out: &mut [u8]) {
    #[cfg(target_arch = "x86_64")]
    if std::arch::is_x86_feature_detected!("avx2") {
        // SAFETY: AVX2 availability was checked immediately above.
        unsafe { filter_paeth_avx2(bpp, data, prev_line, out) };
        return;
    }
    filter_paeth_inner(bpp, data, prev_line, out);
}

// Branchless i16 Paeth predictor matching RFC 2083 §9.4:
// p = a + b - c => p - a = b - c, p - b = a - c, p - c = (b - c) + (a - c).
// All intermediates lie in [-510, 510], well within i16, and pa <= pb && pa <= pc <=> pa <= min(pb, pc).
#[inline(always)]
const fn paeth_predictor(a: u8, b: u8, c: u8) -> u8 {
    let a = a as i16;
    let b = b as i16;
    let c = c as i16;
    let bc = b - c;
    let ac = a - c;
    let pa = bc.abs();
    let pb = ac.abs();
    let pc = (bc + ac).abs();
    let bc_sel = if pb <= pc { b } else { c };
    let min_bc = if pb < pc { pb } else { pc };
    (if pa <= min_bc { a } else { bc_sel }) as u8
}

#[cfg(test)]
mod tests {
    use super::*;

    fn paeth_ref(a: u8, b: u8, c: u8) -> u8 {
        let p = i32::from(a) + i32::from(b) - i32::from(c);
        let pa = (p - i32::from(a)).abs();
        let pb = (p - i32::from(b)).abs();
        let pc = (p - i32::from(c)).abs();
        if pa <= pb && pa <= pc {
            a
        } else if pb <= pc {
            b
        } else {
            c
        }
    }

    fn filter_ref(filter: RowFilter, bpp: usize, data: &[u8], prev: &[u8]) -> Vec<u8> {
        let mut out = Vec::with_capacity(data.len() + 1);
        out.push(filter as u8);
        match filter {
            RowFilter::None => out.extend_from_slice(data),
            RowFilter::Sub => {
                out.extend_from_slice(&data[..bpp]);
                for i in bpp..data.len() {
                    out.push(data[i].wrapping_sub(data[i - bpp]));
                }
            }
            RowFilter::Up => {
                for (&c, &u) in data.iter().zip(prev) {
                    out.push(c.wrapping_sub(u));
                }
            }
            RowFilter::Average => {
                for (&c, &u) in data.iter().zip(prev).take(bpp) {
                    out.push(c.wrapping_sub(u >> 1));
                }
                for i in bpp..data.len() {
                    let avg = ((u16::from(data[i - bpp]) + u16::from(prev[i])) >> 1) as u8;
                    out.push(data[i].wrapping_sub(avg));
                }
            }
            RowFilter::Paeth => {
                for (&c, &u) in data.iter().zip(prev).take(bpp) {
                    out.push(c.wrapping_sub(u));
                }
                for i in bpp..data.len() {
                    out.push(data[i].wrapping_sub(paeth_ref(
                        data[i - bpp],
                        prev[i],
                        prev[i - bpp],
                    )));
                }
            }
        }
        out
    }

    #[test]
    fn paeth_predictor_matches_rfc2083_boundaries() {
        let vals = [0_u8, 1, 2, 63, 64, 127, 128, 129, 191, 254, 255];
        for &a in &vals {
            for &b in &vals {
                for &c in &vals {
                    assert_eq!(
                        paeth_predictor(a, b, c),
                        paeth_ref(a, b, c),
                        "({a},{b},{c})"
                    );
                }
            }
        }
    }

    #[test]
    fn filter_line_matches_reference_across_bpp_and_widths() {
        let mut seed: u64 = 0x1234_5678_9abc_def1;
        let mut next = || -> u8 {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
            (seed >> 56) as u8
        };
        for bpp in [1_usize, 2, 3, 4, 6, 8] {
            for extra in [0_usize, 1, 2, 7, 15, 16, 17, 31, 32, 33, 63, 64, 65] {
                let len = bpp + extra;
                let data: Vec<u8> = (0..len).map(|_| next()).collect();
                let prev: Vec<u8> = (0..len).map(|_| next()).collect();
                for filter in RowFilter::ALL {
                    let expected = filter_ref(filter, bpp, &data, &prev);
                    // Start with a non-empty buffer to check that output is appended.
                    let mut out = vec![0xA5_u8; 3];
                    filter.filter_line(bpp, &mut data.clone(), &prev, &mut out, 0);
                    assert_eq!(out[..3], [0xA5; 3]);
                    assert_eq!(out[3..], expected, "filter={filter} bpp={bpp} len={len}");

                    // Also exercise the portable fallback directly so non-AVX2 code is tested on AVX2 hosts.
                    let mut fallback = vec![0x5A_u8; len];
                    match filter {
                        RowFilter::Average => {
                            filter_average_inner(bpp, &data, &prev, &mut fallback);
                        }
                        RowFilter::Paeth => filter_paeth_inner(bpp, &data, &prev, &mut fallback),
                        _ => continue,
                    }
                    assert_eq!(
                        fallback,
                        expected[1..],
                        "fallback filter={filter} bpp={bpp} len={len}"
                    );
                }
            }
        }
    }
}
