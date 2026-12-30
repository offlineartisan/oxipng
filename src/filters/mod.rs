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
                buf.extend(
                    data.iter()
                        .zip(prev_line.iter())
                        .take(bpp)
                        .map(|(cur, &up)| cur.wrapping_sub(up >> 1)),
                );
                buf.extend(data.iter().enumerate().skip(bpp).map(|(i, &cur)| {
                    let left = data[i - bpp];
                    let up = prev_line[i];
                    cur.wrapping_sub(((u16::from(left) + u16::from(up)) >> 1) as u8)
                }));
            }
            Self::Paeth => {
                buf.extend(
                    data.iter()
                        .zip(prev_line.iter())
                        .take(bpp)
                        .map(|(cur, &up)| cur.wrapping_sub(up)),
                );
                buf.extend(data.iter().enumerate().skip(bpp).map(|(i, &cur)| {
                    let left = data[i - bpp];
                    let up = prev_line[i];
                    let left_up = prev_line[i - bpp];
                    cur.wrapping_sub(paeth_predictor(left, up, left_up))
                }));
            }
        }
    }

    // Optimize fully transparent pixels of a scanline such that they will be zeroed when filtered
    fn optimize_alpha(self, bpp: usize, data: &mut [u8], prev_line: &[u8], color_bytes: usize) {
        if self == Self::None {
            // Assume transparent pixels already set to 0
            return;
        }
        match (bpp, color_bytes) {
            (2, 1) => self.optimize_alpha_const::<2, 1>(data, prev_line),
            (4, 2) => self.optimize_alpha_const::<4, 2>(data, prev_line),
            (4, 3) => self.optimize_alpha_const::<4, 3>(data, prev_line),
            (8, 6) => self.optimize_alpha_const::<8, 6>(data, prev_line),
            _ => self.optimize_alpha_generic(bpp, data, prev_line, color_bytes),
        }
    }

    fn optimize_alpha_const<const BPP: usize, const CB: usize>(
        self,
        data: &mut [u8],
        prev_line: &[u8],
    ) {
        #[inline(always)]
        fn is_transparent<const BPP: usize, const CB: usize>(px: &[u8; BPP]) -> bool {
            px[CB..].iter().all(|&b| b == 0)
        }

        let (pixels, _) = data.as_chunks_mut::<BPP>();
        let (prev_pixels, _) = prev_line.as_chunks::<BPP>();
        if pixels.is_empty() {
            return;
        }
        assert!(pixels.len() <= prev_pixels.len());

        match self {
            Self::None => unreachable!(),
            Self::Sub => {
                let mut left = pixels[0];
                if is_transparent::<BPP, CB>(&left)
                    && let Some(prev) = pixels.iter().position(|px| !is_transparent::<BPP, CB>(px))
                {
                    let src = pixels[prev];
                    left[..CB].copy_from_slice(&src[..CB]);
                    pixels[0] = left;
                }
                // Keep `left` in a register across iterations to avoid store-to-load forwarding stalls.
                for px in &mut pixels[1..] {
                    if is_transparent::<BPP, CB>(px) {
                        let mut out = *px;
                        out[..CB].copy_from_slice(&left[..CB]);
                        *px = out;
                    } else {
                        left = *px;
                    }
                }
            }
            Self::Up => {
                Self::optimize_alpha_up_const::<BPP, CB>(pixels, prev_pixels);
            }
            Self::Average => {
                let mut left = pixels[0];
                if is_transparent::<BPP, CB>(&left) {
                    let up = prev_pixels[0];
                    for j in 0..CB {
                        left[j] = up[j] >> 1;
                    }
                    pixels[0] = left;
                }
                for (px, up) in pixels[1..].iter_mut().zip(&prev_pixels[1..]) {
                    if is_transparent::<BPP, CB>(px) {
                        let mut out = *px;
                        for j in 0..CB {
                            out[j] = ((u16::from(left[j]) + u16::from(up[j])) >> 1) as u8;
                        }
                        *px = out;
                        left = out;
                    } else {
                        left = *px;
                    }
                }
            }
            Self::Paeth => {
                let mut left = pixels[0];
                let mut left_up = prev_pixels[0];
                if is_transparent::<BPP, CB>(&left) {
                    let prev = pixels
                        .iter()
                        .position(|px| !is_transparent::<BPP, CB>(px))
                        .unwrap_or(0);
                    let src = pixels[prev];
                    for j in 0..CB {
                        left[j] = src[j].min(left_up[j]);
                    }
                    pixels[0] = left;
                }
                for (px, &up) in pixels[1..].iter_mut().zip(&prev_pixels[1..]) {
                    if is_transparent::<BPP, CB>(px) {
                        let mut out = *px;
                        for j in 0..CB {
                            out[j] = paeth_predictor(left[j], up[j], left_up[j]);
                        }
                        *px = out;
                        left = out;
                    } else {
                        left = *px;
                    }
                    left_up = up;
                }
            }
        }
    }

    fn optimize_alpha_generic(
        self,
        bpp: usize,
        data: &mut [u8],
        prev_line: &[u8],
        color_bytes: usize,
    ) {
        let num_pixels = data.len() / bpp;
        if num_pixels == 0 {
            return;
        }
        let is_trans = |buf: &[u8], i: usize| {
            let off = i * bpp;
            buf[off + color_bytes..off + bpp].iter().all(|&b| b == 0)
        };
        let find_first_opaque = |buf: &[u8]| {
            (0..num_pixels)
                .find(|&p| {
                    let off = p * bpp;
                    buf[off + color_bytes..off + bpp].iter().any(|&b| b != 0)
                })
                .unwrap_or(0)
        };

        match self {
            Self::None => unreachable!(),
            Self::Sub => {
                if is_trans(data, 0) {
                    let prev = find_first_opaque(data);
                    if prev != 0 {
                        let src = prev * bpp;
                        data.copy_within(src..src + color_bytes, 0);
                    }
                }
                for i in 1..num_pixels {
                    if is_trans(data, i) {
                        let dst = i * bpp;
                        let src = dst - bpp;
                        data.copy_within(src..src + color_bytes, dst);
                    }
                }
            }
            Self::Up => {
                for i in 0..num_pixels {
                    if is_trans(data, i) {
                        let off = i * bpp;
                        data[off..off + color_bytes]
                            .copy_from_slice(&prev_line[off..off + color_bytes]);
                    }
                }
            }
            Self::Average => {
                if is_trans(data, 0) {
                    for j in 0..color_bytes {
                        data[j] = prev_line[j] >> 1;
                    }
                }
                for i in 1..num_pixels {
                    if is_trans(data, i) {
                        let off = i * bpp;
                        let prev_off = off - bpp;
                        for j in 0..color_bytes {
                            data[off + j] = ((u16::from(data[prev_off + j])
                                + u16::from(prev_line[off + j]))
                                >> 1) as u8;
                        }
                    }
                }
            }
            Self::Paeth => {
                if is_trans(data, 0) {
                    let prev_off = find_first_opaque(data) * bpp;
                    for j in 0..color_bytes {
                        data[j] = data[prev_off + j].min(prev_line[j]);
                    }
                }
                for i in 1..num_pixels {
                    if is_trans(data, i) {
                        let off = i * bpp;
                        let prev_off = off - bpp;
                        for j in 0..color_bytes {
                            data[off + j] = paeth_predictor(
                                data[prev_off + j],
                                prev_line[off + j],
                                prev_line[prev_off + j],
                            );
                        }
                    }
                }
            }
        }
    }

    #[inline(always)]
    fn optimize_alpha_up_const_inner<const BPP: usize, const CB: usize>(
        pixels: &mut [[u8; BPP]],
        prev_pixels: &[[u8; BPP]],
    ) {
        for (px, prev_px) in pixels.iter_mut().zip(prev_pixels) {
            if px[CB..].iter().all(|&b| b == 0) {
                let mut out = *px;
                out[..CB].copy_from_slice(&prev_px[..CB]);
                *px = out;
            }
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    fn optimize_alpha_up_const_avx2<const BPP: usize, const CB: usize>(
        pixels: &mut [[u8; BPP]],
        prev_pixels: &[[u8; BPP]],
    ) {
        Self::optimize_alpha_up_const_inner::<BPP, CB>(pixels, prev_pixels);
    }

    #[inline]
    fn optimize_alpha_up_const<const BPP: usize, const CB: usize>(
        pixels: &mut [[u8; BPP]],
        prev_pixels: &[[u8; BPP]],
    ) {
        #[cfg(target_arch = "x86_64")]
        if std::arch::is_x86_feature_detected!("avx2") {
            // SAFETY: AVX2 availability was checked immediately above.
            unsafe { Self::optimize_alpha_up_const_avx2::<BPP, CB>(pixels, prev_pixels) };
            return;
        }
        Self::optimize_alpha_up_const_inner::<BPP, CB>(pixels, prev_pixels);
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

fn paeth_predictor(a: u8, b: u8, c: u8) -> u8 {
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

#[cfg(test)]
mod alpha_tests {
    use super::*;

    fn optimize_alpha_ref(
        filter: RowFilter,
        bpp: usize,
        data: &mut [u8],
        prev_line: &[u8],
        color_bytes: usize,
    ) {
        if filter == RowFilter::None {
            return;
        }
        let n = data.len() / bpp;
        for i in 0..n {
            let off = i * bpp;
            if data[off + color_bytes..off + bpp].iter().all(|&b| b == 0) {
                let prev = if i == 0 {
                    (0..n)
                        .find(|&p| {
                            data[p * bpp + color_bytes..p * bpp + bpp]
                                .iter()
                                .any(|&b| b != 0)
                        })
                        .unwrap_or(0)
                } else {
                    i - 1
                };
                match filter {
                    RowFilter::None => unreachable!(),
                    RowFilter::Sub => {
                        if prev != i {
                            let src: Vec<u8> = data[prev * bpp..prev * bpp + color_bytes].to_vec();
                            data[off..off + color_bytes].copy_from_slice(&src);
                        }
                    }
                    RowFilter::Up => {
                        data[off..off + color_bytes]
                            .copy_from_slice(&prev_line[off..off + color_bytes]);
                    }
                    RowFilter::Average => {
                        for j in 0..color_bytes {
                            data[off + j] = if i == 0 {
                                prev_line[off + j] >> 1
                            } else {
                                ((u16::from(data[(i - 1) * bpp + j])
                                    + u16::from(prev_line[off + j]))
                                    >> 1) as u8
                            };
                        }
                    }
                    RowFilter::Paeth => {
                        for j in 0..color_bytes {
                            data[off + j] = if i == 0 {
                                data[prev * bpp + j].min(prev_line[off + j])
                            } else {
                                paeth_predictor(
                                    data[(i - 1) * bpp + j],
                                    prev_line[off + j],
                                    prev_line[(i - 1) * bpp + j],
                                )
                            };
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn optimize_alpha_matches_reference_all_formats_and_edges() {
        let mut seed: u64 = 0xfedc_ba98_7654_3211;
        let mut next = || -> u8 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 56) as u8
        };
        // All 4 specialized PNG alpha formats + a generic fallback format (5, 3).
        for (bpp, cb) in [(2_usize, 1_usize), (4, 2), (4, 3), (8, 6), (5, 3)] {
            for n_px in [1_usize, 2, 3, 4, 5, 7, 16, 17, 33] {
                let len = n_px * bpp;
                let prev: Vec<u8> = (0..len).map(|_| next()).collect();
                // 5 edge patterns: opaque, all-transparent nonzero RGB, leading transparent,
                // trailing transparent, and mixed consecutive transparent runs.
                for pattern in 0..5 {
                    let mut base = vec![0_u8; len];
                    for p in 0..n_px {
                        let off = p * bpp;
                        for j in 0..cb {
                            base[off + j] = next() | 1;
                        }
                        let trans = match pattern {
                            0 => false,
                            1 => true,
                            2 => p < n_px.div_ceil(2),
                            3 => p >= n_px / 2,
                            _ => (p % 3) != 1,
                        };
                        if !trans {
                            for j in cb..bpp {
                                base[off + j] = next() | 1;
                            }
                        }
                    }
                    for filter in RowFilter::ALL {
                        let mut got = base.clone();
                        let mut expected = base.clone();
                        filter.optimize_alpha(bpp, &mut got, &prev, cb);
                        optimize_alpha_ref(filter, bpp, &mut expected, &prev, cb);
                        assert_eq!(
                            got, expected,
                            "optimize_alpha filter={filter} bpp={bpp} cb={cb} n_px={n_px} pattern={pattern}"
                        );
                    }
                    // Verify sequential mutation order across RowFilter::ALL matches reference.
                    let mut seq_got = base.clone();
                    let mut seq_exp = base.clone();
                    for filter in RowFilter::ALL {
                        filter.optimize_alpha(bpp, &mut seq_got, &prev, cb);
                        optimize_alpha_ref(filter, bpp, &mut seq_exp, &prev, cb);
                        assert_eq!(seq_got, seq_exp);
                    }
                }
            }
        }
        // Explicitly test portable fallback for Up alpha optimization.
        let mut cur = [[10_u8, 20, 30, 0], [40, 50, 60, 1], [70, 80, 90, 0]];
        let prev = [[1_u8, 2, 3, 255], [4, 5, 6, 255], [7, 8, 9, 255]];
        RowFilter::optimize_alpha_up_const_inner::<4, 3>(&mut cur, &prev);
        assert_eq!(cur, [[1, 2, 3, 0], [40, 50, 60, 1], [7, 8, 9, 0]]);
    }
}
