//! Functions for performing affine transformations.

use crate::error::{ImageError, ParameterError, ParameterErrorKind};
use crate::flat::SampleLayout;
use crate::traits::Pixel;
use crate::{GenericImage, GenericImageView, ImageBuffer};

/// Validates that a flat view has tightly packed pixel channels (`channel_stride == 1`,
/// `width_stride == CHANNEL_COUNT`) and row stride `>= width * CHANNEL_COUNT`, returning
/// `(width, height, channels, row_stride)` in subpixels.
fn packed_layout<P: Pixel>(
    layout: SampleLayout,
    expected_w: u32,
    expected_h: u32,
    slice_len: usize,
) -> Option<(usize, usize, usize, usize)> {
    let channels = usize::from(P::CHANNEL_COUNT);
    if channels == 0
        || usize::from(layout.channels) != channels
        || layout.width != expected_w
        || layout.height != expected_h
        || layout.channel_stride != 1
        || layout.width_stride != channels
    {
        return None;
    }
    let w = usize::try_from(expected_w).ok()?;
    let h = usize::try_from(expected_h).ok()?;
    let row_samples = w.checked_mul(channels)?;
    let stride = if h <= 1 {
        row_samples
    } else {
        layout.height_stride
    };
    if stride < row_samples {
        return None;
    }
    let required = if h == 0 {
        0
    } else {
        (h - 1).checked_mul(stride)?.checked_add(row_samples)?
    };
    if required > slice_len {
        return None;
    }
    Some((w, h, channels, stride))
}

#[inline(always)]
fn reverse_chunk_c1<S: Copy>(s: &[S; 16]) -> [S; 16] {
    [
        s[15], s[14], s[13], s[12], s[11], s[10], s[9], s[8], s[7], s[6], s[5], s[4], s[3], s[2],
        s[1], s[0],
    ]
}

#[inline(always)]
fn reverse_chunk_c2<S: Copy>(s: &[S; 16]) -> [S; 16] {
    [
        s[14], s[15], s[12], s[13], s[10], s[11], s[8], s[9], s[6], s[7], s[4], s[5], s[2], s[3],
        s[0], s[1],
    ]
}

#[inline(always)]
fn reverse_chunk_c4<S: Copy>(s: &[S; 16]) -> [S; 16] {
    [
        s[12], s[13], s[14], s[15], s[8], s[9], s[10], s[11], s[4], s[5], s[6], s[7], s[0], s[1],
        s[2], s[3],
    ]
}

#[inline]
fn copy_row_reversed_const<S: Copy, const C: usize>(src: &[S], dst: &mut [S]) {
    let (src_px, _) = src.as_chunks::<C>();
    let (dst_px, _) = dst.as_chunks_mut::<C>();
    for (d, s) in dst_px.iter_mut().zip(src_px.iter().rev()) {
        *d = *s;
    }
}

#[inline]
fn copy_row_reversed_blocks<S: Copy, const C: usize, const BLOCK: usize>(
    src: &[S],
    dst: &mut [S],
    rev_block: impl Fn(&[S; BLOCK]) -> [S; BLOCK],
) {
    let (src_blk, src_rem) = src.as_chunks::<BLOCK>();
    let (dst_head, dst_tail) = dst.split_at_mut(src_rem.len());
    copy_row_reversed_const::<S, C>(src_rem, dst_head);
    let (dst_blk, _) = dst_tail.as_chunks_mut::<BLOCK>();
    for (d, s) in dst_blk.iter_mut().zip(src_blk.iter().rev()) {
        *d = rev_block(s);
    }
}

fn copy_row_reversed<S: Copy>(src: &[S], dst: &mut [S], channels: usize) {
    match channels {
        1 => copy_row_reversed_blocks::<S, 1, 16>(src, dst, reverse_chunk_c1),
        2 => copy_row_reversed_blocks::<S, 2, 16>(src, dst, reverse_chunk_c2),
        3 => copy_row_reversed_const::<S, 3>(src, dst),
        4 => copy_row_reversed_blocks::<S, 4, 16>(src, dst, reverse_chunk_c4),
        _ => {
            for (d, s) in dst
                .chunks_exact_mut(channels)
                .zip(src.chunks_exact(channels).rev())
            {
                d.copy_from_slice(s);
            }
        }
    }
}

#[inline]
fn reverse_pixels_blocks<S: Copy, const C: usize, const BLOCK: usize>(
    buf: &mut [S],
    rev_block: impl Fn(&[S; BLOCK]) -> [S; BLOCK],
) {
    let half_blocks = buf.len() / (2 * BLOCK);
    let side_len = half_blocks * BLOCK;
    let (left, rest) = buf.split_at_mut(side_len);
    let mid_len = rest.len() - side_len;
    let (mid, right) = rest.split_at_mut(mid_len);

    let (left_blk, _) = left.as_chunks_mut::<BLOCK>();
    let (right_blk, _) = right.as_chunks_mut::<BLOCK>();
    for (l, r) in left_blk.iter_mut().zip(right_blk.iter_mut().rev()) {
        let tmp = rev_block(l);
        *l = rev_block(r);
        *r = tmp;
    }
    let (mid_px, _) = mid.as_chunks_mut::<C>();
    mid_px.reverse();
}

fn reverse_pixels<S: Copy>(buf: &mut [S], channels: usize) {
    match channels {
        1 => reverse_pixels_blocks::<S, 1, 16>(buf, reverse_chunk_c1),
        2 => reverse_pixels_blocks::<S, 2, 16>(buf, reverse_chunk_c2),
        3 => buf.as_chunks_mut::<3>().0.reverse(),
        4 => reverse_pixels_blocks::<S, 4, 16>(buf, reverse_chunk_c4),
        _ => {
            let n = buf.len() / channels;
            for i in 0..n / 2 {
                let left = i * channels;
                let right = (n - 1 - i) * channels;
                let (head, tail) = buf.split_at_mut(right);
                head[left..left + channels].swap_with_slice(&mut tail[..channels]);
            }
        }
    }
}

#[inline]
fn swap_rows_reversed_blocks<S: Copy, const C: usize, const BLOCK: usize>(
    top: &mut [S],
    bot: &mut [S],
    rev_block: impl Fn(&[S; BLOCK]) -> [S; BLOCK],
) {
    let (top_blk, top_rem) = top.as_chunks_mut::<BLOCK>();
    let (bot_head, bot_tail) = bot.split_at_mut(top_rem.len());
    let (top_rem_px, _) = top_rem.as_chunks_mut::<C>();
    let (bot_head_px, _) = bot_head.as_chunks_mut::<C>();
    for (t, b) in top_rem_px.iter_mut().zip(bot_head_px.iter_mut().rev()) {
        std::mem::swap(t, b);
    }
    let (bot_blk, _) = bot_tail.as_chunks_mut::<BLOCK>();
    for (t, b) in top_blk.iter_mut().zip(bot_blk.iter_mut().rev()) {
        let tmp = rev_block(t);
        *t = rev_block(b);
        *b = tmp;
    }
}

fn swap_rows_reversed<S: Copy>(top: &mut [S], bot: &mut [S], channels: usize) {
    match channels {
        1 => swap_rows_reversed_blocks::<S, 1, 16>(top, bot, reverse_chunk_c1),
        2 => swap_rows_reversed_blocks::<S, 2, 16>(top, bot, reverse_chunk_c2),
        3 => {
            let (top_px, _) = top.as_chunks_mut::<3>();
            let (bot_px, _) = bot.as_chunks_mut::<3>();
            for (t, b) in top_px.iter_mut().zip(bot_px.iter_mut().rev()) {
                std::mem::swap(t, b);
            }
        }
        4 => swap_rows_reversed_blocks::<S, 4, 16>(top, bot, reverse_chunk_c4),
        _ => {
            for (t, b) in top
                .chunks_exact_mut(channels)
                .zip(bot.chunks_exact_mut(channels).rev())
            {
                t.swap_with_slice(b);
            }
        }
    }
}

#[inline(always)]
fn rotate90_block4<S: Copy, const C: usize>(
    r0: [[S; C]; 4],
    r1: [[S; C]; 4],
    r2: [[S; C]; 4],
    r3: [[S; C]; 4],
    dst: &mut [S],
    dst_stride: usize,
    d0: usize,
) {
    let span = 4 * C;
    let d1 = d0 + dst_stride;
    let d2 = d1 + dst_stride;
    let d3 = d2 + dst_stride;
    if let Some((w, _)) = dst[d0..d0 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r3[0], r2[0], r1[0], r0[0]];
    }
    if let Some((w, _)) = dst[d1..d1 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r3[1], r2[1], r1[1], r0[1]];
    }
    if let Some((w, _)) = dst[d2..d2 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r3[2], r2[2], r1[2], r0[2]];
    }
    if let Some((w, _)) = dst[d3..d3 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r3[3], r2[3], r1[3], r0[3]];
    }
}

#[inline(always)]
fn rotate270_block4<S: Copy, const C: usize>(
    r0: [[S; C]; 4],
    r1: [[S; C]; 4],
    r2: [[S; C]; 4],
    r3: [[S; C]; 4],
    dst: &mut [S],
    dst_stride: usize,
    d0: usize,
) {
    let span = 4 * C;
    let d1 = d0 + dst_stride;
    let d2 = d1 + dst_stride;
    let d3 = d2 + dst_stride;
    if let Some((w, _)) = dst[d0..d0 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r0[3], r1[3], r2[3], r3[3]];
    }
    if let Some((w, _)) = dst[d1..d1 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r0[2], r1[2], r2[2], r3[2]];
    }
    if let Some((w, _)) = dst[d2..d2 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r0[1], r1[1], r2[1], r3[1]];
    }
    if let Some((w, _)) = dst[d3..d3 + span]
        .as_chunks_mut::<C>()
        .0
        .split_first_chunk_mut::<4>()
    {
        *w = [r0[0], r1[0], r2[0], r3[0]];
    }
}

fn rotate90_tiled_block4<S: Copy, const C: usize, const MACRO: usize>(
    src: &[S],
    src_stride: usize,
    dst: &mut [S],
    w0: usize,
    h0: usize,
) {
    let dst_stride = h0 * C;
    let w_full = w0 - (w0 % 4);
    let h_full = h0 - (h0 % 4);
    let row_full_samples = w_full * C;

    for my in (0..h_full).step_by(MACRO) {
        let my_end = my.saturating_add(MACRO).min(h_full);
        for mx in (0..w_full).step_by(MACRO) {
            let mx_end = mx.saturating_add(MACRO).min(w_full);
            let mx_blk = mx / 4;
            let mx_end_blk = mx_end / 4;
            for by in (my..my_end).step_by(4) {
                let s0 = by * src_stride;
                let (sr0, _) = src[s0..s0 + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr1, _) = src[s0 + src_stride..s0 + src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr2, _) = src[s0 + 2 * src_stride..s0 + 2 * src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr3, _) = src[s0 + 3 * src_stride..s0 + 3 * src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let dst_x_off = (h0 - by - 4) * C;
                for bx_blk in mx_blk..mx_end_blk {
                    let d0 = (bx_blk * 4) * dst_stride + dst_x_off;
                    rotate90_block4::<S, C>(
                        sr0[bx_blk],
                        sr1[bx_blk],
                        sr2[bx_blk],
                        sr3[bx_blk],
                        dst,
                        dst_stride,
                        d0,
                    );
                }
            }
        }
    }

    if w_full < w0 {
        for y in 0..h_full {
            let dst_x = h0 - 1 - y;
            let (src_px, _) =
                src[y * src_stride + w_full * C..y * src_stride + w0 * C].as_chunks::<C>();
            for (dx, &px) in src_px.iter().enumerate() {
                let d_off = (w_full + dx) * dst_stride + dst_x * C;
                dst[d_off..d_off + C].copy_from_slice(&px);
            }
        }
    }

    for y in h_full..h0 {
        let dst_x = h0 - 1 - y;
        let (src_px, _) = src[y * src_stride..y * src_stride + w0 * C].as_chunks::<C>();
        for (x, &px) in src_px.iter().enumerate() {
            let d_off = x * dst_stride + dst_x * C;
            dst[d_off..d_off + C].copy_from_slice(&px);
        }
    }
}

fn rotate270_tiled_block4<S: Copy, const C: usize, const MACRO: usize>(
    src: &[S],
    src_stride: usize,
    dst: &mut [S],
    w0: usize,
    h0: usize,
) {
    let dst_stride = h0 * C;
    let w_full = w0 - (w0 % 4);
    let h_full = h0 - (h0 % 4);
    let row_full_samples = w_full * C;

    for my in (0..h_full).step_by(MACRO) {
        let my_end = my.saturating_add(MACRO).min(h_full);
        for mx in (0..w_full).step_by(MACRO) {
            let mx_end = mx.saturating_add(MACRO).min(w_full);
            let mx_blk = mx / 4;
            let mx_end_blk = mx_end / 4;
            for by in (my..my_end).step_by(4) {
                let s0 = by * src_stride;
                let (sr0, _) = src[s0..s0 + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr1, _) = src[s0 + src_stride..s0 + src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr2, _) = src[s0 + 2 * src_stride..s0 + 2 * src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let (sr3, _) = src[s0 + 3 * src_stride..s0 + 3 * src_stride + row_full_samples]
                    .as_chunks::<C>()
                    .0
                    .as_chunks::<4>();
                let dst_x_off = by * C;
                for bx_blk in mx_blk..mx_end_blk {
                    let d0 = (w0 - bx_blk * 4 - 4) * dst_stride + dst_x_off;
                    rotate270_block4::<S, C>(
                        sr0[bx_blk],
                        sr1[bx_blk],
                        sr2[bx_blk],
                        sr3[bx_blk],
                        dst,
                        dst_stride,
                        d0,
                    );
                }
            }
        }
    }

    if w_full < w0 {
        for y in 0..h_full {
            let (src_px, _) =
                src[y * src_stride + w_full * C..y * src_stride + w0 * C].as_chunks::<C>();
            for (dx, &px) in src_px.iter().enumerate() {
                let dst_y = w0 - 1 - (w_full + dx);
                let d_off = dst_y * dst_stride + y * C;
                dst[d_off..d_off + C].copy_from_slice(&px);
            }
        }
    }

    for y in h_full..h0 {
        let (src_px, _) = src[y * src_stride..y * src_stride + w0 * C].as_chunks::<C>();
        for (x, &px) in src_px.iter().enumerate() {
            let dst_y = w0 - 1 - x;
            let d_off = dst_y * dst_stride + y * C;
            dst[d_off..d_off + C].copy_from_slice(&px);
        }
    }
}

fn rotate90_tiled_c1<S: Copy>(src: &[S], src_stride: usize, dst: &mut [S], w0: usize, h0: usize) {
    const MACRO: usize = 32;
    let dst_stride = h0;
    let w_full = w0 - (w0 % 8);
    let h_full = h0 - (h0 % 8);

    for my in (0..h_full).step_by(MACRO) {
        let my_end = my.saturating_add(MACRO).min(h_full);
        for mx in (0..w_full).step_by(MACRO) {
            let mx_end = mx.saturating_add(MACRO).min(w_full);
            let mx_blk = mx / 8;
            let mx_end_blk = mx_end / 8;
            for by in (my..my_end).step_by(8) {
                let s0 = by * src_stride;
                let (sr0, _) = src[s0..s0 + w_full].as_chunks::<8>();
                let (sr1, _) = src[s0 + src_stride..s0 + src_stride + w_full].as_chunks::<8>();
                let (sr2, _) =
                    src[s0 + 2 * src_stride..s0 + 2 * src_stride + w_full].as_chunks::<8>();
                let (sr3, _) =
                    src[s0 + 3 * src_stride..s0 + 3 * src_stride + w_full].as_chunks::<8>();
                let (sr4, _) =
                    src[s0 + 4 * src_stride..s0 + 4 * src_stride + w_full].as_chunks::<8>();
                let (sr5, _) =
                    src[s0 + 5 * src_stride..s0 + 5 * src_stride + w_full].as_chunks::<8>();
                let (sr6, _) =
                    src[s0 + 6 * src_stride..s0 + 6 * src_stride + w_full].as_chunks::<8>();
                let (sr7, _) =
                    src[s0 + 7 * src_stride..s0 + 7 * src_stride + w_full].as_chunks::<8>();
                let dst_x0 = h0 - by - 8;
                for bx_blk in mx_blk..mx_end_blk {
                    let r0 = sr0[bx_blk];
                    let r1 = sr1[bx_blk];
                    let r2 = sr2[bx_blk];
                    let r3 = sr3[bx_blk];
                    let r4 = sr4[bx_blk];
                    let r5 = sr5[bx_blk];
                    let r6 = sr6[bx_blk];
                    let r7 = sr7[bx_blk];
                    let rows = [
                        [r7[0], r6[0], r5[0], r4[0], r3[0], r2[0], r1[0], r0[0]],
                        [r7[1], r6[1], r5[1], r4[1], r3[1], r2[1], r1[1], r0[1]],
                        [r7[2], r6[2], r5[2], r4[2], r3[2], r2[2], r1[2], r0[2]],
                        [r7[3], r6[3], r5[3], r4[3], r3[3], r2[3], r1[3], r0[3]],
                        [r7[4], r6[4], r5[4], r4[4], r3[4], r2[4], r1[4], r0[4]],
                        [r7[5], r6[5], r5[5], r4[5], r3[5], r2[5], r1[5], r0[5]],
                        [r7[6], r6[6], r5[6], r4[6], r3[6], r2[6], r1[6], r0[6]],
                        [r7[7], r6[7], r5[7], r4[7], r3[7], r2[7], r1[7], r0[7]],
                    ];
                    let d0 = (bx_blk * 8) * dst_stride + dst_x0;
                    for (i, row) in rows.iter().enumerate() {
                        let d = d0 + i * dst_stride;
                        if let Some((w, _)) = dst[d..d + 8].split_first_chunk_mut::<8>() {
                            *w = *row;
                        }
                    }
                }
            }
        }
    }

    if w_full < w0 {
        for y in 0..h_full {
            let dst_x = h0 - 1 - y;
            for (dx, &px) in src[y * src_stride + w_full..y * src_stride + w0]
                .iter()
                .enumerate()
            {
                dst[(w_full + dx) * dst_stride + dst_x] = px;
            }
        }
    }

    for y in h_full..h0 {
        let dst_x = h0 - 1 - y;
        for (x, &px) in src[y * src_stride..y * src_stride + w0].iter().enumerate() {
            dst[x * dst_stride + dst_x] = px;
        }
    }
}

fn rotate270_tiled_c1<S: Copy>(src: &[S], src_stride: usize, dst: &mut [S], w0: usize, h0: usize) {
    const MACRO: usize = 32;
    let dst_stride = h0;
    let w_full = w0 - (w0 % 8);
    let h_full = h0 - (h0 % 8);

    for my in (0..h_full).step_by(MACRO) {
        let my_end = my.saturating_add(MACRO).min(h_full);
        for mx in (0..w_full).step_by(MACRO) {
            let mx_end = mx.saturating_add(MACRO).min(w_full);
            let mx_blk = mx / 8;
            let mx_end_blk = mx_end / 8;
            for by in (my..my_end).step_by(8) {
                let s0 = by * src_stride;
                let (sr0, _) = src[s0..s0 + w_full].as_chunks::<8>();
                let (sr1, _) = src[s0 + src_stride..s0 + src_stride + w_full].as_chunks::<8>();
                let (sr2, _) =
                    src[s0 + 2 * src_stride..s0 + 2 * src_stride + w_full].as_chunks::<8>();
                let (sr3, _) =
                    src[s0 + 3 * src_stride..s0 + 3 * src_stride + w_full].as_chunks::<8>();
                let (sr4, _) =
                    src[s0 + 4 * src_stride..s0 + 4 * src_stride + w_full].as_chunks::<8>();
                let (sr5, _) =
                    src[s0 + 5 * src_stride..s0 + 5 * src_stride + w_full].as_chunks::<8>();
                let (sr6, _) =
                    src[s0 + 6 * src_stride..s0 + 6 * src_stride + w_full].as_chunks::<8>();
                let (sr7, _) =
                    src[s0 + 7 * src_stride..s0 + 7 * src_stride + w_full].as_chunks::<8>();
                for bx_blk in mx_blk..mx_end_blk {
                    let r0 = sr0[bx_blk];
                    let r1 = sr1[bx_blk];
                    let r2 = sr2[bx_blk];
                    let r3 = sr3[bx_blk];
                    let r4 = sr4[bx_blk];
                    let r5 = sr5[bx_blk];
                    let r6 = sr6[bx_blk];
                    let r7 = sr7[bx_blk];
                    let rows = [
                        [r0[7], r1[7], r2[7], r3[7], r4[7], r5[7], r6[7], r7[7]],
                        [r0[6], r1[6], r2[6], r3[6], r4[6], r5[6], r6[6], r7[6]],
                        [r0[5], r1[5], r2[5], r3[5], r4[5], r5[5], r6[5], r7[5]],
                        [r0[4], r1[4], r2[4], r3[4], r4[4], r5[4], r6[4], r7[4]],
                        [r0[3], r1[3], r2[3], r3[3], r4[3], r5[3], r6[3], r7[3]],
                        [r0[2], r1[2], r2[2], r3[2], r4[2], r5[2], r6[2], r7[2]],
                        [r0[1], r1[1], r2[1], r3[1], r4[1], r5[1], r6[1], r7[1]],
                        [r0[0], r1[0], r2[0], r3[0], r4[0], r5[0], r6[0], r7[0]],
                    ];
                    let d0 = (w0 - bx_blk * 8 - 8) * dst_stride + by;
                    for (i, row) in rows.iter().enumerate() {
                        let d = d0 + i * dst_stride;
                        if let Some((w, _)) = dst[d..d + 8].split_first_chunk_mut::<8>() {
                            *w = *row;
                        }
                    }
                }
            }
        }
    }

    if w_full < w0 {
        for y in 0..h_full {
            for (dx, &px) in src[y * src_stride + w_full..y * src_stride + w0]
                .iter()
                .enumerate()
            {
                dst[(w0 - 1 - (w_full + dx)) * dst_stride + y] = px;
            }
        }
    }

    for y in h_full..h0 {
        for (x, &px) in src[y * src_stride..y * src_stride + w0].iter().enumerate() {
            dst[(w0 - 1 - x) * dst_stride + y] = px;
        }
    }
}

fn rotate90_packed<S: Copy>(
    src: &[S],
    src_stride: usize,
    dst: &mut [S],
    w0: usize,
    h0: usize,
    channels: usize,
) {
    match channels {
        1 => rotate90_tiled_c1(src, src_stride, dst, w0, h0),
        2 => rotate90_tiled_block4::<S, 2, 32>(src, src_stride, dst, w0, h0),
        3 => rotate90_tiled_block4::<S, 3, 16>(src, src_stride, dst, w0, h0),
        4 => rotate90_tiled_block4::<S, 4, 16>(src, src_stride, dst, w0, h0),
        _ => {
            const TILE: usize = 16;
            let dst_row_samples = h0 * channels;
            for by in (0..h0).step_by(TILE) {
                let bh = (h0 - by).min(TILE);
                for bx in (0..w0).step_by(TILE) {
                    let bw = (w0 - bx).min(TILE);
                    for dy in 0..bh {
                        let y = by + dy;
                        let dst_x = h0 - 1 - y;
                        let src_row = &src[y * src_stride + bx * channels..];
                        for dx in 0..bw {
                            let dst_off = (bx + dx) * dst_row_samples + dst_x * channels;
                            dst[dst_off..dst_off + channels]
                                .copy_from_slice(&src_row[dx * channels..(dx + 1) * channels]);
                        }
                    }
                }
            }
        }
    }
}

fn rotate270_packed<S: Copy>(
    src: &[S],
    src_stride: usize,
    dst: &mut [S],
    w0: usize,
    h0: usize,
    channels: usize,
) {
    match channels {
        1 => rotate270_tiled_c1(src, src_stride, dst, w0, h0),
        2 => rotate270_tiled_block4::<S, 2, 32>(src, src_stride, dst, w0, h0),
        3 => rotate270_tiled_block4::<S, 3, 16>(src, src_stride, dst, w0, h0),
        4 => rotate270_tiled_block4::<S, 4, 16>(src, src_stride, dst, w0, h0),
        _ => {
            const TILE: usize = 16;
            let dst_row_samples = h0 * channels;
            for by in (0..h0).step_by(TILE) {
                let bh = (h0 - by).min(TILE);
                for bx in (0..w0).step_by(TILE) {
                    let bw = (w0 - bx).min(TILE);
                    for dy in 0..bh {
                        let y = by + dy;
                        let src_row = &src[y * src_stride + bx * channels..];
                        for dx in 0..bw {
                            let dst_y = w0 - 1 - (bx + dx);
                            let dst_off = dst_y * dst_row_samples + y * channels;
                            dst[dst_off..dst_off + channels]
                                .copy_from_slice(&src_row[dx * channels..(dx + 1) * channels]);
                        }
                    }
                }
            }
        }
    }
}

/// Rotate an image 90 degrees clockwise.
pub fn rotate90<I: GenericImageView>(
    image: &I,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let (width, height) = image.dimensions();
    let mut out = image.buffer_with_dimensions(height, width);
    let _ = rotate90_in(image, &mut out);
    out
}

/// Rotate an image 180 degrees clockwise.
pub fn rotate180<I: GenericImageView>(
    image: &I,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let (width, height) = image.dimensions();
    let mut out = image.buffer_with_dimensions(width, height);
    let _ = rotate180_in(image, &mut out);
    out
}

/// Rotate an image 270 degrees clockwise.
pub fn rotate270<I: GenericImageView>(
    image: &I,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let (width, height) = image.dimensions();
    let mut out = image.buffer_with_dimensions(height, width);
    let _ = rotate270_in(image, &mut out);
    out
}

/// Rotate an image 90 degrees clockwise and put the result into the destination [`ImageBuffer`].
pub fn rotate90_in<I, Container>(
    image: &I,
    destination: &mut ImageBuffer<I::Pixel, Container>,
) -> crate::ImageResult<()>
where
    I: GenericImageView,
    Container: std::ops::DerefMut<Target = [<I::Pixel as Pixel>::Subpixel]>,
{
    let ((w0, h0), (w1, h1)) = (image.dimensions(), destination.dimensions());
    if w0 != h1 || h0 != w1 {
        return Err(ImageError::Parameter(ParameterError::from_kind(
            ParameterErrorKind::DimensionMismatch,
        )));
    }
    if w0 == 0 || h0 == 0 {
        return Ok(());
    }

    if let Some(view) = image.to_pixel_view() {
        let src = view.image_slice();
        if let Some((w, h, channels, src_stride)) =
            packed_layout::<I::Pixel>(view.flat().layout, w0, h0, src.len())
        {
            let total = w * h * channels;
            let dst = &mut destination.as_flat_samples_mut().samples[..total];
            rotate90_packed(src, src_stride, dst, w, h, channels);
            return Ok(());
        }
    }

    const TILE: u32 = 32;
    for by in (0..h0).step_by(TILE as usize) {
        let y_end = by.saturating_add(TILE).min(h0);
        for bx in (0..w0).step_by(TILE as usize) {
            let x_end = bx.saturating_add(TILE).min(w0);
            for y in by..y_end {
                for x in bx..x_end {
                    let p = image.get_pixel(x, y);
                    destination.put_pixel(h0 - y - 1, x, p);
                }
            }
        }
    }
    Ok(())
}

/// Rotate an image 180 degrees clockwise and put the result into the destination [`ImageBuffer`].
pub fn rotate180_in<I, Container>(
    image: &I,
    destination: &mut ImageBuffer<I::Pixel, Container>,
) -> crate::ImageResult<()>
where
    I: GenericImageView,
    Container: std::ops::DerefMut<Target = [<I::Pixel as Pixel>::Subpixel]>,
{
    let ((w0, h0), (w1, h1)) = (image.dimensions(), destination.dimensions());
    if w0 != w1 || h0 != h1 {
        return Err(ImageError::Parameter(ParameterError::from_kind(
            ParameterErrorKind::DimensionMismatch,
        )));
    }
    if w0 == 0 || h0 == 0 {
        return Ok(());
    }

    if let Some(view) = image.to_pixel_view() {
        let src = view.image_slice();
        if let Some((w, h, channels, src_stride)) =
            packed_layout::<I::Pixel>(view.flat().layout, w0, h0, src.len())
        {
            let row_samples = w * channels;
            let total = row_samples * h;
            let dst = &mut destination.as_flat_samples_mut().samples[..total];
            if src_stride == row_samples {
                copy_row_reversed(&src[..total], dst, channels);
            } else {
                for (y, dst_row) in dst.chunks_exact_mut(row_samples).rev().enumerate() {
                    let src_start = y * src_stride;
                    copy_row_reversed(&src[src_start..src_start + row_samples], dst_row, channels);
                }
            }
            return Ok(());
        }
    }

    for y in 0..h0 {
        for x in 0..w0 {
            let p = image.get_pixel(x, y);
            destination.put_pixel(w0 - x - 1, h0 - y - 1, p);
        }
    }
    Ok(())
}

/// Rotate an image 270 degrees clockwise and put the result into the destination [`ImageBuffer`].
pub fn rotate270_in<I, Container>(
    image: &I,
    destination: &mut ImageBuffer<I::Pixel, Container>,
) -> crate::ImageResult<()>
where
    I: GenericImageView,
    Container: std::ops::DerefMut<Target = [<I::Pixel as Pixel>::Subpixel]>,
{
    let ((w0, h0), (w1, h1)) = (image.dimensions(), destination.dimensions());
    if w0 != h1 || h0 != w1 {
        return Err(ImageError::Parameter(ParameterError::from_kind(
            ParameterErrorKind::DimensionMismatch,
        )));
    }
    if w0 == 0 || h0 == 0 {
        return Ok(());
    }

    if let Some(view) = image.to_pixel_view() {
        let src = view.image_slice();
        if let Some((w, h, channels, src_stride)) =
            packed_layout::<I::Pixel>(view.flat().layout, w0, h0, src.len())
        {
            let total = w * h * channels;
            let dst = &mut destination.as_flat_samples_mut().samples[..total];
            rotate270_packed(src, src_stride, dst, w, h, channels);
            return Ok(());
        }
    }

    const TILE: u32 = 32;
    for by in (0..h0).step_by(TILE as usize) {
        let y_end = by.saturating_add(TILE).min(h0);
        for bx in (0..w0).step_by(TILE as usize) {
            let x_end = bx.saturating_add(TILE).min(w0);
            for y in by..y_end {
                for x in bx..x_end {
                    let p = image.get_pixel(x, y);
                    destination.put_pixel(y, w0 - x - 1, p);
                }
            }
        }
    }
    Ok(())
}

/// Flip an image horizontally
pub fn flip_horizontal<I: GenericImageView>(
    image: &I,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let mut out = image.buffer_like();
    let _ = flip_horizontal_in(image, &mut out);
    out
}

/// Flip an image vertically
pub fn flip_vertical<I: GenericImageView>(
    image: &I,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let mut out = image.buffer_like();
    let _ = flip_vertical_in(image, &mut out);
    out
}

/// Flip an image horizontally and put the result into the destination [`ImageBuffer`].
pub fn flip_horizontal_in<I, Container>(
    image: &I,
    destination: &mut ImageBuffer<I::Pixel, Container>,
) -> crate::ImageResult<()>
where
    I: GenericImageView,
    Container: std::ops::DerefMut<Target = [<I::Pixel as Pixel>::Subpixel]>,
{
    let ((w0, h0), (w1, h1)) = (image.dimensions(), destination.dimensions());
    if w0 != w1 || h0 != h1 {
        return Err(ImageError::Parameter(ParameterError::from_kind(
            ParameterErrorKind::DimensionMismatch,
        )));
    }
    if w0 == 0 || h0 == 0 {
        return Ok(());
    }

    if let Some(view) = image.to_pixel_view() {
        let src = view.image_slice();
        if let Some((w, h, channels, src_stride)) =
            packed_layout::<I::Pixel>(view.flat().layout, w0, h0, src.len())
        {
            let row_samples = w * channels;
            let dst = &mut destination.as_flat_samples_mut().samples[..row_samples * h];
            for (y, dst_row) in dst.chunks_exact_mut(row_samples).enumerate() {
                let src_start = y * src_stride;
                copy_row_reversed(&src[src_start..src_start + row_samples], dst_row, channels);
            }
            return Ok(());
        }
    }

    for y in 0..h0 {
        for x in 0..w0 {
            let p = image.get_pixel(x, y);
            destination.put_pixel(w0 - x - 1, y, p);
        }
    }
    Ok(())
}

/// Flip an image vertically and put the result into the destination [`ImageBuffer`].
pub fn flip_vertical_in<I, Container>(
    image: &I,
    destination: &mut ImageBuffer<I::Pixel, Container>,
) -> crate::ImageResult<()>
where
    I: GenericImageView,
    Container: std::ops::DerefMut<Target = [<I::Pixel as Pixel>::Subpixel]>,
{
    let ((w0, h0), (w1, h1)) = (image.dimensions(), destination.dimensions());
    if w0 != w1 || h0 != h1 {
        return Err(ImageError::Parameter(ParameterError::from_kind(
            ParameterErrorKind::DimensionMismatch,
        )));
    }
    if w0 == 0 || h0 == 0 {
        return Ok(());
    }

    if let Some(view) = image.to_pixel_view() {
        let src = view.image_slice();
        if let Some((w, h, channels, src_stride)) =
            packed_layout::<I::Pixel>(view.flat().layout, w0, h0, src.len())
        {
            let row_samples = w * channels;
            let dst = &mut destination.as_flat_samples_mut().samples[..row_samples * h];
            for (y, dst_row) in dst.chunks_exact_mut(row_samples).rev().enumerate() {
                let src_start = y * src_stride;
                dst_row.copy_from_slice(&src[src_start..src_start + row_samples]);
            }
            return Ok(());
        }
    }

    for y in 0..h0 {
        for x in 0..w0 {
            let p = image.get_pixel(x, y);
            destination.put_pixel(x, h0 - 1 - y, p);
        }
    }
    Ok(())
}

/// Rotate an image 180 degrees clockwise in place.
pub fn rotate180_in_place<I: GenericImage>(image: &mut I) {
    let (width, height) = image.dimensions();
    if width == 0 || height == 0 {
        return;
    }

    if let Some(mut view) = image.to_pixel_view_mut() {
        let layout = view.flat().layout;
        let buf = view.image_mut_slice();
        if let Some((w, h, channels, stride)) =
            packed_layout::<I::Pixel>(layout, width, height, buf.len())
        {
            let row_samples = w * channels;
            if stride == row_samples {
                reverse_pixels(&mut buf[..row_samples * h], channels);
            } else {
                let half = h / 2;
                if half > 0 {
                    let (top_half, bot_half) = buf.split_at_mut(half * stride);
                    for y in 0..half {
                        let top_start = y * stride;
                        let bot_start = (h - 1 - y - half) * stride;
                        swap_rows_reversed(
                            &mut top_half[top_start..top_start + row_samples],
                            &mut bot_half[bot_start..bot_start + row_samples],
                            channels,
                        );
                    }
                }
                if h % 2 != 0 {
                    let mid_start = half * stride;
                    reverse_pixels(&mut buf[mid_start..mid_start + row_samples], channels);
                }
            }
            return;
        }
    }

    for y in 0..height / 2 {
        for x in 0..width {
            let p = image.get_pixel(x, y);

            let x2 = width - x - 1;
            let y2 = height - y - 1;

            let p2 = image.get_pixel(x2, y2);
            image.put_pixel(x, y, p2);
            image.put_pixel(x2, y2, p);
        }
    }

    if height % 2 != 0 {
        let middle = height / 2;

        for x in 0..width / 2 {
            let p = image.get_pixel(x, middle);
            let x2 = width - x - 1;

            let p2 = image.get_pixel(x2, middle);
            image.put_pixel(x, middle, p2);
            image.put_pixel(x2, middle, p);
        }
    }
}

/// Flip an image horizontally in place.
pub fn flip_horizontal_in_place<I: GenericImage>(image: &mut I) {
    let (width, height) = image.dimensions();
    if width <= 1 || height == 0 {
        return;
    }

    if let Some(mut view) = image.to_pixel_view_mut() {
        let layout = view.flat().layout;
        let buf = view.image_mut_slice();
        if let Some((w, h, channels, stride)) =
            packed_layout::<I::Pixel>(layout, width, height, buf.len())
        {
            let row_samples = w * channels;
            for y in 0..h {
                let start = y * stride;
                reverse_pixels(&mut buf[start..start + row_samples], channels);
            }
            return;
        }
    }

    for y in 0..height {
        for x in 0..width / 2 {
            let x2 = width - x - 1;
            let p2 = image.get_pixel(x2, y);
            let p = image.get_pixel(x, y);
            image.put_pixel(x2, y, p);
            image.put_pixel(x, y, p2);
        }
    }
}

/// Flip an image vertically in place.
pub fn flip_vertical_in_place<I: GenericImage>(image: &mut I) {
    let (width, height) = image.dimensions();
    if width == 0 || height <= 1 {
        return;
    }

    if let Some(mut view) = image.to_pixel_view_mut() {
        let layout = view.flat().layout;
        let buf = view.image_mut_slice();
        if let Some((w, h, channels, stride)) =
            packed_layout::<I::Pixel>(layout, width, height, buf.len())
        {
            let row_samples = w * channels;
            let half = h / 2;
            let (top_half, bot_half) = buf.split_at_mut(half * stride);
            for y in 0..half {
                let top_start = y * stride;
                let bot_start = (h - 1 - y - half) * stride;
                top_half[top_start..top_start + row_samples]
                    .swap_with_slice(&mut bot_half[bot_start..bot_start + row_samples]);
            }
            return;
        }
    }

    for y in 0..height / 2 {
        for x in 0..width {
            let y2 = height - y - 1;
            let p2 = image.get_pixel(x, y2);
            let p = image.get_pixel(x, y);
            image.put_pixel(x, y2, p);
            image.put_pixel(x, y, p2);
        }
    }
}

#[cfg(test)]
mod test {
    use std::cell::Cell;

    use super::{
        flip_horizontal, flip_horizontal_in, flip_horizontal_in_place, flip_vertical,
        flip_vertical_in, flip_vertical_in_place, rotate180, rotate180_in, rotate180_in_place,
        rotate270, rotate270_in, rotate90, rotate90_in,
    };

    use crate::error::{ImageError, ParameterErrorKind};
    use crate::flat::{FlatSamples, SampleLayout, ViewMutOfPixel, ViewOfPixel};
    use crate::math::Rect;
    use crate::traits::Pixel;
    use crate::{
        GenericImage, GenericImageView, GrayAlphaImage, GrayImage, ImageBuffer, Luma, LumaA, Rgb,
        RgbImage, Rgba, Rgba32FImage, RgbaImage,
    };

    macro_rules! assert_pixels_eq {
        ($actual:expr, $expected:expr) => {{
            let actual_dim = $actual.dimensions();
            let expected_dim = $expected.dimensions();

            if actual_dim != expected_dim {
                panic!(
                    "dimensions do not match. \
                     actual: {:?}, expected: {:?}",
                    actual_dim, expected_dim
                )
            }

            let diffs = pixel_diffs($actual, $expected);

            if !diffs.is_empty() {
                let mut err = "".to_string();

                let diff_messages = diffs
                    .iter()
                    .take(5)
                    .map(|d| format!("\nactual: {:?}, expected {:?} ", d.0, d.1))
                    .collect::<Vec<_>>()
                    .join("");

                err.push_str(&diff_messages);
                panic!("pixels do not match. {:?}", err)
            }
        }};
    }

    #[test]
    fn test_rotate90() {
        let image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(2, 3, vec![10u8, 0u8, 11u8, 1u8, 12u8, 2u8]).unwrap();

        assert_pixels_eq!(&rotate90(&image), &expected);
    }

    #[test]
    fn test_rotate180() {
        let image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![12u8, 11u8, 10u8, 2u8, 1u8, 0u8]).unwrap();

        assert_pixels_eq!(&rotate180(&image), &expected);
    }

    #[test]
    fn test_rotate270() {
        let image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(2, 3, vec![2u8, 12u8, 1u8, 11u8, 0u8, 10u8]).unwrap();

        assert_pixels_eq!(&rotate270(&image), &expected);
    }

    #[test]
    fn test_rotate180_in_place() {
        let mut image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![12u8, 11u8, 10u8, 2u8, 1u8, 0u8]).unwrap();

        rotate180_in_place(&mut image);

        assert_pixels_eq!(&image, &expected);
    }

    #[test]
    fn test_flip_horizontal() {
        let image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![2u8, 1u8, 0u8, 12u8, 11u8, 10u8]).unwrap();

        assert_pixels_eq!(&flip_horizontal(&image), &expected);
    }

    #[test]
    fn test_flip_vertical() {
        let image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![10u8, 11u8, 12u8, 0u8, 1u8, 2u8]).unwrap();

        assert_pixels_eq!(&flip_vertical(&image), &expected);
    }

    #[test]
    fn test_flip_horizontal_in_place() {
        let mut image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![2u8, 1u8, 0u8, 12u8, 11u8, 10u8]).unwrap();

        flip_horizontal_in_place(&mut image);

        assert_pixels_eq!(&image, &expected);
    }

    #[test]
    fn test_flip_vertical_in_place() {
        let mut image: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![0u8, 1u8, 2u8, 10u8, 11u8, 12u8]).unwrap();

        let expected: GrayImage =
            ImageBuffer::from_raw(3, 2, vec![10u8, 11u8, 12u8, 0u8, 1u8, 2u8]).unwrap();

        flip_vertical_in_place(&mut image);

        assert_pixels_eq!(&image, &expected);
    }

    fn next_rng(state: &mut u64) -> u64 {
        let mut x = *state;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        *state = x;
        x
    }

    fn reference_rotate90<I: GenericImageView>(
        image: &I,
    ) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
        let (w, h) = image.dimensions();
        ImageBuffer::from_fn(h, w, |x, y| image.get_pixel(y, h - 1 - x))
    }

    fn reference_rotate180<I: GenericImageView>(
        image: &I,
    ) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
        let (w, h) = image.dimensions();
        ImageBuffer::from_fn(w, h, |x, y| image.get_pixel(w - 1 - x, h - 1 - y))
    }

    fn reference_rotate270<I: GenericImageView>(
        image: &I,
    ) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
        let (w, h) = image.dimensions();
        ImageBuffer::from_fn(h, w, |x, y| image.get_pixel(w - 1 - y, x))
    }

    fn reference_flip_horizontal<I: GenericImageView>(
        image: &I,
    ) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
        let (w, h) = image.dimensions();
        ImageBuffer::from_fn(w, h, |x, y| image.get_pixel(w - 1 - x, y))
    }

    fn reference_flip_vertical<I: GenericImageView>(
        image: &I,
    ) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
        let (w, h) = image.dimensions();
        ImageBuffer::from_fn(w, h, |x, y| image.get_pixel(x, h - 1 - y))
    }

    fn assert_all_ops_match_oracle<P>(src: &ImageBuffer<P, Vec<P::Subpixel>>)
    where
        P: Pixel + Eq + std::fmt::Debug + 'static,
    {
        let (w, h) = src.dimensions();
        let exp_r90 = reference_rotate90(src);
        let exp_r180 = reference_rotate180(src);
        let exp_r270 = reference_rotate270(src);
        let exp_fh = reference_flip_horizontal(src);
        let exp_fv = reference_flip_vertical(src);

        assert_pixels_eq!(&rotate90(src), &exp_r90);
        assert_pixels_eq!(&rotate180(src), &exp_r180);
        assert_pixels_eq!(&rotate270(src), &exp_r270);
        assert_pixels_eq!(&flip_horizontal(src), &exp_fh);
        assert_pixels_eq!(&flip_vertical(src), &exp_fv);

        let mut dst_rot = ImageBuffer::new(h, w);
        rotate90_in(src, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &exp_r90);
        rotate270_in(src, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &exp_r270);

        let mut dst_same = ImageBuffer::new(w, h);
        rotate180_in(src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &exp_r180);
        flip_horizontal_in(src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &exp_fh);
        flip_vertical_in(src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &exp_fv);

        let mut in_place = src.clone();
        rotate180_in_place(&mut in_place);
        assert_pixels_eq!(&in_place, &exp_r180);

        let mut in_place = src.clone();
        flip_horizontal_in_place(&mut in_place);
        assert_pixels_eq!(&in_place, &exp_fh);

        let mut in_place = src.clone();
        flip_vertical_in_place(&mut in_place);
        assert_pixels_eq!(&in_place, &exp_fv);
    }

    struct CustomOpaqueImage<P: Pixel> {
        inner: ImageBuffer<P, Vec<P::Subpixel>>,
    }

    impl<P: Pixel> GenericImageView for CustomOpaqueImage<P> {
        type Pixel = P;

        fn dimensions(&self) -> (u32, u32) {
            self.inner.dimensions()
        }

        fn get_pixel(&self, x: u32, y: u32) -> Self::Pixel {
            *self.inner.get_pixel(x, y)
        }
    }

    impl<P: Pixel> GenericImage for CustomOpaqueImage<P> {
        fn put_pixel(&mut self, x: u32, y: u32, pixel: Self::Pixel) {
            self.inner.put_pixel(x, y, pixel);
        }
    }

    struct CountingPixelViewImage<P: Pixel> {
        inner: ImageBuffer<P, Vec<P::Subpixel>>,
        get_pixel_calls: Cell<usize>,
        put_pixel_calls: Cell<usize>,
    }

    impl<P: Pixel> CountingPixelViewImage<P> {
        fn new(inner: ImageBuffer<P, Vec<P::Subpixel>>) -> Self {
            Self {
                inner,
                get_pixel_calls: Cell::new(0),
                put_pixel_calls: Cell::new(0),
            }
        }
    }

    impl<P: Pixel> GenericImageView for CountingPixelViewImage<P> {
        type Pixel = P;

        fn dimensions(&self) -> (u32, u32) {
            self.inner.dimensions()
        }

        fn get_pixel(&self, x: u32, y: u32) -> Self::Pixel {
            self.get_pixel_calls.set(self.get_pixel_calls.get() + 1);
            *self.inner.get_pixel(x, y)
        }

        fn to_pixel_view(&self) -> Option<ViewOfPixel<'_, Self::Pixel>> {
            Some(self.inner.as_pixel_view())
        }
    }

    impl<P: Pixel> GenericImage for CountingPixelViewImage<P> {
        fn put_pixel(&mut self, x: u32, y: u32, pixel: Self::Pixel) {
            self.put_pixel_calls.set(self.put_pixel_calls.get() + 1);
            self.inner.put_pixel(x, y, pixel);
        }

        fn to_pixel_view_mut(&mut self) -> Option<ViewMutOfPixel<'_, Self::Pixel>> {
            Some(self.inner.as_pixel_view_mut())
        }
    }

    #[test]
    fn test_affine_packed_buffers_match_coordinate_oracle_across_pixel_types_and_shapes() {
        let dims = [
            (0, 0),
            (0, 5),
            (5, 0),
            (1, 1),
            (1, 9),
            (9, 1),
            (2, 3),
            (3, 2),
            (3, 5),
            (4, 4),
            (7, 9),
            (8, 8),
            (15, 17),
            (16, 16),
            (17, 15),
            (31, 33),
            (32, 32),
            (33, 31),
            (37, 65),
        ];
        let mut rng = 0x9e37_79b9_7f4a_7c15_u64;

        for &(w, h) in &dims {
            let luma: GrayImage =
                ImageBuffer::from_fn(w, h, |_, _| Luma([next_rng(&mut rng) as u8]));
            assert_all_ops_match_oracle(&luma);

            let luma_a: GrayAlphaImage = ImageBuffer::from_fn(w, h, |_, _| {
                let v = next_rng(&mut rng);
                LumaA([v as u8, (v >> 8) as u8])
            });
            assert_all_ops_match_oracle(&luma_a);

            let rgb: RgbImage = ImageBuffer::from_fn(w, h, |_, _| {
                let v = next_rng(&mut rng);
                Rgb([v as u8, (v >> 8) as u8, (v >> 16) as u8])
            });
            assert_all_ops_match_oracle(&rgb);

            let rgba: RgbaImage = ImageBuffer::from_fn(w, h, |_, _| {
                let v = next_rng(&mut rng);
                Rgba([v as u8, (v >> 8) as u8, (v >> 16) as u8, (v >> 24) as u8])
            });
            assert_all_ops_match_oracle(&rgba);

            let rgb16: ImageBuffer<Rgb<u16>, Vec<u16>> = ImageBuffer::from_fn(w, h, |_, _| {
                let v = next_rng(&mut rng);
                Rgb([v as u16, (v >> 16) as u16, (v >> 32) as u16])
            });
            assert_all_ops_match_oracle(&rgb16);
        }

        // Bit-exact f32 verification including -0.0 and distinct subpixel patterns
        for &(w, h) in &[(1, 1), (3, 5), (9, 7), (17, 19)] {
            let rgba32f: Rgba32FImage = ImageBuffer::from_fn(w, h, |x, y| {
                let r = if (x + y) % 5 == 0 {
                    -0.0_f32
                } else {
                    x as f32 * 0.25
                };
                Rgba([r, y as f32 * -0.5, (x ^ y) as f32, 1.0])
            });
            let assert_f32_bits_eq = |actual: &Rgba32FImage, expected: &Rgba32FImage| {
                assert_eq!(actual.dimensions(), expected.dimensions());
                let actual_bits: Vec<u32> = actual.as_raw().iter().map(|v| v.to_bits()).collect();
                let exp_bits: Vec<u32> = expected.as_raw().iter().map(|v| v.to_bits()).collect();
                assert_eq!(actual_bits, exp_bits, "f32 bits diverged");
            };

            assert_f32_bits_eq(&rotate90(&rgba32f), &reference_rotate90(&rgba32f));
            assert_f32_bits_eq(&rotate180(&rgba32f), &reference_rotate180(&rgba32f));
            assert_f32_bits_eq(&rotate270(&rgba32f), &reference_rotate270(&rgba32f));
            assert_f32_bits_eq(
                &flip_horizontal(&rgba32f),
                &reference_flip_horizontal(&rgba32f),
            );
            assert_f32_bits_eq(&flip_vertical(&rgba32f), &reference_flip_vertical(&rgba32f));

            let mut ip = rgba32f.clone();
            rotate180_in_place(&mut ip);
            assert_f32_bits_eq(&ip, &reference_rotate180(&rgba32f));
            let mut ip = rgba32f.clone();
            flip_horizontal_in_place(&mut ip);
            assert_f32_bits_eq(&ip, &reference_flip_horizontal(&rgba32f));
            let mut ip = rgba32f.clone();
            flip_vertical_in_place(&mut ip);
            assert_f32_bits_eq(&ip, &reference_flip_vertical(&rgba32f));
        }
    }

    #[test]
    fn test_affine_subimage_preserves_surrounding_pixels_and_matches_oracle() {
        let mut rng = 0x1234_5678_9abc_def0_u64;
        let parent: RgbaImage = ImageBuffer::from_fn(45, 41, |_, _| {
            let v = next_rng(&mut rng);
            Rgba([v as u8, (v >> 8) as u8, (v >> 16) as u8, (v >> 24) as u8])
        });
        let rects = [
            Rect {
                x: 0,
                y: 0,
                width: 1,
                height: 1,
            },
            Rect {
                x: 5,
                y: 3,
                width: 1,
                height: 13,
            },
            Rect {
                x: 4,
                y: 7,
                width: 19,
                height: 1,
            },
            Rect {
                x: 3,
                y: 5,
                width: 17,
                height: 18,
            },
            Rect {
                x: 2,
                y: 4,
                width: 35,
                height: 33,
            },
        ];

        for rect in rects {
            let view = parent.view(rect);
            let exp_r90 = reference_rotate90(&*view);
            let exp_r180 = reference_rotate180(&*view);
            let exp_r270 = reference_rotate270(&*view);
            let exp_fh = reference_flip_horizontal(&*view);
            let exp_fv = reference_flip_vertical(&*view);

            assert_pixels_eq!(&rotate90(&*view), &exp_r90);
            assert_pixels_eq!(&rotate180(&*view), &exp_r180);
            assert_pixels_eq!(&rotate270(&*view), &exp_r270);
            assert_pixels_eq!(&flip_horizontal(&*view), &exp_fh);
            assert_pixels_eq!(&flip_vertical(&*view), &exp_fv);

            let check_in_place = |op_name: &str,
                                  expected: &RgbaImage,
                                  apply: fn(
                &mut crate::images::sub_image::SubImageInner<&mut RgbaImage>,
            )| {
                let mut buf = parent.clone();
                {
                    let mut sub = buf.sub_image(rect);
                    apply(&mut sub);
                }
                for y in 0..parent.height() {
                    for x in 0..parent.width() {
                        let in_rect = x >= rect.x
                            && x < rect.x + rect.width
                            && y >= rect.y
                            && y < rect.y + rect.height;
                        if in_rect {
                            assert_eq!(
                                buf.get_pixel(x, y),
                                expected.get_pixel(x - rect.x, y - rect.y),
                                "{op_name} mismatch inside subimage at ({x}, {y}) for {rect:?}"
                            );
                        } else {
                            assert_eq!(
                                buf.get_pixel(x, y),
                                parent.get_pixel(x, y),
                                "{op_name} modified surrounding pixel at ({x}, {y}) for {rect:?}"
                            );
                        }
                    }
                }
            };

            check_in_place("rotate180_in_place", &exp_r180, |sub| {
                rotate180_in_place(sub)
            });
            check_in_place("flip_horizontal_in_place", &exp_fh, |sub| {
                flip_horizontal_in_place(sub)
            });
            check_in_place("flip_vertical_in_place", &exp_fv, |sub| {
                flip_vertical_in_place(sub)
            });
        }
    }

    #[test]
    fn test_affine_oversized_raw_buffer_preserves_trailing_slack() {
        let w = 13u32;
        let h = 11u32;
        let pixel_bytes = (w * h * 3) as usize;
        let slack = [0xAA_u8; 37];
        let mut src_raw: Vec<u8> = (0..pixel_bytes).map(|i| (i * 29 + 7) as u8).collect();
        src_raw.extend_from_slice(&slack);
        let src: RgbImage = ImageBuffer::from_raw(w, h, src_raw).unwrap();

        let mut dst_rot_raw = vec![0u8; pixel_bytes];
        dst_rot_raw.extend_from_slice(&slack);
        let mut dst_rot: RgbImage = ImageBuffer::from_raw(h, w, dst_rot_raw).unwrap();
        rotate90_in(&src, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &reference_rotate90(&src));
        assert_eq!(&dst_rot.as_raw()[pixel_bytes..], &slack);

        rotate270_in(&src, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &reference_rotate270(&src));
        assert_eq!(&dst_rot.as_raw()[pixel_bytes..], &slack);

        let mut dst_same_raw = vec![0u8; pixel_bytes];
        dst_same_raw.extend_from_slice(&slack);
        let mut dst_same: RgbImage = ImageBuffer::from_raw(w, h, dst_same_raw).unwrap();
        rotate180_in(&src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_rotate180(&src));
        assert_eq!(&dst_same.as_raw()[pixel_bytes..], &slack);

        flip_horizontal_in(&src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_flip_horizontal(&src));
        assert_eq!(&dst_same.as_raw()[pixel_bytes..], &slack);

        flip_vertical_in(&src, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_flip_vertical(&src));
        assert_eq!(&dst_same.as_raw()[pixel_bytes..], &slack);

        let mut ip = src.clone();
        rotate180_in_place(&mut ip);
        assert_pixels_eq!(&ip, &reference_rotate180(&src));
        assert_eq!(&ip.as_raw()[pixel_bytes..], &slack);

        let mut ip = src.clone();
        flip_horizontal_in_place(&mut ip);
        assert_pixels_eq!(&ip, &reference_flip_horizontal(&src));
        assert_eq!(&ip.as_raw()[pixel_bytes..], &slack);

        let mut ip = src.clone();
        flip_vertical_in_place(&mut ip);
        assert_pixels_eq!(&ip, &reference_flip_vertical(&src));
        assert_eq!(&ip.as_raw()[pixel_bytes..], &slack);
    }

    #[test]
    fn test_affine_non_packed_and_custom_views_fall_back_with_exact_parity() {
        let base: RgbImage = ImageBuffer::from_fn(35, 33, |x, y| {
            Rgb([(x * 7) as u8, (y * 11) as u8, (x ^ y) as u8])
        });
        let opaque = CustomOpaqueImage {
            inner: base.clone(),
        };

        assert_pixels_eq!(&rotate90(&opaque), &reference_rotate90(&base));
        assert_pixels_eq!(&rotate180(&opaque), &reference_rotate180(&base));
        assert_pixels_eq!(&rotate270(&opaque), &reference_rotate270(&base));
        assert_pixels_eq!(&flip_horizontal(&opaque), &reference_flip_horizontal(&base));
        assert_pixels_eq!(&flip_vertical(&opaque), &reference_flip_vertical(&base));

        let mut ip = CustomOpaqueImage {
            inner: base.clone(),
        };
        rotate180_in_place(&mut ip);
        assert_pixels_eq!(&ip.inner, &reference_rotate180(&base));

        let mut ip = CustomOpaqueImage {
            inner: base.clone(),
        };
        flip_horizontal_in_place(&mut ip);
        assert_pixels_eq!(&ip.inner, &reference_flip_horizontal(&base));

        let mut ip = CustomOpaqueImage {
            inner: base.clone(),
        };
        flip_vertical_in_place(&mut ip);
        assert_pixels_eq!(&ip.inner, &reference_flip_vertical(&base));

        // Non-packed column-major FlatSamples view (width_stride != CHANNEL_COUNT)
        let samples: Vec<u8> = (0..(6 * 4 * 3) as u8).collect();
        let flat = FlatSamples {
            samples: samples.as_slice(),
            layout: SampleLayout {
                channels: 3,
                channel_stride: 1,
                width: 6,
                width_stride: 4 * 3,
                height: 4,
                height_stride: 3,
            },
            color_hint: None,
        };
        let col_view = flat.as_view::<Rgb<u8>>().unwrap();
        assert_pixels_eq!(&rotate90(&col_view), &reference_rotate90(&col_view));
        assert_pixels_eq!(&rotate180(&col_view), &reference_rotate180(&col_view));
        assert_pixels_eq!(&rotate270(&col_view), &reference_rotate270(&col_view));
        assert_pixels_eq!(
            &flip_horizontal(&col_view),
            &reference_flip_horizontal(&col_view)
        );
        assert_pixels_eq!(
            &flip_vertical(&col_view),
            &reference_flip_vertical(&col_view)
        );

        // 1-row FlatSamples view with height_stride == 0
        let single_row_samples: Vec<u8> = (0..(7 * 3) as u8).collect();
        let single_row_flat = FlatSamples {
            samples: single_row_samples.as_slice(),
            layout: SampleLayout {
                channels: 3,
                channel_stride: 1,
                width: 7,
                width_stride: 3,
                height: 1,
                height_stride: 0,
            },
            color_hint: None,
        };
        let single_row_view = single_row_flat.as_view::<Rgb<u8>>().unwrap();
        assert_pixels_eq!(
            &rotate90(&single_row_view),
            &reference_rotate90(&single_row_view)
        );
        assert_pixels_eq!(
            &flip_horizontal(&single_row_view),
            &reference_flip_horizontal(&single_row_view)
        );

        // Dimension mismatch returns DimensionMismatch error without mutating destination
        let sentinel = Rgb([42, 43, 44]);
        let mut wrong_dst = RgbImage::from_pixel(5, 5, sentinel);
        for err in [
            rotate90_in(&base, &mut wrong_dst),
            rotate180_in(&base, &mut wrong_dst),
            rotate270_in(&base, &mut wrong_dst),
            flip_horizontal_in(&base, &mut wrong_dst),
            flip_vertical_in(&base, &mut wrong_dst),
        ] {
            match err {
                Err(ImageError::Parameter(param)) => {
                    assert_eq!(param.kind(), ParameterErrorKind::DimensionMismatch);
                }
                other => panic!("expected DimensionMismatch error, got {other:?}"),
            }
        }
        assert!(wrong_dst.pixels().iter().all(|p| *p == sentinel));
    }

    #[test]
    fn test_generic_channel_helpers_match_coordinate_oracle() {
        let w = 19usize;
        let h = 17usize;
        let ch = 5usize;
        let src5: Vec<u8> = (0..w * h * ch)
            .map(|i| ((i * 37 + 11) % 251) as u8)
            .collect();
        let mut dst5_rot = vec![0u8; w * h * ch];
        super::rotate90_packed(&src5, w * ch, &mut dst5_rot, w, h, ch);
        for y in 0..h {
            for x in 0..w {
                let s = (y * w + x) * ch;
                let d = (x * h + (h - 1 - y)) * ch;
                assert_eq!(&dst5_rot[d..d + ch], &src5[s..s + ch]);
            }
        }
        super::rotate270_packed(&src5, w * ch, &mut dst5_rot, w, h, ch);
        for y in 0..h {
            for x in 0..w {
                let s = (y * w + x) * ch;
                let d = ((w - 1 - x) * h + y) * ch;
                assert_eq!(&dst5_rot[d..d + ch], &src5[s..s + ch]);
            }
        }
        let mut row5_out = vec![0u8; w * ch];
        super::copy_row_reversed(&src5[..w * ch], &mut row5_out, ch);
        let mut row5_ip = src5[..w * ch].to_vec();
        super::reverse_pixels(&mut row5_ip, ch);
        assert_eq!(row5_out, row5_ip);
        for x in 0..w {
            let s = (w - 1 - x) * ch;
            assert_eq!(&row5_out[x * ch..(x + 1) * ch], &src5[s..s + ch]);
        }
        let mut top5 = src5[..w * ch].to_vec();
        let mut bot5 = src5[w * ch..2 * w * ch].to_vec();
        let orig_top5 = top5.clone();
        let orig_bot5 = bot5.clone();
        super::swap_rows_reversed(&mut top5, &mut bot5, ch);
        for x in 0..w {
            let rev = (w - 1 - x) * ch;
            assert_eq!(&top5[x * ch..(x + 1) * ch], &orig_bot5[rev..rev + ch]);
            assert_eq!(&bot5[x * ch..(x + 1) * ch], &orig_top5[rev..rev + ch]);
        }
    }

    #[test]
    fn test_affine_uses_pixel_view_fast_path_without_per_pixel_trait_calls() {
        let base: RgbaImage = ImageBuffer::from_fn(37, 29, |x, y| {
            Rgba([
                (x * 7) as u8,
                (y * 13) as u8,
                ((x + y) * 5) as u8,
                ((x ^ y) | 1) as u8,
            ])
        });
        let counting = CountingPixelViewImage::new(base.clone());

        let mut dst_rot = RgbaImage::new(29, 37);
        rotate90_in(&counting, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &reference_rotate90(&base));
        rotate270_in(&counting, &mut dst_rot).unwrap();
        assert_pixels_eq!(&dst_rot, &reference_rotate270(&base));

        let mut dst_same = RgbaImage::new(37, 29);
        rotate180_in(&counting, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_rotate180(&base));
        flip_horizontal_in(&counting, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_flip_horizontal(&base));
        flip_vertical_in(&counting, &mut dst_same).unwrap();
        assert_pixels_eq!(&dst_same, &reference_flip_vertical(&base));

        assert_eq!(
            counting.get_pixel_calls.get(),
            0,
            "out-of-place affine ops fell back to get_pixel instead of to_pixel_view"
        );

        let mut counting_r180 = CountingPixelViewImage::new(base.clone());
        rotate180_in_place(&mut counting_r180);
        assert_pixels_eq!(&counting_r180.inner, &reference_rotate180(&base));
        assert_eq!(counting_r180.get_pixel_calls.get(), 0);
        assert_eq!(counting_r180.put_pixel_calls.get(), 0);

        let mut counting_fh = CountingPixelViewImage::new(base.clone());
        flip_horizontal_in_place(&mut counting_fh);
        assert_pixels_eq!(&counting_fh.inner, &reference_flip_horizontal(&base));
        assert_eq!(counting_fh.get_pixel_calls.get(), 0);
        assert_eq!(counting_fh.put_pixel_calls.get(), 0);

        let mut counting_fv = CountingPixelViewImage::new(base.clone());
        flip_vertical_in_place(&mut counting_fv);
        assert_pixels_eq!(&counting_fv.inner, &reference_flip_vertical(&base));
        assert_eq!(counting_fv.get_pixel_calls.get(), 0);
        assert_eq!(counting_fv.put_pixel_calls.get(), 0);
    }

    #[allow(clippy::type_complexity)]
    fn pixel_diffs<I, J, P>(left: &I, right: &J) -> Vec<((u32, u32, P), (u32, u32, P))>
    where
        I: GenericImage<Pixel = P>,
        J: GenericImage<Pixel = P>,
        P: Pixel + Eq,
    {
        left.pixels()
            .zip(right.pixels())
            .filter(|&(p, q)| p != q)
            .collect::<Vec<_>>()
    }
}
