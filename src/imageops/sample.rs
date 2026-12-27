//! Functions and filters for the sampling of pixels.
//!
//! Some of these functions assume structure of the `Pixel` type beyond the trait interface.
//! Generally: methods operating on individual channels have a limit of 4 channels.

// See http://cs.brown.edu/courses/cs123/lectures/08_Image_Processing_IV.pdf
// for some of the theory behind image scaling and convolution

use num_traits::{NumCast, ToPrimitive, Zero};
use std::f32;
use std::ops::Mul;

use crate::imageops::filter_1d::{
    filter_2d_sep_la, filter_2d_sep_la_f32, filter_2d_sep_la_u16, filter_2d_sep_plane,
    filter_2d_sep_plane_f32, filter_2d_sep_plane_u16, filter_2d_sep_rgb, filter_2d_sep_rgb_f32,
    filter_2d_sep_rgb_u16, filter_2d_sep_rgba, filter_2d_sep_rgba_f32, filter_2d_sep_rgba_u16,
    FilterImageSize,
};
use crate::images::buffer::{
    Gray16Image, Gray32FImage, GrayAlpha16Image, GrayAlpha32FImage, Rgb16Image, Rgba16Image,
};
use crate::primitive_sealed::NearestFrom;
use crate::traits::{Enlargeable, Pixel, Primitive};
use crate::utils::{clamp, is_integer, vec_try_with_capacity};
use crate::{
    DynamicImage, GenericImage, GenericImageView, GrayAlphaImage, GrayImage, ImageBuffer,
    Rgb32FImage, RgbImage, Rgba32FImage, RgbaImage,
};

const MAX_CHANNEL: usize = 4;

/// Available Sampling Filters.
///
/// ## Examples
///
/// To test the different sampling filters on a real example, you can find two
/// examples called
/// [`scaledown`](https://github.com/image-rs/image/tree/main/examples/scaledown)
/// and
/// [`scaleup`](https://github.com/image-rs/image/tree/main/examples/scaleup)
/// in the `examples` directory of the crate source code.
///
/// Here is a 3.58 MiB
/// [test image](https://github.com/image-rs/image/blob/main/examples/scaledown/test.jpg)
/// that has been scaled down to 300x225 px:
///
/// <!-- NOTE: To test new test images locally, replace the GitHub path with `../../../docs/` -->
/// <div style="display: flex; flex-wrap: wrap; align-items: flex-start;">
///   <div style="margin: 0 8px 8px 0;">
///     <img src="https://raw.githubusercontent.com/image-rs/image/main/examples/scaledown/scaledown-test-near.png" title="Nearest"><br>
///     Nearest Neighbor
///   </div>
///   <div style="margin: 0 8px 8px 0;">
///     <img src="https://raw.githubusercontent.com/image-rs/image/main/examples/scaledown/scaledown-test-tri.png" title="Triangle"><br>
///     Linear: Triangle
///   </div>
///   <div style="margin: 0 8px 8px 0;">
///     <img src="https://raw.githubusercontent.com/image-rs/image/main/examples/scaledown/scaledown-test-cmr.png" title="CatmullRom"><br>
///     Cubic: Catmull-Rom
///   </div>
///   <div style="margin: 0 8px 8px 0;">
///     <img src="https://raw.githubusercontent.com/image-rs/image/main/examples/scaledown/scaledown-test-gauss.png" title="Gaussian"><br>
///     Gaussian
///   </div>
///   <div style="margin: 0 8px 8px 0;">
///     <img src="https://raw.githubusercontent.com/image-rs/image/main/examples/scaledown/scaledown-test-lcz2.png" title="Lanczos3"><br>
///     Lanczos with window 3
///   </div>
/// </div>
///
/// ## Speed
///
/// Time required to create each of the examples above, tested on an Intel
/// i7-4770 CPU with Rust 1.37 in release mode:
///
/// <table style="width: auto;">
///   <tr>
///     <th>Nearest</th>
///     <td>31 ms</td>
///   </tr>
///   <tr>
///     <th>Triangle</th>
///     <td>414 ms</td>
///   </tr>
///   <tr>
///     <th>CatmullRom</th>
///     <td>817 ms</td>
///   </tr>
///   <tr>
///     <th>Gaussian</th>
///     <td>1180 ms</td>
///   </tr>
///   <tr>
///     <th>Lanczos3</th>
///     <td>1170 ms</td>
///   </tr>
/// </table>
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum FilterType {
    /// Nearest Neighbor
    Nearest,

    /// Linear Filter
    Triangle,

    /// Cubic Filter
    CatmullRom,

    /// Gaussian Filter
    Gaussian,

    /// Lanczos with window 3
    Lanczos3,
}

/// A Representation of a separable filter.
pub(crate) struct Filter<'a> {
    /// The filter's filter function.
    pub(crate) kernel: Box<dyn Fn(f32) -> f32 + 'a>,

    /// The window on which this filter operates.
    pub(crate) support: f32,
}

// sinc function: the ideal sampling filter.
fn sinc(t: f32) -> f32 {
    let a = t * f32::consts::PI;

    if t == 0.0 {
        1.0
    } else {
        a.sin() / a
    }
}

// lanczos kernel function. A windowed sinc function.
fn lanczos(x: f32, t: f32) -> f32 {
    if x.abs() < t {
        sinc(x) * sinc(x / t)
    } else {
        0.0
    }
}

// Calculate a splice based on the b and c parameters.
// from authors Mitchell and Netravali.
fn bc_cubic_spline(x: f32, b: f32, c: f32) -> f32 {
    let a = x.abs();

    let k = if a < 1.0 {
        (12.0 - 9.0 * b - 6.0 * c) * a.powi(3)
            + (-18.0 + 12.0 * b + 6.0 * c) * a.powi(2)
            + (6.0 - 2.0 * b)
    } else if a < 2.0 {
        (-b - 6.0 * c) * a.powi(3)
            + (6.0 * b + 30.0 * c) * a.powi(2)
            + (-12.0 * b - 48.0 * c) * a
            + (8.0 * b + 24.0 * c)
    } else {
        0.0
    };

    k / 6.0
}

/// The Gaussian Function.
/// ```r``` is the standard deviation.
pub(crate) fn gaussian(x: f32, r: f32) -> f32 {
    ((2.0 * f32::consts::PI).sqrt() * r).recip() * (-x.powi(2) / (2.0 * r.powi(2))).exp()
}

/// Calculate the lanczos kernel with a window of 3
pub(crate) fn lanczos3_kernel(x: f32) -> f32 {
    lanczos(x, 3.0)
}

/// Calculate the gaussian function with a
/// standard deviation of 0.5
pub(crate) fn gaussian_kernel(x: f32) -> f32 {
    gaussian(x, 0.5)
}

/// Calculate the Catmull-Rom cubic spline.
/// Also known as a form of `BiCubic` sampling in two dimensions.
pub(crate) fn catmullrom_kernel(x: f32) -> f32 {
    bc_cubic_spline(x, 0.0, 0.5)
}

/// Calculate the triangle function.
/// Also known as `BiLinear` sampling in two dimensions.
pub(crate) fn triangle_kernel(x: f32) -> f32 {
    if x.abs() < 1.0 {
        1.0 - x.abs()
    } else {
        0.0
    }
}

/// Calculate the box kernel.
/// Only pixels inside the box should be considered, and those
/// contribute equally.  So this method simply returns 1.
pub(crate) fn box_kernel(_x: f32) -> f32 {
    1.0
}

// Sample the rows of the supplied image using the provided filter.
//
// The height of the image remains unchanged.
// ```new_width``` is the desired width of the new image
// ```filter``` is the filter to use for sampling.
// ```image``` is not necessarily Rgba and the order of channels is passed through.
//
// Note: if an empty image is passed in, panics unless the image is truly empty.
//
// Note: this function processes pixels for the standard pixel types with up to 4 channels.
fn horizontal_sample<P, S>(
    image: &Rgba32FImage,
    new_width: u32,
    filter: &mut Filter,
) -> ImageBuffer<P, Vec<S>>
where
    P: Pixel<Subpixel = S>,
    S: Primitive,
{
    let (width, height) = image.dimensions();
    // This is protection against a memory usage similar to #2340. See `vertical_sample`.
    assert!(
        // Checks the implication: (width == 0) -> (height == 0)
        width != 0 || height == 0,
        "Unexpected prior allocation size. This case should have been handled by the caller"
    );

    let mut out = ImageBuffer::new(new_width, height);
    out.copy_color_space_from(image);

    let ratio = width as f32 / new_width as f32;
    let sratio = if ratio < 1.0 { 1.0 } else { ratio };
    let src_support = filter.support * sratio;

    let col_count = new_width as usize;
    let max_ks = (2.0 * src_support).ceil() as usize + 2;

    // Max memory usage for weights
    const MAX_WEIGHT_FLOATS: usize = 1 << 20; // 4MiB f32

    // Number of columns whose weights fit in the budget
    let batch_size = (MAX_WEIGHT_FLOATS / max_ks.max(1)).max(1).min(col_count);

    // Reusable buffers shared across batches
    let mut batch_ws: Vec<f32> = Vec::new();
    let mut batch_lefts: Vec<usize> =
        vec_try_with_capacity(batch_size).expect("capacity overflow in horizontal_sample");
    let mut batch_starts: Vec<usize> =
        vec_try_with_capacity(batch_size + 1).expect("capacity overflow in horizontal_sample");

    // Rgba32FImage per row
    let src_raw = image.subpixels();
    let src_stride = width as usize * MAX_CHANNEL;

    let nchannels = P::CHANNEL_COUNT as usize;
    let out_stride = col_count * nchannels;
    let out_raw = out.subpixels_mut();

    let mut batch_start = 0;
    while batch_start < col_count {
        let batch_end = batch_start.saturating_add(batch_size).min(col_count);

        // precompute weights for every column in this batch
        batch_ws.clear();
        batch_lefts.clear();
        batch_starts.clear();
        batch_starts.push(0);

        for outx in batch_start..batch_end {
            // Find the point in the input image corresponding to the centre
            // of the current pixel in the output image.
            // Use f64 to avoid precision loss for large dimensions
            let inputx = (outx as f64 + 0.5) * ratio as f64;

            // Left and right are slice bounds for the input pixels relevant
            // to the output pixel we are calculating.  Pixel x is relevant
            // if and only if (x >= left) && (x < right).

            // Invariant: 0 <= left < right <= width
            let left = clamp((inputx - src_support as f64) as u32, 0, width - 1);

            let right = (inputx + src_support as f64).ceil() as i64;
            let right = clamp(right, left as i64 + 1, width as i64) as u32;

            // Go back to left boundary of pixel, to properly compare with i
            // below, as the kernel treats the centre of a pixel as 0.
            let inputx = inputx as f32 - 0.5;

            batch_lefts.push(left as usize);
            let ws_start = batch_ws.len();
            let mut sum = 0.0;
            for i in left..right {
                let w = (filter.kernel)((i as f32 - inputx) / sratio);
                batch_ws.push(w);
                sum += w;
            }
            for w in batch_ws[ws_start..].iter_mut() {
                *w /= sum;
            }
            batch_starts.push(batch_ws.len());
        }

        // apply weights to every row in this batch
        for y in 0..height {
            let src_row = &src_raw[y as usize * src_stride..(y as usize + 1) * src_stride];
            let start = y as usize * out_stride + batch_start * nchannels;
            let end = y as usize * out_stride + batch_end * nchannels;
            let out_batch = &mut out_raw[start..end];

            for (b, dst) in out_batch.chunks_exact_mut(nchannels).enumerate() {
                let left = batch_lefts[b];
                let ws = &batch_ws[batch_starts[b]..batch_starts[b + 1]];

                let mut t = [0.0f32; MAX_CHANNEL];

                for (i, &w) in ws.iter().enumerate() {
                    let base = (left + i) * MAX_CHANNEL;
                    for (tc, src) in t.iter_mut().zip(&src_row[base..base + MAX_CHANNEL]) {
                        *tc += *src * w;
                    }
                }

                // Write directly to the output slice, bypassing put_pixel's bounds checks.
                for (&tc, pc) in t.iter().zip(dst.iter_mut()) {
                    *pc = S::clamp_nearest_from(tc);
                }
            }
        }

        batch_start = batch_end;
    }

    out
}

/// Linearly sample from an image using coordinates in [0, 1].
pub fn sample_bilinear<P: Pixel>(
    img: &impl GenericImageView<Pixel = P>,
    u: f32,
    v: f32,
) -> Option<P> {
    if ![u, v].iter().all(|c| (0.0..=1.0).contains(c)) {
        return None;
    }

    let (w, h) = img.dimensions();
    if w == 0 || h == 0 {
        return None;
    }

    let ui = w as f32 * u - 0.5;
    let vi = h as f32 * v - 0.5;
    interpolate_bilinear(
        img,
        ui.max(0.).min((w - 1) as f32),
        vi.max(0.).min((h - 1) as f32),
    )
}

/// Sample from an image using coordinates in [0, 1], taking the nearest coordinate.
pub fn sample_nearest<P: Pixel>(
    img: &impl GenericImageView<Pixel = P>,
    u: f32,
    v: f32,
) -> Option<P> {
    if ![u, v].iter().all(|c| (0.0..=1.0).contains(c)) {
        return None;
    }

    let (w, h) = img.dimensions();
    let ui = w as f32 * u - 0.5;
    let ui = ui.max(0.).min((w.saturating_sub(1)) as f32);

    let vi = h as f32 * v - 0.5;
    let vi = vi.max(0.).min((h.saturating_sub(1)) as f32);
    interpolate_nearest(img, ui, vi)
}

/// Sample from an image using coordinates in [0, w-1] and [0, h-1], taking the
/// nearest pixel.
///
/// Coordinates outside the image bounds will return `None`, however the
/// behavior for points within half a pixel of the image bounds may change in
/// the future.
pub fn interpolate_nearest<P: Pixel>(
    img: &impl GenericImageView<Pixel = P>,
    x: f32,
    y: f32,
) -> Option<P> {
    let (w, h) = img.dimensions();
    if w == 0 || h == 0 {
        return None;
    }
    if !(0.0..=((w - 1) as f32)).contains(&x) {
        return None;
    }
    if !(0.0..=((h - 1) as f32)).contains(&y) {
        return None;
    }

    Some(img.get_pixel(x.round() as u32, y.round() as u32))
}

/// Linearly sample from an image using coordinates in [0, w-1] and [0, h-1].
pub fn interpolate_bilinear<P: Pixel>(
    img: &impl GenericImageView<Pixel = P>,
    x: f32,
    y: f32,
) -> Option<P> {
    // assumption needed for correctness of pixel creation
    assert!(P::CHANNEL_COUNT as usize <= MAX_CHANNEL);

    let (w, h) = img.dimensions();
    if w == 0 || h == 0 {
        return None;
    }
    if !(0.0..=((w - 1) as f32)).contains(&x) {
        return None;
    }
    if !(0.0..=((h - 1) as f32)).contains(&y) {
        return None;
    }

    // keep these as integers, for fewer FLOPs
    let uf = x.floor() as u32;
    let vf = y.floor() as u32;
    let uc = (uf + 1).min(w - 1);
    let vc = (vf + 1).min(h - 1);

    // clamp coords to the range of the image
    let mut sxx = [[0.; MAX_CHANNEL]; MAX_CHANNEL];

    // do not use Array::map, as it can be slow with high stack usage,
    // for [[f32; MAX_CHANNEL4]; MAX_CHANNEL4].

    // convert samples to f32
    // currently rgba is the largest one,
    // so just store as many items as necessary,
    // because there's not a simple way to be generic over all of them.
    let mut compute = |u: u32, v: u32, i| {
        let s = img.get_pixel(u, v);
        for (j, c) in s.channels().iter().enumerate() {
            sxx[j][i] = c.to_f32().unwrap();
        }
        s
    };

    // hacky reuse since cannot construct a generic Pixel
    let mut out: P = compute(uf, vf, 0);
    compute(uf, vc, 1);
    compute(uc, vf, 2);
    compute(uc, vc, 3);

    // weights, the later two are independent from the first 2 for better vectorization.
    let ufw = x - uf as f32;
    let vfw = y - vf as f32;
    let ucw = (uf + 1) as f32 - x;
    let vcw = (vf + 1) as f32 - y;

    // https://en.wikipedia.org/wiki/Bilinear_interpolation#Weighted_mean
    // the distance between pixels is 1 so there is no denominator
    let wff = ucw * vcw;
    let wfc = ucw * vfw;
    let wcf = ufw * vcw;
    let wcc = ufw * vfw;
    // was originally assert, but is actually not a cheap computation
    debug_assert!(f32::abs((wff + wfc + wcf + wcc) - 1.) < 1e-3);

    for (i, c) in out.channels_mut().iter_mut().enumerate() {
        let v = wff * sxx[i][0] + wfc * sxx[i][1] + wcf * sxx[i][2] + wcc * sxx[i][3];
        // this rounding may introduce quantization errors,
        // Specifically what is meant is that many samples may deviate
        // from the mean value of the originals, but it's not possible to fix that.
        *c = <P::Subpixel as NearestFrom<f32>>::nearest_from(v);
    }

    Some(out)
}

// Sample the columns of the supplied image using the provided filter.
// The width of the image remains unchanged.
// ```new_height``` is the desired height of the new image
// ```filter``` is the filter to use for sampling.
// The return value is not necessarily Rgba, the underlying order of channels in ```image``` is
// preserved.
//
// Note: if an empty image is passed in, panics unless the image is truly empty.
fn vertical_sample<I, P, S>(image: &I, new_height: u32, filter: &mut Filter) -> Rgba32FImage
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive,
{
    let (width, height) = image.dimensions();

    // This is protection against a regression in memory usage such as #2340. Since the strategy to
    // deal with it depends on the caller it is a precondition of this function.
    assert!(
        // Checks the implication: (height == 0) -> (width == 0)
        height != 0 || width == 0,
        "Unexpected prior allocation size. This case should have been handled by the caller"
    );

    let mut out = ImageBuffer::new(width, new_height);
    out.copy_color_space_from(&image.buffer_with_dimensions(0, 0));
    let mut ws = Vec::new();

    let ratio = height as f32 / new_height as f32;
    let sratio = if ratio < 1.0 { 1.0 } else { ratio };
    let src_support = filter.support * sratio;

    for outy in 0..new_height {
        // For an explanation of this algorithm, see the comments
        // in horizontal_sample.
        let inputy = (outy as f32 + 0.5) * ratio;

        let left = (inputy - src_support).floor() as i64;
        let left = clamp(left, 0, <i64 as From<_>>::from(height) - 1) as u32;

        let right = (inputy + src_support).ceil() as i64;
        let right = clamp(
            right,
            <i64 as From<_>>::from(left) + 1,
            <i64 as From<_>>::from(height),
        ) as u32;

        let inputy = inputy - 0.5;

        ws.clear();
        let mut sum = 0.0;
        for i in left..right {
            let w = (filter.kernel)((i as f32 - inputy) / sratio);
            ws.push(w);
            sum += w;
        }
        for w in ws.iter_mut() {
            *w /= sum;
        }

        for x in 0..width {
            let mut pix = crate::Rgba([0.0; 4]);

            for (i, w) in ws.iter().enumerate() {
                let p = image.get_pixel(x, left + i as u32);

                for (tc, &c) in pix.channels_mut().iter_mut().zip(p.channels()) {
                    *tc += <f32 as NumCast>::from(c).unwrap() * w;
                }
            }

            out.put_pixel(x, outy, pix);
        }
    }

    out
}

/// Local struct for keeping track of pixel sums for fast thumbnail averaging
struct ThumbnailSum<S: Primitive + Enlargeable>([S::Larger; MAX_CHANNEL]);

impl<S: Primitive + Enlargeable> ThumbnailSum<S> {
    fn zeroed() -> Self {
        ThumbnailSum([S::Larger::zero(); MAX_CHANNEL])
    }

    fn sample_val(val: S) -> S::Larger {
        <S::Larger as NumCast>::from(val).unwrap()
    }

    fn add_pixel<P: Pixel<Subpixel = S>>(&mut self, pixel: P) {
        for (s, &c) in self.0.iter_mut().zip(pixel.channels()) {
            *s += Self::sample_val(c);
        }
    }
}

/// Accumulator for combining the average pixels of the sub-blocks of a large block.
///
/// `S::Larger` is only wide enough for the pixels of a block with at most 256x256
/// pixels. A large block can be split into far more sub-blocks than that, so their
/// averages are accumulated in wider types to avoid overflow.
enum ThumbnailWideSum {
    Unsigned([u128; MAX_CHANNEL]),
    Signed([i128; MAX_CHANNEL]),
    Float([f64; MAX_CHANNEL]),
}

impl ThumbnailWideSum {
    fn zeroed<S: Primitive>() -> Self {
        if !is_integer::<S>() {
            Self::Float([0.0; MAX_CHANNEL])
        } else if S::min_value() < S::zero() {
            Self::Signed([0; MAX_CHANNEL])
        } else {
            Self::Unsigned([0; MAX_CHANNEL])
        }
    }

    fn add_pixel<S: Primitive, P: Pixel<Subpixel = S>>(&mut self, pixel: P) {
        match self {
            Self::Unsigned(sums) => {
                for (s, &c) in sums.iter_mut().zip(pixel.channels()) {
                    *s += <u128 as NumCast>::from(c).unwrap();
                }
            }
            Self::Signed(sums) => {
                for (s, &c) in sums.iter_mut().zip(pixel.channels()) {
                    *s += <i128 as NumCast>::from(c).unwrap();
                }
            }
            Self::Float(sums) => {
                for (s, &c) in sums.iter_mut().zip(pixel.channels()) {
                    *s += <f64 as NumCast>::from(c).unwrap();
                }
            }
        }
    }

    fn average<P, S>(self, count: u64) -> P
    where
        P: Pixel<Subpixel = S>,
        S: Primitive + Enlargeable,
    {
        // Integer division truncates toward zero, so round to the nearest integer
        // by adding n/2 to nonnegative values and subtracting it from signed negative
        // values. Ties round away from zero. Floating point types do not need this.
        let rounded_avg = match self {
            Self::Unsigned(sums) => {
                let n: u128 = NumCast::from(count).unwrap();
                let round = n / 2;
                sums.map(|v| wide_to_subpixel::<S, _>((v + round) / n))
            }
            Self::Signed(sums) => {
                let n: i128 = NumCast::from(count).unwrap();
                sums.map(|v| wide_to_subpixel::<S, _>(rounded_div_signed(v, n)))
            }
            Self::Float(sums) => {
                let n = <f64 as NumCast>::from(count).unwrap();
                sums.map(|v| wide_to_subpixel::<S, _>(v / n))
            }
        };
        let used_channels: usize = (<P as Pixel>::CHANNEL_COUNT).min(4u8).into();
        *<P as Pixel>::from_slice(&rounded_avg[..used_channels])
    }
}

fn wide_to_subpixel<S: Primitive + Enlargeable, W: NumCast>(value: W) -> S {
    S::clamp_from(<S::Larger as NumCast>::from(value).unwrap())
}

/// Divides signed `sum` by positive `count`, rounding to the nearest integer with
/// ties rounded away from zero.
fn rounded_div_signed(sum: i128, count: i128) -> i128 {
    debug_assert!(count > 0);
    let round = count / 2;
    if sum < 0 {
        (sum - round) / count
    } else {
        (sum + round) / count
    }
}

/// Maps `index` in `0..=count` to the pixel boundary of the `index`-th part when
/// splitting the span `start..start + len` into `count` nearly equal parts.
///
/// Boundaries are computed from the span's original start, so adjacent parts share
/// their boundary exactly and differ in length by at most one pixel.
fn thumbnail_part_boundary(start: u32, len: u32, count: u32, index: u32) -> u32 {
    debug_assert!(count > 0);
    debug_assert!(index <= count);
    let offset = ((len as u64 * index as u64) / count as u64) as u32;
    start + offset
}

/// Resize the supplied image to the specific dimensions.
///
/// For downscaling, this method uses a fast integer algorithm where each source pixel contributes
/// to exactly one target pixel.  May give aliasing artifacts if new size is close to old size.
///
/// A source block with more than 65,536 pixels is approximated by averaging the averages
/// of nearly equal sub-blocks. This avoids accumulator overflow, but the result can differ
/// slightly from the exact average of all pixels in the block.
///
/// In case the current width is smaller than the new width or similar for the height, another
/// strategy is used instead.  For each pixel in the output, a rectangular region of the input is
/// determined, just as previously.  But when no input pixel is part of this region, the nearest
/// pixels are interpolated instead.
///
/// For speed reasons, all interpolation is performed linearly over the colour values.  It will not
/// take the pixel colour spaces into account.
pub fn thumbnail<I, P, S>(image: &I, new_width: u32, new_height: u32) -> ImageBuffer<P, Vec<S>>
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive + Enlargeable,
{
    // Maximum support channels for `ThumbnailSum`.
    assert!(P::CHANNEL_COUNT as usize <= MAX_CHANNEL);

    let (width, height) = image.dimensions();
    let mut out = image.buffer_with_dimensions(new_width, new_height);

    if height == 0 || width == 0 {
        return out;
    }

    let x_ratio = width as f32 / new_width as f32;
    let y_ratio = height as f32 / new_height as f32;

    for outy in 0..new_height {
        let bottomf = outy as f32 * y_ratio;
        let topf = bottomf + y_ratio;

        let bottom = clamp(bottomf.ceil() as u32, 0, height - 1);
        let top = clamp(topf.ceil() as u32, bottom, height);

        for outx in 0..new_width {
            let leftf = outx as f32 * x_ratio;
            let rightf = leftf + x_ratio;

            let left = clamp(leftf.ceil() as u32, 0, width - 1);
            let right = clamp(rightf.ceil() as u32, left, width);

            let avg = if bottom != top && left != right {
                thumbnail_sample_block(image, left, right, bottom, top)
            } else if bottom != top {
                // && left == right
                // In the first column we have left == 0 and right > ceil(y_scale) > 0 so this
                // assertion can never trigger.
                debug_assert!(
                    left > 0 && right > 0,
                    "First output column must have corresponding pixels"
                );

                let fraction_horizontal = (leftf.fract() + rightf.fract()) / 2.;
                thumbnail_sample_fraction_horizontal(
                    image,
                    right - 1,
                    fraction_horizontal,
                    bottom,
                    top,
                )
            } else if left != right {
                // && bottom == top
                // In the first line we have bottom == 0 and top > ceil(x_scale) > 0 so this
                // assertion can never trigger.
                debug_assert!(
                    bottom > 0 && top > 0,
                    "First output row must have corresponding pixels"
                );

                let fraction_vertical = (topf.fract() + bottomf.fract()) / 2.;
                thumbnail_sample_fraction_vertical(image, left, right, top - 1, fraction_vertical)
            } else {
                // bottom == top && left == right
                let fraction_horizontal = (topf.fract() + bottomf.fract()) / 2.;
                let fraction_vertical = (leftf.fract() + rightf.fract()) / 2.;

                thumbnail_sample_fraction_both(
                    image,
                    right - 1,
                    fraction_horizontal,
                    top - 1,
                    fraction_vertical,
                )
            };

            out.put_pixel(outx, outy, avg);
        }
    }

    out
}

/// Get a pixel for a thumbnail where the input window encloses at least a full pixel.
fn thumbnail_sample_block<I, P, S>(image: &I, left: u32, right: u32, bottom: u32, top: u32) -> P
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive + Enlargeable,
{
    let pixel_count: u64 = (right - left) as u64 * (top - bottom) as u64;

    // Crushing down huge images to very small thumbnails can result in overflow of `sum`.
    // This is especially a problem for u8 and u16. Their ::Larger is u32 for both.
    // This gives u8 a head room of 24 bits (which is enough to handle blocks with 2^24 pixels),
    // but u16 only has 16 bits (which is only enough for 2^16 pixels).
    // To prevent overflow even in edge cases, huge blocks are split into smaller blocks and
    // their averages combined in a wider accumulator. The split makes the result approximate.
    if pixel_count > 256 * 256 {
        // edge case where huge blocks need to be split into smaller blocks
        // Split the block into nearly equal sub-blocks of at most 256x256 pixels. This
        // keeps the area of the sub-blocks approximately equal, so their averages can be
        // combined with equal weight without biasing the result toward edge sub-blocks.
        // The areas can still differ slightly, and for integer samples each sub-block
        // average is rounded, so the combined result is an approximation of the exact
        // block average. For example, a 257x256 block is split into parts 128 and 129
        // pixels wide, which are still weighted equally.
        const STEP_SIZE: u32 = 256;
        let width = right - left;
        let height = top - bottom;
        let count_x = width.div_ceil(STEP_SIZE);
        let count_y = height.div_ceil(STEP_SIZE);
        let mut sum = ThumbnailWideSum::zeroed::<S>();

        for iy in 0..count_y {
            let y0 = thumbnail_part_boundary(bottom, height, count_y, iy);
            let y1 = thumbnail_part_boundary(bottom, height, count_y, iy + 1);
            for ix in 0..count_x {
                let x0 = thumbnail_part_boundary(left, width, count_x, ix);
                let x1 = thumbnail_part_boundary(left, width, count_x, ix + 1);
                let k = thumbnail_sample_block(image, x0, x1, y0, y1);
                sum.add_pixel(k);
            }
        }

        let part_count = count_x as u64 * count_y as u64;
        return sum.average(part_count);
    }

    // standard case where all pixels are summed directly
    let mut sum = ThumbnailSum::zeroed();
    for y in bottom..top {
        for x in left..right {
            let k = image.get_pixel(x, y);
            sum.add_pixel(k);
        }
    }

    let rounded_avg = if !is_integer::<S::Larger>() {
        let n = <S::Larger as NumCast>::from(pixel_count).unwrap();
        sum.0.map(|v| S::clamp_from(v / n))
    } else if S::min_value() < S::zero() {
        // Signed integer average: round to the nearest integer, with ties away from zero.
        let n: i128 = NumCast::from(pixel_count).unwrap();
        sum.0.map(|v| {
            let v: i128 = NumCast::from(v).unwrap();
            S::clamp_from(<S::Larger as NumCast>::from(rounded_div_signed(v, n)).unwrap())
        })
    } else {
        // Unsigned integer average: division truncates, so add n/2 to round to nearest.
        let n = <S::Larger as NumCast>::from(pixel_count).unwrap();
        let round = <S::Larger as NumCast>::from(n / NumCast::from(2).unwrap()).unwrap();
        sum.0.map(|v| S::clamp_from((v + round) / n))
    };
    let used_channels: usize = (<P as Pixel>::CHANNEL_COUNT).min(4u8).into();
    *<P as Pixel>::from_slice(&rounded_avg[..used_channels])
}

/// Get a thumbnail pixel where the input window encloses at least a vertical pixel.
fn thumbnail_sample_fraction_horizontal<I, P, S>(
    image: &I,
    left: u32,
    fraction_horizontal: f32,
    bottom: u32,
    top: u32,
) -> P
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive + Enlargeable,
{
    let fract = fraction_horizontal;

    let mut sum_left = ThumbnailSum::zeroed();
    let mut sum_right = ThumbnailSum::zeroed();
    for x in bottom..top {
        let k_left = image.get_pixel(left, x);
        sum_left.add_pixel(k_left);

        let k_right = image.get_pixel(left + 1, x);
        sum_right.add_pixel(k_right);
    }

    // Now we approximate: left/n*(1-fract) + right/n*fract
    let fact_right = fract / ((top - bottom) as f32);
    let fact_left = (1. - fract) / ((top - bottom) as f32);

    let mix_left_and_right = |leftv: S::Larger, rightv: S::Larger| {
        S::nearest_from(fact_left * leftv.to_f32().unwrap() + fact_right * rightv.to_f32().unwrap())
    };

    let left = sum_left.0;
    let right = sum_right.0;

    let mixed_sum = [
        mix_left_and_right(left[0], right[0]),
        mix_left_and_right(left[1], right[1]),
        mix_left_and_right(left[2], right[2]),
        mix_left_and_right(left[3], right[3]),
    ];

    let used_channels: usize = (<P as Pixel>::CHANNEL_COUNT).min(4u8).into();
    *<P as Pixel>::from_slice(&mixed_sum[..used_channels])
}

/// Get a thumbnail pixel where the input window encloses at least a horizontal pixel.
fn thumbnail_sample_fraction_vertical<I, P, S>(
    image: &I,
    left: u32,
    right: u32,
    bottom: u32,
    fraction_vertical: f32,
) -> P
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive + Enlargeable,
{
    let fract = fraction_vertical;

    let mut sum_bot = ThumbnailSum::zeroed();
    let mut sum_top = ThumbnailSum::zeroed();
    for x in left..right {
        let k_bot = image.get_pixel(x, bottom);
        sum_bot.add_pixel(k_bot);

        let k_top = image.get_pixel(x, bottom + 1);
        sum_top.add_pixel(k_top);
    }

    // Now we approximate: bot/n*fract + top/n*(1-fract)
    let fact_top = fract / ((right - left) as f32);
    let fact_bot = (1. - fract) / ((right - left) as f32);

    let mix_bot_and_top = |botv: S::Larger, topv: S::Larger| {
        S::nearest_from(fact_bot * botv.to_f32().unwrap() + fact_top * topv.to_f32().unwrap())
    };

    let bot = sum_bot.0;
    let top = sum_top.0;

    let mixed_sum = [
        mix_bot_and_top(bot[0], top[0]),
        mix_bot_and_top(bot[1], top[1]),
        mix_bot_and_top(bot[2], top[2]),
        mix_bot_and_top(bot[3], top[3]),
    ];

    let used_channels: usize = (<P as Pixel>::CHANNEL_COUNT).min(4u8).into();
    *<P as Pixel>::from_slice(&mixed_sum[..used_channels])
}

/// Get a single pixel for a thumbnail where the input window does not enclose any full pixel.
fn thumbnail_sample_fraction_both<I, P, S>(
    image: &I,
    left: u32,
    fraction_vertical: f32,
    bottom: u32,
    fraction_horizontal: f32,
) -> P
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive + Enlargeable,
{
    let k_bl = image.get_pixel(left, bottom);
    let k_tl = image.get_pixel(left, bottom + 1);
    let k_br = image.get_pixel(left + 1, bottom);
    let k_tr = image.get_pixel(left + 1, bottom + 1);

    let frac_v = fraction_vertical;
    let frac_h = fraction_horizontal;

    let fact_tr = frac_v * frac_h;
    let fact_tl = frac_v * (1. - frac_h);
    let fact_br = (1. - frac_v) * frac_h;
    let fact_bl = (1. - frac_v) * (1. - frac_h);

    let mix = |br: S, tr: S, bl: S, tl: S| {
        S::nearest_from(
            fact_br * br.to_f32().unwrap()
                + fact_tr * tr.to_f32().unwrap()
                + fact_bl * bl.to_f32().unwrap()
                + fact_tl * tl.to_f32().unwrap(),
        )
    };

    // Make a copy of any pixel, we'll fully overwrite it.
    let mut sum = k_br;

    for (i, ch) in sum.channels_mut().iter_mut().enumerate() {
        *ch = mix(
            k_br.channels()[i],
            k_tr.channels()[i],
            k_bl.channels()[i],
            k_tl.channels()[i],
        );
    }

    sum
}

/// Perform a 3x3 box filter on the supplied image.
///
/// # Arguments
///
/// * `image` - source image.
/// * `kernel` - is an array of the filter weights of length 9.
///
/// # Notes
///
/// This method typically assumes that the input is scene-linear light.
/// If it is not, color distortion may occur.
///
/// This operations uses the clamp/replicate abyss policy. I.e. `aaa|abcdef|fff`.
pub fn filter3x3<I, P, S>(image: &I, kernel: &[f32; 9]) -> ImageBuffer<P, Vec<S>>
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive,
{
    // The kernel's input positions relative to the current pixel.
    // Each coordinate -1, 0, 1 is offset by 1 to make them unsigned.
    let taps: &[(u32, u32)] = &[
        (0, 0),
        (1, 0),
        (2, 0),
        (0, 1),
        (1, 1),
        (2, 1),
        (0, 2),
        (1, 2),
        (2, 2),
    ];

    let (width, height) = image.dimensions();
    let mut out = image.buffer_like();
    if width == 0 || height == 0 {
        return out;
    }

    assert!(
        width < u32::MAX && height < u32::MAX,
        "Image dimensions too large"
    );

    let max = S::DEFAULT_MAX_VALUE;
    let max: f32 = NumCast::from(max).unwrap();

    let inverse_sum = match kernel.iter().sum() {
        0.0 => 1.0,
        sum => 1.0 / sum,
    };

    for y in 0..height {
        for x in 0..width {
            let mut t = [0.0; MAX_CHANNEL];

            // TODO: There is no need to recalculate the kernel for each pixel.
            // Only a subtract and addition is needed for pixels after the first
            // in each row.
            for (&k, &(a, b)) in kernel.iter().zip(taps.iter()) {
                // `x + a` won't overflow since x∈[0,u32::MAX-2] (because x < width < u32::MAX)
                // and a∈[0,2]. Similar for `y + b`.
                let x0 = (x + a).saturating_sub(1).min(width - 1);
                let y0 = (y + b).saturating_sub(1).min(height - 1);

                let p = image.get_pixel(x0, y0);

                for (tc, &c) in t.iter_mut().zip(p.channels()) {
                    *tc += <f32 as NumCast>::from(c).unwrap() * k;
                }
            }

            let channel_avg = t
                .map(|ti| ti * inverse_sum)
                .map(|ti| NumCast::from(clamp(ti, 0.0, max)).unwrap());

            let pix = *Pixel::from_slice(&channel_avg[..P::CHANNEL_COUNT as usize]);

            out.put_pixel(x, y, pix);
        }
    }

    out
}

/// Resize the supplied image to the specified dimensions.
///
/// # Arguments:
///
/// * `nwidth` - new image width.
/// * `nheight` - new image height.
/// * `filter` -  is the sampling filter to use, see [FilterType] for mor information.
///
/// This method assumes alpha pre-multiplication for images that contain non-constant alpha.
///
/// This method typically assumes that the input is scene-linear light.
/// If it is not, color distortion may occur.
pub fn resize<I: GenericImageView>(
    image: &I,
    nwidth: u32,
    nheight: u32,
    filter: FilterType,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    // Check if there is nothing to sample from.
    let is_empty = {
        let (width, height) = image.dimensions();
        width == 0 || height == 0
    };

    if is_empty {
        return image.buffer_with_dimensions(nwidth, nheight);
    }

    // check if the new dimensions are the same as the old. if they are, make a copy instead of resampling
    if (nwidth, nheight) == image.dimensions() {
        let mut tmp = image.buffer_like();
        tmp.copy_from(image, 0, 0).unwrap();
        return tmp;
    }

    let mut method = match filter {
        FilterType::Nearest => Filter {
            kernel: Box::new(box_kernel),
            support: 0.0,
        },
        FilterType::Triangle => Filter {
            kernel: Box::new(triangle_kernel),
            support: 1.0,
        },
        FilterType::CatmullRom => Filter {
            kernel: Box::new(catmullrom_kernel),
            support: 2.0,
        },
        FilterType::Gaussian => Filter {
            kernel: Box::new(gaussian_kernel),
            support: 3.0,
        },
        FilterType::Lanczos3 => Filter {
            kernel: Box::new(lanczos3_kernel),
            support: 3.0,
        },
    };

    // Note: tmp is not necessarily actually Rgba
    let tmp: Rgba32FImage = vertical_sample(image, nheight, &mut method);
    horizontal_sample(&tmp, nwidth, &mut method)
}

/// Performs a Gaussian blur on the supplied image.
///
/// # Arguments
///
/// * `radius` - Blurring window radius. These parameter controls directly the window size.
///   We choose visually optimal sigma for the given radius. To control sigma
///   directly use [DynamicImage::blur_advanced] instead.
///
/// Use [`crate::imageops::fast_blur()`] for a faster but less
/// accurate version.
/// This method assumes alpha pre-multiplication for images that contain non-constant alpha.
/// This method typically assumes that the input is scene-linear light.
/// If it is not, color distortion may occur.
pub fn blur<I: GenericImageView>(
    image: &I,
    radius: f32,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    gaussian_blur_indirect(image, GaussianBlurParameters::new_from_radius(radius))
}

/// Performs a Gaussian blur on the supplied image.
///
/// # Arguments
///
///  - `parameters` - see [GaussianBlurParameters] for more info.
///
/// This method assumes alpha pre-multiplication for images that contain non-constant alpha.
/// This method typically assumes that the input is scene-linear light.
/// If it is not, color distortion may occur.
pub fn blur_advanced<I: GenericImageView>(
    image: &I,
    parameters: GaussianBlurParameters,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    gaussian_blur_indirect(image, parameters)
}

fn get_gaussian_kernel_1d(width: usize, sigma: f32) -> Vec<f32> {
    let mut sum_norm: f32 = 0f32;
    let mut kernel = vec![0f32; width];
    let scale = 1f32 / (f32::sqrt(2f32 * f32::consts::PI) * sigma);
    let mean = (width / 2) as f32;

    for (x, weight) in kernel.iter_mut().enumerate() {
        let new_weight = f32::exp(-0.5f32 * f32::powf((x as f32 - mean) / sigma, 2.0f32)) * scale;
        *weight = new_weight;
        sum_norm += new_weight;
    }

    if sum_norm != 0f32 {
        let sum_scale = 1f32 / sum_norm;
        for weight in &mut kernel {
            *weight = weight.mul(sum_scale);
        }
    }

    kernel
}

/// Holds analytical gaussian blur representation
#[derive(Copy, Clone, PartialOrd, PartialEq)]
pub struct GaussianBlurParameters {
    /// X-axis kernel, must be odd
    x_axis_kernel_size: u32,
    /// X-axis sigma, must > 0, not subnormal, and not NaN
    ///
    /// Sigma controls how flat the sample is. A visually optimal sigma is around
    /// `window_size / 6`.
    /// When sigma is close to the window size, the sample becomes almost flat,
    /// behaving like a windowed average or a box blur.
    /// When sigma is close to 1, only center pixels are involved in windowing,
    /// so a smaller window is preferred in this case.
    x_axis_sigma: f32,
    /// Y-axis kernel, must be odd
    y_axis_kernel_size: u32,
    /// Y-axis sigma, must > 0, not subnormal, and not NaN
    ///
    /// Sigma controls how flat the sample is. A visually optimal sigma is around
    /// `window_size / 6`.
    /// When sigma is close to the window size, the sample becomes almost flat,
    /// behaving like a windowed average or a box blur.
    /// When sigma is close to 1, only center pixels are involved in windowing,
    /// so a smaller window is preferred in this case.
    y_axis_sigma: f32,
}

impl GaussianBlurParameters {
    /// Built-in smoothing kernel with size 3.
    pub const SMOOTHING_3: GaussianBlurParameters = GaussianBlurParameters {
        x_axis_kernel_size: 3,
        x_axis_sigma: 0.8,
        y_axis_kernel_size: 3,
        y_axis_sigma: 0.8,
    };

    /// Built-in smoothing kernel with size 5.
    pub const SMOOTHING_5: GaussianBlurParameters = GaussianBlurParameters {
        x_axis_kernel_size: 5,
        x_axis_sigma: 1.1,
        y_axis_kernel_size: 5,
        y_axis_sigma: 1.1,
    };

    /// Built-in smoothing kernel with size 7.
    pub const SMOOTHING_7: GaussianBlurParameters = GaussianBlurParameters {
        x_axis_kernel_size: 7,
        x_axis_sigma: 1.4,
        y_axis_kernel_size: 7,
        y_axis_sigma: 1.4,
    };

    /// Creates a new parameters set from radius only.
    pub fn new_from_radius(radius: f32) -> GaussianBlurParameters {
        // Previous implementation was allowing passing 0 so we'll allow here also.
        assert!(radius >= 0.0);
        if radius != 0. {
            assert!(
                radius.is_normal(),
                "Radius do not allow infinities, NaNs or subnormals"
            );
        }
        GaussianBlurParameters::new_from_kernel_size(radius * 2. + 1.)
    }

    /// Creates a new parameters set from kernel size only.
    ///
    /// Kernel size will be rounded to nearest odd, and used with fraction
    /// to compute accurate required sigma.
    pub fn new_from_kernel_size(kernel_size: f32) -> GaussianBlurParameters {
        assert!(
            kernel_size > 0.,
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        assert!(
            kernel_size.is_normal(),
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        let i_kernel_size = GaussianBlurParameters::round_to_nearest_odd(kernel_size);
        assert_ne!(i_kernel_size % 2, 0, "Kernel size must be odd");
        let v_sigma = GaussianBlurParameters::sigma_from_kernel_size(kernel_size);
        GaussianBlurParameters {
            x_axis_kernel_size: i_kernel_size,
            x_axis_sigma: v_sigma,
            y_axis_kernel_size: i_kernel_size,
            y_axis_sigma: v_sigma,
        }
    }

    /// Creates a new anisotropic parameter set from kernel sizes
    ///
    /// Kernel size will be rounded to nearest odd, and used with fraction
    /// to compute accurate required sigma.
    pub fn new_anisotropic_kernel_size(
        x_axis_kernel_size: f32,
        y_axis_kernel_size: f32,
    ) -> GaussianBlurParameters {
        assert!(
            x_axis_kernel_size > 0.,
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        assert!(
            y_axis_kernel_size.is_normal(),
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        assert!(
            y_axis_kernel_size > 0.,
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        assert!(
            y_axis_kernel_size.is_normal(),
            "Kernel size do not allow infinities, zeros, NaNs or subnormals or negatives"
        );
        let x_kernel_size = GaussianBlurParameters::round_to_nearest_odd(x_axis_kernel_size);
        assert_ne!(x_kernel_size % 2, 0, "Kernel size must be odd");
        let y_kernel_size = GaussianBlurParameters::round_to_nearest_odd(y_axis_kernel_size);
        assert_ne!(y_kernel_size % 2, 0, "Kernel size must be odd");
        let x_sigma = GaussianBlurParameters::sigma_from_kernel_size(x_axis_kernel_size);
        let y_sigma = GaussianBlurParameters::sigma_from_kernel_size(y_axis_kernel_size);
        GaussianBlurParameters {
            x_axis_kernel_size: x_kernel_size,
            x_axis_sigma: x_sigma,
            y_axis_kernel_size: y_kernel_size,
            y_axis_sigma: y_sigma,
        }
    }

    /// Creates a new parameters set from sigma only
    ///
    /// # Panics
    /// Panics if sigma is negative, NaN or infinity.
    pub fn new_from_sigma(sigma: f32) -> GaussianBlurParameters {
        assert!(
            sigma >= 0.0 && sigma.is_finite(),
            "Sigma must be non-negative and finite"
        );

        /// As sigma gets smaller, the blur kernel quickly approaches all zeros
        /// with the center being 1, which is an identity for 1D convolution.
        /// I.e. no blur. So we define a threshold for sigma below which we
        /// consider the blur to be an identity.
        ///
        /// Small sigma generally map to a 3x1 kernel. This kernel will have the
        /// values `[w, 1.0, w]` before normalization (ignoring shared factors),
        /// where `w = exp(-0.5 / pow(sigma, 2))`. If the sum of weights is
        /// rounded to 1, i.e. `1.0 + 2.0 * w == 1.0`, then w is small enough
        /// that the kernel is effectively an identity. So we pick this
        /// threshold as the largest sigma such that
        /// `1.0 + 2.0 * exp(-0.5 / pow(sigma, 2)) == 1.0` when rounded to f32
        /// precision.
        const IDENTITY_THRESHOLD: f32 = 0.16986436;
        if sigma < IDENTITY_THRESHOLD {
            // Any (normalized) kernel of size 1 is the identity, so sigma
            // doesn't matter. However, we pick sigma=1 to avoid  potential
            // issues with NaN, infinities, and subnormals.
            return GaussianBlurParameters {
                x_axis_kernel_size: 1,
                x_axis_sigma: 1.0,
                y_axis_kernel_size: 1,
                y_axis_sigma: 1.0,
            };
        }

        let kernel_size = GaussianBlurParameters::kernel_size_from_sigma(sigma);
        GaussianBlurParameters {
            x_axis_kernel_size: kernel_size,
            x_axis_sigma: sigma,
            y_axis_kernel_size: kernel_size,
            y_axis_sigma: sigma,
        }
    }

    #[inline]
    fn round_to_nearest_odd(x: f32) -> u32 {
        let n = x.round() as u32;
        if !n.is_multiple_of(2) {
            n
        } else {
            let lower = n - 1;
            let upper = n + 1;

            let dist_lower = (x - lower as f32).abs();
            let dist_upper = (x - upper as f32).abs();

            if dist_lower <= dist_upper {
                lower
            } else {
                upper
            }
        }
    }

    fn sigma_from_kernel_size(kernel_size: f32) -> f32 {
        let safe_kernel_size = if kernel_size <= 1. { 0.8 } else { kernel_size };
        // This formula finds a "optimal perceptual sigma" for a given kernel
        // size. It is also used by other libraries, such as OpenCV:
        // https://docs.opencv.org/4.x/d4/d86/group__imgproc__filter.html#gac05a120c1ae92a6060dd0db190a61afa
        0.3 * ((safe_kernel_size - 1.) * 0.5 - 1.) + 0.8
    }

    fn kernel_size_from_sigma(sigma: f32) -> u32 {
        // This uses the inverse of the formula in `sigma_from_kernel_size` to
        // find the kernel size for a given sigma. This isn't the only valid
        // choice. For example, OpenCV uses 6σ+1 as the kernel size. Both work.
        // Note that a kernel size of 6.666σ convers 99.91% of the Gaussian
        // distribution, resulting in a high-quality blur without ringing
        // artifacts.
        //
        // Some more details:
        // - The returned kernel size is at least 3. This is important for small
        //   sigmas, since a kernel size of 1 would no no blur at all.
        // - The `| 1` ensure that the returned kernel size is odd, which is
        //   required. In effect, even numbers are rounded up to the next odd
        //   number, which is the same as the behavior of `round_to_nearest_odd`.
        (6.66666 * sigma - 2.3333333).max(3.) as u32 | 1
    }
}

pub(crate) fn gaussian_blur_dyn_image(
    image: &DynamicImage,
    parameters: GaussianBlurParameters,
) -> DynamicImage {
    let x_axis_kernel = get_gaussian_kernel_1d(
        parameters.x_axis_kernel_size as usize,
        parameters.x_axis_sigma,
    );

    let y_axis_kernel = get_gaussian_kernel_1d(
        parameters.y_axis_kernel_size as usize,
        parameters.y_axis_sigma,
    );

    let filter_image_size = FilterImageSize {
        width: image.width() as usize,
        height: image.height() as usize,
    };

    let mut target = match image {
        DynamicImage::ImageLuma8(img) => {
            let mut dest_image = vec![0u8; img.subpixels().len()];
            filter_2d_sep_plane(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLuma8(
                GrayImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageLumaA8(img) => {
            let mut dest_image = vec![0u8; img.subpixels().len()];
            filter_2d_sep_la(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLumaA8(
                GrayAlphaImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgb8(img) => {
            let mut dest_image = vec![0u8; img.subpixels().len()];
            filter_2d_sep_rgb(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgb8(
                RgbImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgba8(img) => {
            let mut dest_image = vec![0u8; img.subpixels().len()];
            filter_2d_sep_rgba(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgba8(
                RgbaImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageLuma16(img) => {
            let mut dest_image = vec![0u16; img.subpixels().len()];
            filter_2d_sep_plane_u16(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLuma16(
                Gray16Image::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageLumaA16(img) => {
            let mut dest_image = vec![0u16; img.subpixels().len()];
            filter_2d_sep_la_u16(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLumaA16(
                GrayAlpha16Image::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgb16(img) => {
            let mut dest_image = vec![0u16; img.subpixels().len()];
            filter_2d_sep_rgb_u16(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgb16(
                Rgb16Image::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgba16(img) => {
            let mut dest_image = vec![0u16; img.subpixels().len()];
            filter_2d_sep_rgba_u16(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgba16(
                Rgba16Image::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageLuma32F(img) => {
            let mut dest_image = vec![0f32; img.len()];
            filter_2d_sep_plane_f32(
                img.as_raw(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLuma32F(
                Gray32FImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageLumaA32F(img) => {
            let mut dest_image = vec![0f32; img.len()];
            filter_2d_sep_la_f32(
                img.as_raw(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageLumaA32F(
                GrayAlpha32FImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgb32F(img) => {
            let mut dest_image = vec![0f32; img.subpixels().len()];
            filter_2d_sep_rgb_f32(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgb32F(
                Rgb32FImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
        DynamicImage::ImageRgba32F(img) => {
            let mut dest_image = vec![0f32; img.subpixels().len()];
            filter_2d_sep_rgba_f32(
                img.subpixels(),
                &mut dest_image,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
            DynamicImage::ImageRgba32F(
                Rgba32FImage::from_raw(img.width(), img.height(), dest_image).unwrap(),
            )
        }
    };

    // Must succeed.
    let _ = target.set_color_space(image.color_space());
    target
}

fn gaussian_blur_indirect<I: GenericImageView>(
    image: &I,
    parameters: GaussianBlurParameters,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    match I::Pixel::CHANNEL_COUNT {
        1 => gaussian_blur_indirect_impl::<I, 1>(image, parameters),
        2 => gaussian_blur_indirect_impl::<I, 2>(image, parameters),
        3 => gaussian_blur_indirect_impl::<I, 3>(image, parameters),
        4 => gaussian_blur_indirect_impl::<I, 4>(image, parameters),
        _ => unimplemented!(),
    }
}

fn gaussian_blur_indirect_impl<I: GenericImageView, const CN: usize>(
    image: &I,
    parameters: GaussianBlurParameters,
) -> ImageBuffer<I::Pixel, Vec<<I::Pixel as Pixel>::Subpixel>> {
    let mut transient = vec![0f32; image.width() as usize * image.height() as usize * CN];
    let transient_chunks = transient.as_chunks_mut::<CN>().0.iter_mut();
    for (pixel, dst) in image.pixels().zip(transient_chunks) {
        let px = pixel.2.channels();
        match CN {
            1 => {
                dst[0] = NumCast::from(px[0]).unwrap();
            }
            2 => {
                dst[0] = NumCast::from(px[0]).unwrap();
                dst[1] = NumCast::from(px[1]).unwrap();
            }
            3 => {
                dst[0] = NumCast::from(px[0]).unwrap();
                dst[1] = NumCast::from(px[1]).unwrap();
                dst[2] = NumCast::from(px[2]).unwrap();
            }
            4 => {
                dst[0] = NumCast::from(px[0]).unwrap();
                dst[1] = NumCast::from(px[1]).unwrap();
                dst[2] = NumCast::from(px[2]).unwrap();
                dst[3] = NumCast::from(px[3]).unwrap();
            }
            _ => unreachable!(),
        }
    }

    let mut transient_dst = vec![0.; image.width() as usize * image.height() as usize * CN];

    let x_axis_kernel = get_gaussian_kernel_1d(
        parameters.x_axis_kernel_size as usize,
        parameters.x_axis_sigma,
    );
    let y_axis_kernel = get_gaussian_kernel_1d(
        parameters.y_axis_kernel_size as usize,
        parameters.y_axis_sigma,
    );

    let filter_image_size = FilterImageSize {
        width: image.width() as usize,
        height: image.height() as usize,
    };

    match CN {
        1 => {
            filter_2d_sep_plane_f32(
                &transient,
                &mut transient_dst,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
        }
        2 => {
            filter_2d_sep_la_f32(
                &transient,
                &mut transient_dst,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
        }
        3 => {
            filter_2d_sep_rgb_f32(
                &transient,
                &mut transient_dst,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
        }
        4 => {
            filter_2d_sep_rgba_f32(
                &transient,
                &mut transient_dst,
                filter_image_size,
                &x_axis_kernel,
                &y_axis_kernel,
            )
            .unwrap();
        }
        _ => unreachable!(),
    }

    let mut out = image.buffer_like();
    let transient_dst_chunks = transient_dst.as_chunks_mut::<CN>().0.iter_mut();
    for (dst, src) in out.pixels_mut().iter_mut().zip(transient_dst_chunks) {
        let pix = src.map(NearestFrom::<f32>::nearest_from);
        *dst = *Pixel::from_slice(&pix);
    }

    out
}

/// Performs an unsharpen mask on the supplied image.
///
/// # Arguments:
///
/// * `sigma` - is the amount to blur the image by.
/// * `threshold` - is the threshold for minimal brightness change that will be sharpened.
///
/// This method typically assumes that the input is scene-linear light.
/// If it is not, color distortion may occur.
///
/// See [Digital unsharp masking](https://en.wikipedia.org/wiki/Unsharp_masking#Digital_unsharp_masking) for more information.
pub fn unsharpen<I, P, S>(image: &I, sigma: f32, threshold: i32) -> ImageBuffer<P, Vec<S>>
where
    I: GenericImageView<Pixel = P>,
    P: Pixel<Subpixel = S>,
    S: Primitive,
{
    let mut tmp = blur_advanced(image, GaussianBlurParameters::new_from_sigma(sigma));

    let max = S::DEFAULT_MAX_VALUE;
    let max: i32 = NumCast::from(max).unwrap();
    let (width, height) = image.dimensions();

    for y in 0..height {
        for x in 0..width {
            let a = image.get_pixel(x, y);
            let b = tmp.get_pixel_mut(x, y);

            let p = a.map2(b, |c, d| {
                let ic: i32 = NumCast::from(c).unwrap();
                let id: i32 = NumCast::from(d).unwrap();

                let diff = ic - id;

                if diff.abs() > threshold {
                    let e = clamp(ic + diff, 0, max); // FIXME what does this do for f32? clamp 0-1 integers??

                    NumCast::from(e).unwrap()
                } else {
                    c
                }
            });

            *b = p;
        }
    }

    tmp
}

#[cfg(test)]
mod tests {
    use super::{resize, sample_bilinear, sample_nearest, FilterType};
    use crate::{GenericImageView, ImageBuffer, RgbImage};
    #[cfg(feature = "benchmarks")]
    use test;

    #[bench]
    #[cfg(all(feature = "benchmarks", feature = "png"))]
    fn bench_resize(b: &mut test::Bencher) {
        use std::path::Path;
        let img = crate::open(Path::new("./examples/fractal.png")).unwrap();
        b.iter(|| {
            test::black_box(resize(&img, 200, 200, FilterType::Nearest));
        });
        b.bytes = 800 * 800 * 3 + 200 * 200 * 3;
    }

    #[test]
    #[cfg(feature = "png")]
    fn test_resize_same_size() {
        use std::path::Path;
        let img = crate::open(Path::new("./examples/fractal.png")).unwrap();
        let mut resized = img.clone();
        resized.resize(img.width(), img.height(), FilterType::Triangle);
        assert!(img.pixels().eq(resized.pixels()));
    }

    #[test]
    #[cfg(feature = "png")]
    fn test_sample_bilinear() {
        use std::path::Path;
        let img = crate::open(Path::new("./examples/fractal.png")).unwrap();
        assert!(sample_bilinear(&img, 0., 0.).is_some());
        assert!(sample_bilinear(&img, 1., 0.).is_some());
        assert!(sample_bilinear(&img, 0., 1.).is_some());
        assert!(sample_bilinear(&img, 1., 1.).is_some());
        assert!(sample_bilinear(&img, 0.5, 0.5).is_some());

        assert!(sample_bilinear(&img, 1.2, 0.5).is_none());
        assert!(sample_bilinear(&img, 0.5, 1.2).is_none());
        assert!(sample_bilinear(&img, 1.2, 1.2).is_none());

        assert!(sample_bilinear(&img, -0.1, 0.2).is_none());
        assert!(sample_bilinear(&img, 0.2, -0.1).is_none());
        assert!(sample_bilinear(&img, -0.1, -0.1).is_none());
    }
    #[test]
    #[cfg(feature = "png")]
    fn test_sample_nearest() {
        use std::path::Path;
        let img = crate::open(Path::new("./examples/fractal.png")).unwrap();
        assert!(sample_nearest(&img, 0., 0.).is_some());
        assert!(sample_nearest(&img, 1., 0.).is_some());
        assert!(sample_nearest(&img, 0., 1.).is_some());
        assert!(sample_nearest(&img, 1., 1.).is_some());
        assert!(sample_nearest(&img, 0.5, 0.5).is_some());

        assert!(sample_nearest(&img, 1.2, 0.5).is_none());
        assert!(sample_nearest(&img, 0.5, 1.2).is_none());
        assert!(sample_nearest(&img, 1.2, 1.2).is_none());

        assert!(sample_nearest(&img, -0.1, 0.2).is_none());
        assert!(sample_nearest(&img, 0.2, -0.1).is_none());
        assert!(sample_nearest(&img, -0.1, -0.1).is_none());
    }
    #[test]
    fn test_sample_bilinear_correctness() {
        use crate::Rgba;
        let img = ImageBuffer::from_fn(2, 2, |x, y| match (x, y) {
            (0, 0) => Rgba([255, 0, 0, 0]),
            (0, 1) => Rgba([0, 255, 0, 0]),
            (1, 0) => Rgba([0, 0, 255, 0]),
            (1, 1) => Rgba([0, 0, 0, 255]),
            _ => panic!(),
        });
        assert_eq!(sample_bilinear(&img, 0.5, 0.5), Some(Rgba([64; 4])));
        assert_eq!(sample_bilinear(&img, 0.0, 0.0), Some(Rgba([255, 0, 0, 0])));
        assert_eq!(sample_bilinear(&img, 0.0, 1.0), Some(Rgba([0, 255, 0, 0])));
        assert_eq!(sample_bilinear(&img, 1.0, 0.0), Some(Rgba([0, 0, 255, 0])));
        assert_eq!(sample_bilinear(&img, 1.0, 1.0), Some(Rgba([0, 0, 0, 255])));

        assert_eq!(
            sample_bilinear(&img, 0.5, 0.0),
            Some(Rgba([128, 0, 128, 0]))
        );
        assert_eq!(
            sample_bilinear(&img, 0.0, 0.5),
            Some(Rgba([128, 128, 0, 0]))
        );
        assert_eq!(
            sample_bilinear(&img, 0.5, 1.0),
            Some(Rgba([0, 128, 0, 128]))
        );
        assert_eq!(
            sample_bilinear(&img, 1.0, 0.5),
            Some(Rgba([0, 0, 128, 128]))
        );
    }
    #[bench]
    #[cfg(feature = "benchmarks")]
    fn bench_sample_bilinear(b: &mut test::Bencher) {
        use crate::Rgba;
        let img = ImageBuffer::from_fn(2, 2, |x, y| match (x, y) {
            (0, 0) => Rgba([255, 0, 0, 0]),
            (0, 1) => Rgba([0, 255, 0, 0]),
            (1, 0) => Rgba([0, 0, 255, 0]),
            (1, 1) => Rgba([0, 0, 0, 255]),
            _ => panic!(),
        });
        b.iter(|| {
            sample_bilinear(&img, test::black_box(0.5), test::black_box(0.5));
        });
    }
    #[test]
    fn test_sample_nearest_correctness() {
        use crate::Rgba;
        let img = ImageBuffer::from_fn(2, 2, |x, y| match (x, y) {
            (0, 0) => Rgba([255, 0, 0, 0]),
            (0, 1) => Rgba([0, 255, 0, 0]),
            (1, 0) => Rgba([0, 0, 255, 0]),
            (1, 1) => Rgba([0, 0, 0, 255]),
            _ => panic!(),
        });

        assert_eq!(sample_nearest(&img, 0.0, 0.0), Some(Rgba([255, 0, 0, 0])));
        assert_eq!(sample_nearest(&img, 0.0, 1.0), Some(Rgba([0, 255, 0, 0])));
        assert_eq!(sample_nearest(&img, 1.0, 0.0), Some(Rgba([0, 0, 255, 0])));
        assert_eq!(sample_nearest(&img, 1.0, 1.0), Some(Rgba([0, 0, 0, 255])));

        assert_eq!(sample_nearest(&img, 0.5, 0.5), Some(Rgba([0, 0, 0, 255])));
        assert_eq!(sample_nearest(&img, 0.5, 0.0), Some(Rgba([0, 0, 255, 0])));
        assert_eq!(sample_nearest(&img, 0.0, 0.5), Some(Rgba([0, 255, 0, 0])));
        assert_eq!(sample_nearest(&img, 0.5, 1.0), Some(Rgba([0, 0, 0, 255])));
        assert_eq!(sample_nearest(&img, 1.0, 0.5), Some(Rgba([0, 0, 0, 255])));
    }

    #[bench]
    #[cfg(all(feature = "benchmarks", feature = "tiff"))]
    fn bench_resize_same_size(b: &mut test::Bencher) {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/images/tiff/testsuite/mandrill.tiff"
        );
        let image = crate::open(path).unwrap();
        b.iter(|| {
            test::black_box(image.clone()).resize(
                image.width(),
                image.height(),
                FilterType::CatmullRom,
            );
        });
        b.bytes = u64::from(image.width() * image.height() * 3);
    }

    #[test]
    fn test_issue_186() {
        let img: RgbImage = ImageBuffer::new(100, 100);
        let _ = resize(&img, 50, 50, FilterType::Lanczos3);
    }

    #[bench]
    #[cfg(all(feature = "benchmarks", feature = "tiff"))]
    fn bench_thumbnail(b: &mut test::Bencher) {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/images/tiff/testsuite/mandrill.tiff"
        );
        let image = crate::open(path).unwrap();
        b.iter(|| {
            test::black_box(image.thumbnail(256, 256));
        });
        b.bytes = 512 * 512 * 4 + 256 * 256 * 4;
    }

    #[bench]
    #[cfg(all(feature = "benchmarks", feature = "tiff"))]
    fn bench_thumbnail_upsize(b: &mut test::Bencher) {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/images/tiff/testsuite/mandrill.tiff"
        );
        let image = crate::open(path).unwrap().thumbnail(256, 256);
        b.iter(|| {
            test::black_box(image.thumbnail(512, 512));
        });
        b.bytes = 512 * 512 * 4 + 256 * 256 * 4;
    }

    #[bench]
    #[cfg(all(feature = "benchmarks", feature = "tiff"))]
    fn bench_thumbnail_upsize_irregular(b: &mut test::Bencher) {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/images/tiff/testsuite/mandrill.tiff"
        );
        let image = crate::open(path).unwrap().thumbnail(193, 193);
        b.iter(|| {
            test::black_box(image.thumbnail(256, 256));
        });
        b.bytes = 193 * 193 * 4 + 256 * 256 * 4;
    }

    #[test]
    #[cfg(feature = "png")]
    fn resize_transparent_image() {
        use super::FilterType::{CatmullRom, Gaussian, Lanczos3, Nearest, Triangle};
        use crate::imageops::crop;
        use crate::math::Rect;
        use crate::RgbaImage;

        fn assert_resize(image: &RgbaImage, filter: FilterType) {
            let resized = resize(image, 16, 16, filter);
            let select = Rect::from_xy_ranges(5..11, 5..11);
            let cropped = crop(&resized, select).to_image();
            for pixel in cropped.pixels() {
                let alpha = pixel.0[3];
                assert!(
                    alpha != 254 && alpha != 253,
                    "alpha value: {alpha}, {filter:?}"
                );
            }
        }

        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/images/png/transparency/tp1n3p08.png"
        );
        let img = crate::open(path).unwrap();
        let rgba8 = img.as_rgba8().unwrap();
        let filters = &[Nearest, Triangle, CatmullRom, Gaussian, Lanczos3];
        for filter in filters {
            assert_resize(rgba8, *filter);
        }
    }

    #[test]
    fn bug_1600() {
        let image = crate::RgbaImage::from_raw(629, 627, vec![255; 629 * 627 * 4]).unwrap();
        let result = resize(&image, 22, 22, FilterType::Lanczos3);
        assert!(result.into_raw().into_iter().any(|c| c != 0));
    }

    #[test]
    fn issue_2340() {
        let empty = crate::GrayImage::from_raw(1 << 31, 0, vec![]).unwrap();
        // Really we're checking that no overflow / outsized allocation happens here.
        let result = resize(&empty, 1, 1, FilterType::Lanczos3);
        assert!(result.into_raw().into_iter().all(|c| c == 0));
        // With the previous strategy before the regression this would allocate 1TB of memory for a
        // temporary during the sampling evaluation.
        let result = resize(&empty, 256, 256, FilterType::Lanczos3);
        assert!(result.into_raw().into_iter().all(|c| c == 0));
    }

    #[test]
    fn issue_2340_refl() {
        // Tests the swapped coordinate version of `issue_2340`.
        let empty = crate::GrayImage::from_raw(0, 1 << 31, vec![]).unwrap();
        let result = resize(&empty, 1, 1, FilterType::Lanczos3);
        assert!(result.into_raw().into_iter().all(|c| c == 0));
        let result = resize(&empty, 256, 256, FilterType::Lanczos3);
        assert!(result.into_raw().into_iter().all(|c| c == 0));
    }

    #[test]
    fn thumbnail_huge_block() {
        // 4096 * 4113 * 255 barely overflows 2^32, so it would trigger a bug if large blocks were not handled
        let huge_u8 = ImageBuffer::from_pixel(4096, 4113, crate::Luma([255_u8]));
        assert_eq!(
            super::thumbnail(&huge_u8, 1, 1)[(0, 0)],
            crate::Luma([255_u8])
        );

        // 1024^2 * 65535 obviously overflows 2^32
        let huge_u16 = ImageBuffer::from_pixel(1024, 1024, crate::Luma([65535_u16]));
        assert_eq!(
            super::thumbnail(&huge_u16, 1, 1)[(0, 0)],
            crate::Luma([65535_u16])
        );
    }

    #[test]
    fn thumbnail_large_block_average() {
        let image = crate::GrayImage::from_fn(384, 256, |x, _| {
            if x < 256 {
                crate::Luma([255])
            } else {
                crate::Luma([0])
            }
        });
        assert_eq!(super::thumbnail(&image, 1, 1)[(0, 0)], crate::Luma([170]));

        let image16 = ImageBuffer::from_fn(384, 256, |x, _| {
            if x < 256 {
                crate::Luma([u16::MAX])
            } else {
                crate::Luma([0])
            }
        });
        assert_eq!(
            super::thumbnail(&image16, 1, 1)[(0, 0)],
            crate::Luma([43690])
        );

        let image32f = ImageBuffer::from_fn(384, 256, |x, _| {
            if x < 256 {
                crate::Luma([1.0_f32])
            } else {
                crate::Luma([0.0_f32])
            }
        });
        let average = super::thumbnail(&image32f, 1, 1)[(0, 0)].0[0];
        assert!(
            (average - 2.0 / 3.0).abs() < 1e-6,
            "unexpected float average: {average}"
        );
    }

    #[test]
    fn thumbnail_large_block_narrow() {
        let image = crate::GrayImage::from_pixel(513, 128, crate::Luma([73]));
        assert_eq!(super::thumbnail(&image, 1, 1)[(0, 0)], crate::Luma([73]));

        let transposed = crate::GrayImage::from_pixel(128, 513, crate::Luma([73]));
        assert_eq!(
            super::thumbnail(&transposed, 1, 1)[(0, 0)],
            crate::Luma([73])
        );
    }

    #[test]
    fn thumbnail_large_block_boundary() {
        for (width, height) in [(256, 256), (257, 256), (256, 257)] {
            let image = ImageBuffer::from_pixel(width, height, crate::Luma([100_u8]));
            assert_eq!(
                super::thumbnail(&image, 1, 1)[(0, 0)],
                crate::Luma([100_u8])
            );

            let image16 = ImageBuffer::from_pixel(width, height, crate::Luma([30000_u16]));
            assert_eq!(
                super::thumbnail(&image16, 1, 1)[(0, 0)],
                crate::Luma([30000_u16])
            );
        }
    }

    #[test]
    fn thumbnail_large_block_part_boundaries() {
        for len in [
            1_u32, 2, 255, 256, 257, 258, 384, 513, 1000, 65_537, 100_003,
        ] {
            let count = len.div_ceil(256);
            for start in [10, u32::MAX - len] {
                let mut previous = start;
                let mut previous_len = None;
                assert_eq!(super::thumbnail_part_boundary(start, len, count, 0), start);
                for index in 1..=count {
                    let boundary = super::thumbnail_part_boundary(start, len, count, index);
                    let part_len = boundary - previous;
                    assert!((1..=256).contains(&part_len));
                    if let Some(previous_len) = previous_len {
                        assert!(part_len.abs_diff(previous_len) <= 1);
                    }
                    previous_len = Some(part_len);
                    previous = boundary;
                }
                assert_eq!(previous, start + len);
            }
        }
    }

    #[test]
    fn thumbnail_large_block_negative() {
        for width in [256, 384, 512, 768] {
            let image = ImageBuffer::from_pixel(width, 256, crate::Luma([-10_i16]));
            assert_eq!(
                super::thumbnail(&image, 1, 1)[(0, 0)],
                crate::Luma([-10_i16]),
                "constant -10, width {width}"
            );
        }

        for width in [256, 384, 512, 768] {
            let image = ImageBuffer::from_pixel(width, 256, crate::Luma([i16::MIN]));
            assert_eq!(
                super::thumbnail(&image, 1, 1)[(0, 0)],
                crate::Luma([i16::MIN]),
                "constant i16::MIN, width {width}"
            );
        }

        let half = ImageBuffer::from_fn(2, 1, |x, _| {
            if x == 0 {
                crate::Luma([-10_i16])
            } else {
                crate::Luma([-11_i16])
            }
        });
        assert_eq!(
            super::thumbnail(&half, 1, 1)[(0, 0)],
            crate::Luma([-11_i16])
        );
    }

    #[test]
    fn thumbnail_large_block_second_output() {
        let image = crate::GrayImage::from_fn(768, 256, |x, _| {
            if (384..640).contains(&x) {
                crate::Luma([255])
            } else {
                crate::Luma([0])
            }
        });

        let small = super::thumbnail(&image, 2, 1);
        assert_eq!(small.dimensions(), (2, 1));
        assert_eq!(small[(0, 0)], crate::Luma([0]));
        assert_eq!(small[(1, 0)], crate::Luma([170]));
    }

    #[test]
    fn thumbnail_large_block_many_parts_16bit() {
        // More than 65,536 parts along one axis: 65,537 parts at the maximum u16
        // value sum to exactly u32::MAX, so using S::Larger would overflow when
        // adding the rounding bias.
        let image = ImageBuffer::from_pixel(16_777_218, 1, crate::Luma([u16::MAX]));
        assert_eq!(
            super::thumbnail(&image, 1, 1)[(0, 0)],
            crate::Luma([u16::MAX])
        );
    }

    #[test]
    fn resize_preserves_a_constant_image() {
        const FILTERS: [FilterType; 5] = [
            FilterType::Nearest,
            FilterType::Triangle,
            FilterType::CatmullRom,
            FilterType::Gaussian,
            FilterType::Lanczos3,
        ];

        for filter in FILTERS {
            for (width, height) in [(3, 5), (16, 12), (8, 8)] {
                let rgb = RgbImage::from_pixel(8, 8, crate::Rgb([10, 20, 30]));
                let out = resize(&rgb, width, height, filter);
                assert!(
                    out.pixels().iter().all(|p| *p == crate::Rgb([10, 20, 30])),
                    "{filter:?} Rgb8 {width}x{height}"
                );

                let rgba = crate::RgbaImage::from_pixel(8, 8, crate::Rgba([10, 20, 30, 40]));
                let out = resize(&rgba, width, height, filter);
                assert!(
                    out.pixels()
                        .iter()
                        .all(|p| *p == crate::Rgba([10, 20, 30, 40])),
                    "{filter:?} Rgba8 {width}x{height}"
                );

                let luma = crate::GrayImage::from_pixel(8, 8, crate::Luma([77]));
                let out = resize(&luma, width, height, filter);
                assert!(
                    out.pixels().iter().all(|p| *p == crate::Luma([77])),
                    "{filter:?} Luma8 {width}x{height}"
                );
            }
        }
    }
}
