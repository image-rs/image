//! Contains the generic `ImageBuffer` struct.
use num_traits::Zero;
use std::fmt;
use std::marker::PhantomData;
use std::ops::{Deref, DerefMut, Index, IndexMut, Range};
use std::path::Path;
use std::slice::{ChunksExact, ChunksExactMut};

use crate::color::{FromColor, FromPrimitive, Luma, LumaA, Rgb, Rgba};
use crate::error::{
    ImageResult, ParameterError, ParameterErrorKind, UnsupportedError, UnsupportedErrorKind,
};
use crate::flat::{FlatSamples, SampleLayout, ViewMutOfPixel, ViewOfPixel};
use crate::math::Rect;
use crate::metadata::cicp::{CicpApplicable, CicpPixelCast, CicpRgb, ColorComponentForCicp};
use crate::traits::{EncodableLayout, Pixel, PixelWithColorType};
use crate::{
    metadata::{Cicp, CicpColorPrimaries, CicpTransferCharacteristics, CicpTransform},
    save_buffer, save_buffer_with_format, write_buffer_with_format, ImageError,
};
use crate::{DynamicImage, GenericImage, GenericImageView, ImageEncoder, ImageFormat, Primitive};

/// Iterate over rows of an image
///
/// This iterator is created with [`ImageBuffer::rows`]. See its document for details.
pub struct Rows<'a, P: Pixel + 'a> {
    pixels: ChunksExact<'a, P>,
}

impl<'a, P: Pixel + 'a> Rows<'a, P> {
    /// Construct the iterator from image pixels. This is not public since it has a (hidden) panic
    /// condition. The `pixels` slice must be large enough so that all pixels are addressable.
    fn with_image(pixels: &'a [P], width: u32, height: u32) -> Self {
        assert_eq!(
            Some(pixels.len()),
            (width as usize).checked_mul(height as usize)
        );

        Rows {
            pixels: pixels.chunks_exact(width.max(1) as usize),
        }
    }
}

impl<'a, P: Pixel + 'a> Iterator for Rows<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = &'a [P];

    #[inline(always)]
    fn next(&mut self) -> Option<&'a [P]> {
        self.pixels.next()
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for Rows<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.pixels.len()
    }
}

impl<'a, P: Pixel + 'a> DoubleEndedIterator for Rows<'a, P>
where
    P::Subpixel: 'a,
{
    #[inline(always)]
    fn next_back(&mut self) -> Option<&'a [P]> {
        self.pixels.next_back()
    }
}

impl<P: Pixel> Clone for Rows<'_, P> {
    fn clone(&self) -> Self {
        Rows {
            pixels: self.pixels.clone(),
        }
    }
}

impl<P: Pixel> fmt::Debug for Rows<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("Rows")
            .field("pixels", &self.pixels)
            .finish()
    }
}

/// Iterate over mutable rows of an image
///
/// This iterator is created with [`ImageBuffer::rows_mut`]. See its document for details.
pub struct RowsMut<'a, P: Pixel + 'a> {
    pixels: ChunksExactMut<'a, P>,
}

impl<'a, P: Pixel + 'a> RowsMut<'a, P> {
    /// Construct the iterator from image pixels. This is not public since it has a (hidden) panic
    /// condition. The `pixels` slice must be large enough so that all pixels are addressable.
    fn with_image(pixels: &'a mut [P], width: u32, height: u32) -> Self {
        assert_eq!(
            Some(pixels.len()),
            (width as usize).checked_mul(height as usize)
        );

        RowsMut {
            pixels: pixels.chunks_exact_mut(width.max(1) as usize),
        }
    }
}

impl<'a, P: Pixel + 'a> Iterator for RowsMut<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = &'a mut [P];

    #[inline(always)]
    fn next(&mut self) -> Option<&'a mut [P]> {
        self.pixels.next()
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for RowsMut<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.pixels.len()
    }
}

impl<'a, P: Pixel + 'a> DoubleEndedIterator for RowsMut<'a, P>
where
    P::Subpixel: 'a,
{
    #[inline(always)]
    fn next_back(&mut self) -> Option<&'a mut [P]> {
        self.pixels.next_back()
    }
}

impl<P: Pixel> fmt::Debug for RowsMut<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("RowsMut")
            .field("pixels", &self.pixels)
            .finish()
    }
}

/// Enumerate the pixels of an image.
pub struct EnumeratePixels<'a, P: Pixel + 'a>
where
    <P as Pixel>::Subpixel: 'a,
{
    pixels: std::slice::Iter<'a, P>,
    x: u32,
    y: u32,
    width: u32,
}

impl<'a, P: Pixel + 'a> Iterator for EnumeratePixels<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = (u32, u32, &'a P);

    #[inline(always)]
    fn next(&mut self) -> Option<(u32, u32, &'a P)> {
        if self.x >= self.width {
            self.x = 0;
            self.y += 1;
        }
        let (x, y) = (self.x, self.y);
        self.x += 1;
        self.pixels.next().map(|p| (x, y, p))
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for EnumeratePixels<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.pixels.len()
    }
}

impl<P: Pixel> Clone for EnumeratePixels<'_, P> {
    fn clone(&self) -> Self {
        EnumeratePixels {
            pixels: self.pixels.clone(),
            ..*self
        }
    }
}

impl<P: Pixel> fmt::Debug for EnumeratePixels<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("EnumeratePixels")
            .field("pixels", &self.pixels)
            .field("x", &self.x)
            .field("y", &self.y)
            .field("width", &self.width)
            .finish()
    }
}

/// Enumerate the rows of an image.
pub struct EnumerateRows<'a, P: Pixel + 'a>
where
    <P as Pixel>::Subpixel: 'a,
{
    rows: Rows<'a, P>,
    y: u32,
    width: u32,
}

impl<'a, P: Pixel + 'a> Iterator for EnumerateRows<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = (u32, EnumeratePixels<'a, P>);

    #[inline(always)]
    fn next(&mut self) -> Option<(u32, EnumeratePixels<'a, P>)> {
        let y = self.y;
        self.y += 1;
        self.rows.next().map(|r| {
            (
                y,
                EnumeratePixels {
                    x: 0,
                    y,
                    width: self.width,
                    pixels: r.iter(),
                },
            )
        })
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for EnumerateRows<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.rows.len()
    }
}

impl<P: Pixel> Clone for EnumerateRows<'_, P> {
    fn clone(&self) -> Self {
        EnumerateRows {
            rows: self.rows.clone(),
            ..*self
        }
    }
}

impl<P: Pixel> fmt::Debug for EnumerateRows<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("EnumerateRows")
            .field("rows", &self.rows)
            .field("y", &self.y)
            .field("width", &self.width)
            .finish()
    }
}

/// Enumerate the pixels of an image.
pub struct EnumeratePixelsMut<'a, P: Pixel + 'a>
where
    <P as Pixel>::Subpixel: 'a,
{
    pixels: std::slice::IterMut<'a, P>,
    x: u32,
    y: u32,
    width: u32,
}

impl<'a, P: Pixel + 'a> Iterator for EnumeratePixelsMut<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = (u32, u32, &'a mut P);

    #[inline(always)]
    fn next(&mut self) -> Option<(u32, u32, &'a mut P)> {
        if self.x >= self.width {
            self.x = 0;
            self.y += 1;
        }
        let (x, y) = (self.x, self.y);
        self.x += 1;
        self.pixels.next().map(|p| (x, y, p))
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for EnumeratePixelsMut<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.pixels.len()
    }
}

impl<P: Pixel> fmt::Debug for EnumeratePixelsMut<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("EnumeratePixelsMut")
            .field("pixels", &self.pixels)
            .field("x", &self.x)
            .field("y", &self.y)
            .field("width", &self.width)
            .finish()
    }
}

/// Enumerate the rows of an image.
pub struct EnumerateRowsMut<'a, P: Pixel + 'a>
where
    <P as Pixel>::Subpixel: 'a,
{
    rows: RowsMut<'a, P>,
    y: u32,
    width: u32,
}

impl<'a, P: Pixel + 'a> Iterator for EnumerateRowsMut<'a, P>
where
    P::Subpixel: 'a,
{
    type Item = (u32, EnumeratePixelsMut<'a, P>);

    #[inline(always)]
    fn next(&mut self) -> Option<(u32, EnumeratePixelsMut<'a, P>)> {
        let y = self.y;
        self.y += 1;
        self.rows.next().map(|r| {
            (
                y,
                EnumeratePixelsMut {
                    x: 0,
                    y,
                    width: self.width,
                    pixels: r.iter_mut(),
                },
            )
        })
    }

    #[inline(always)]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.len();
        (len, Some(len))
    }
}

impl<'a, P: Pixel + 'a> ExactSizeIterator for EnumerateRowsMut<'a, P>
where
    P::Subpixel: 'a,
{
    fn len(&self) -> usize {
        self.rows.len()
    }
}

impl<P: Pixel> fmt::Debug for EnumerateRowsMut<'_, P>
where
    P: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("EnumerateRowsMut")
            .field("rows", &self.rows)
            .field("y", &self.y)
            .field("width", &self.width)
            .finish()
    }
}

/// Generic image buffer
///
/// This is an image parameterised by its Pixel types, represented by a width and height and a
/// container of channel data. It provides direct access to its pixels and implements the
/// [`GenericImageView`] and [`GenericImage`] traits. In many ways, this is the standard buffer
/// implementing those traits. Using this concrete type instead of a generic type parameter has
/// been shown to improve performance.
///
/// The crate defines a few type aliases with regularly used pixel types for your convenience, such
/// as [`RgbImage`], [`GrayImage`] etc.
///
/// To convert between images of different Pixel types use [`DynamicImage`].
///
/// You can retrieve a complete description of the buffer's layout and contents through
/// [`as_flat_samples`] and [`as_flat_samples_mut`]. This can be handy to also use the contents in
/// a foreign language, map it as a GPU host buffer or other similar tasks.
///
/// [`as_flat_samples`]: Self::as_flat_samples
/// [`as_flat_samples_mut`]: Self::as_flat_samples_mut
///
/// ## Examples
///
/// Create a simple canvas and paint a small cross.
///
/// ```
/// use image::{RgbImage, Rgb};
///
/// let mut img = RgbImage::new(32, 32);
///
/// for x in 15..=17 {
///     for y in 8..24 {
///         img.put_pixel(x, y, Rgb([255, 0, 0]));
///         img.put_pixel(y, x, Rgb([255, 0, 0]));
///     }
/// }
/// ```
///
/// Overlays an image on top of a larger background raster.
///
/// ```no_run
/// use image::{GenericImage, GenericImageView, ImageBuffer, open};
///
/// let on_top = open("path/to/some.png").unwrap().into_rgb8();
/// let mut img = ImageBuffer::from_fn(512, 512, |x, y| {
///     if (x + y) % 2 == 0 {
///         image::Rgb([0, 0, 0])
///     } else {
///         image::Rgb([255, 255, 255])
///     }
/// });
///
/// image::imageops::overlay(&mut img, &on_top, 128, 128);
/// ```
///
/// Convert an `RgbaImage` to a `GrayImage`.
///
/// ```no_run
/// use image::{open, DynamicImage};
///
/// let rgba = open("path/to/some.png").unwrap().into_rgba8();
/// let gray = DynamicImage::ImageRgba8(rgba).into_luma8();
/// ```
#[derive(Hash, PartialEq, Eq)]
pub struct ImageBuffer<P: Pixel, Container> {
    width: u32,
    height: u32,
    _phantom: PhantomData<P>,
    color: CicpRgb,
    data: Container,
}

// generic implementation, shared along all image buffers
impl<P, Container> ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]>,
{
    /// Constructs a buffer from a generic container
    /// (for example a `Vec` or a slice)
    ///
    /// Returns `None` if the container is not big enough (including when the image dimensions
    /// necessitate an allocation of more bytes than supported by the container).
    pub fn from_raw(width: u32, height: u32, buf: Container) -> Option<ImageBuffer<P, Container>> {
        if Self::check_image_fits(width, height, buf.len()) {
            Some(ImageBuffer {
                data: buf,
                width,
                height,
                color: Cicp::SRGB.into_rgb(),
                _phantom: PhantomData,
            })
        } else {
            None
        }
    }

    /// Returns the underlying raw buffer
    pub fn into_raw(self) -> Container {
        self.data
    }

    /// Returns the underlying raw buffer
    pub fn as_raw(&self) -> &Container {
        &self.data
    }

    /// The width and height of this image.
    pub fn dimensions(&self) -> (u32, u32) {
        (self.width, self.height)
    }

    /// The width of this image.
    pub fn width(&self) -> u32 {
        self.width
    }

    /// The height of this image.
    pub fn height(&self) -> u32 {
        self.height
    }

    /// Returns a slice of the subpixels of this image.
    ///
    /// This is guaranteed to contain exactly `width * height * channels` subpixels.
    #[doc(alias = "channels")]
    pub fn subpixels(&self) -> &[P::Subpixel] {
        let len = Self::image_buffer_len(self.width, self.height).unwrap();
        &self.data[..len]
    }

    /// Returns a slice for the pixels of this image.
    ///
    /// The index order is x = 0 to width then y = 0 to height.
    ///
    /// This is guaranteed to contain exactly `width * height` subpixels.
    pub fn pixels(&self) -> &[P] {
        let subpixels = self.subpixels();
        <P as Pixel>::pixels_from_channels(subpixels)
    }

    /// Returns an iterator over the rows of this image.
    ///
    /// Only non-empty rows can be iterated in this manner. In particular the iterator will not
    /// yield any item when the width of the image is `0` or a pixel type without any channels is
    /// used. This ensures that its length can always be represented by `usize`.
    pub fn rows(&self) -> Rows<'_, P> {
        Rows::with_image(self.pixels(), self.width, self.height)
    }

    /// Enumerates over the pixels of the image.
    /// The iterator yields the coordinates of each pixel
    /// along with a reference to them.
    /// The iteration order is x = 0 to width then y = 0 to height
    /// Starting from the top left.
    pub fn enumerate_pixels(&self) -> EnumeratePixels<'_, P> {
        EnumeratePixels {
            pixels: self.pixels().iter(),
            x: 0,
            y: 0,
            width: self.width,
        }
    }

    /// Enumerates over the rows of the image.
    /// The iterator yields the y-coordinate of each row
    /// along with a reference to them.
    pub fn enumerate_rows(&self) -> EnumerateRows<'_, P> {
        EnumerateRows {
            rows: self.rows(),
            y: 0,
            width: self.width,
        }
    }

    /// Gets a reference to the pixel at location `(x, y)`
    ///
    /// # Panics
    ///
    /// Panics if `(x, y)` is out of the bounds `(width, height)`.
    #[inline]
    #[track_caller]
    pub fn get_pixel(&self, x: u32, y: u32) -> &P {
        match self.pixel_indices(x, y) {
            None => panic!(
                "Image index {:?} out of bounds {:?}",
                (x, y),
                (self.width, self.height)
            ),
            Some(pixel_indices) => <P as Pixel>::from_slice(&self.data[pixel_indices]),
        }
    }

    /// Gets a reference to the pixel at location `(x, y)` or returns `None` if
    /// the index is out of the bounds `(width, height)`.
    pub fn get_pixel_checked(&self, x: u32, y: u32) -> Option<&P> {
        let range = self.pixel_indices(x, y)?;
        self.data.get(range).map(<P as Pixel>::from_slice)
    }

    /// Test that the image fits inside the buffer.
    ///
    /// Verifies that the maximum image of pixels inside the bounds is smaller than the provided
    /// length. Note that as a corrolary we also have that the index calculation of pixels inside
    /// the bounds will not overflow.
    fn check_image_fits(width: u32, height: u32, len: usize) -> bool {
        let checked_len = Self::image_buffer_len(width, height);
        checked_len.is_some_and(|min_len| min_len <= len)
    }

    fn image_buffer_len(width: u32, height: u32) -> Option<usize> {
        Some(<P as Pixel>::CHANNEL_COUNT as usize)
            .and_then(|size| size.checked_mul(width as usize))
            .and_then(|size| size.checked_mul(height as usize))
    }

    #[inline(always)]
    fn pixel_indices(&self, x: u32, y: u32) -> Option<Range<usize>> {
        if x >= self.width || y >= self.height {
            return None;
        }

        Some(self.pixel_indices_unchecked(x, y))
    }

    #[inline(always)]
    fn pixel_indices_unchecked(&self, x: u32, y: u32) -> Range<usize> {
        let no_channels = <P as Pixel>::CHANNEL_COUNT as usize;
        // If in bounds, this can't overflow as we have tested that at construction!
        let min_index = (y as usize * self.width as usize + x as usize) * no_channels;
        min_index..min_index + no_channels
    }

    /// Get the format of the buffer when viewed as a matrix of samples.
    pub fn sample_layout(&self) -> SampleLayout {
        // None of these can overflow, as all our memory is addressable.
        SampleLayout::row_major_packed(<P as Pixel>::CHANNEL_COUNT, self.width, self.height)
    }

    /// Return the raw sample buffer with its stride and dimension information.
    ///
    /// The returned buffer is guaranteed to be well formed in all cases. It is laid out by
    /// colors, width then height, meaning `channel_stride <= width_stride <= height_stride`. All
    /// strides are in numbers of elements but those are mostly `u8` in which case the strides are
    /// also byte strides.
    pub fn into_flat_samples(self) -> FlatSamples<Container>
    where
        Container: AsRef<[P::Subpixel]>,
    {
        // None of these can overflow, as all our memory is addressable.
        let layout = self.sample_layout();
        FlatSamples {
            samples: self.data,
            layout,
            color_hint: None, // TODO: the pixel type might contain P::COLOR_TYPE if it satisfies PixelWithColorType
        }
    }

    /// Return a view on the raw sample buffer.
    ///
    /// See [`into_flat_samples`](#method.into_flat_samples) for more details.
    pub fn as_flat_samples(&self) -> FlatSamples<&[P::Subpixel]> {
        let layout = self.sample_layout();
        FlatSamples {
            samples: self.data.as_ref(),
            layout,
            color_hint: None, // TODO: the pixel type might contain P::COLOR_TYPE if it satisfies PixelWithColorType
        }
    }

    /// Return an image view on the raw sample buffer.
    ///
    /// This is related to [`Self::into_flat_samples`] and [`Self::as_flat_samples`] while
    /// encapsulating the conversion into an implementation of [`GenericImageView`]. In contrast to
    /// the generic [`GenericImageView::to_pixel_view`] this is not fallible.
    ///
    /// The result is similar to a [`crate::SubImage`] created from [`GenericImageView::try_view`]
    /// but unlike that generic type it is not strongly tied to the `Self` type and underlying
    /// buffer used.
    ///
    /// # Usage
    ///
    /// ```
    /// use image::{RgbImage, GenericImageView, Rgb};
    ///
    /// let mut img = RgbImage::from_pixel(16, 16, Rgb([0xff, 0xab, 0xcd]));
    /// let strided = img.as_pixel_view();
    ///
    /// // This borrows `img` and is still a `GenericImageView`.
    /// assert_eq!(strided.get_pixel(8, 8), Rgb([0xff, 0xab, 0xcd]));
    /// ```
    pub fn as_pixel_view(&self) -> ViewOfPixel<'_, P> {
        self.as_flat_samples()
            .into_view()
            .expect("buffer always uses a non-overlapping strided layout")
    }

    /// Return a mutable view on the raw sample buffer.
    ///
    /// See [`into_flat_samples`](#method.into_flat_samples) for more details.
    pub fn as_flat_samples_mut(&mut self) -> FlatSamples<&mut [P::Subpixel]>
    where
        Container: DerefMut<Target = [P::Subpixel]>,
    {
        let layout = self.sample_layout();
        FlatSamples {
            samples: self.data.as_mut(),
            layout,
            color_hint: None, // TODO: the pixel type might contain P::COLOR_TYPE if it satisfies PixelWithColorType
        }
    }

    /// Return a mutable image view on the raw sample buffer.
    ///
    /// This is related to [`Self::into_flat_samples`] and [`Self::as_flat_samples_mut`] while still
    /// encapsulating the conversion into an implementation of [`GenericImage`]. In contrast to the
    /// generic [`GenericImage::to_pixel_view_mut`] this is not fallible.
    ///
    /// The result is similar to a [`crate::SubImage`] created from [`GenericImage::sub_image`] but
    /// unlike that generic type it is not strongly tied to the `Self` type and underlying buffer
    /// used.
    ///
    /// # Usage
    ///
    /// ```
    /// use image::{RgbImage, GenericImage, Rgb};
    ///
    /// let mut img = RgbImage::from_pixel(16, 16, Rgb([0xff, 0xab, 0xcd]));
    /// let mut strided = img.as_pixel_view_mut();
    ///
    /// // This borrows `img` and is still a `GenericImage` (and a view).
    /// strided.put_pixel(8, 8, Rgb([0x00, 0x00, 0x00]));
    /// ```
    pub fn as_pixel_view_mut(&mut self) -> ViewMutOfPixel<'_, P>
    where
        Container: DerefMut<Target = [P::Subpixel]>,
    {
        self.as_flat_samples_mut()
            .into_view_mut()
            .expect("buffer always uses a non-overlapping strided layout")
    }

    /// Extract the alpha channel as a Luma image.
    ///
    /// If the pixel does not have an alpha channel, the value is filled with a fully opaque mask
    /// using the maximum value of the corresponding subpixel type.
    pub fn to_alpha_mask(&self) -> ImageBuffer<Luma<P::Subpixel>, Vec<P::Subpixel>> {
        let pixels = self.pixels().iter();

        let mask = if P::HAS_ALPHA {
            assert!(
                P::CHANNEL_COUNT > 0,
                "Pixel with zero channels indicated an alpha channel"
            );

            pixels.map(|p| p.alpha()).collect()
        } else {
            vec![<P::Subpixel as Primitive>::DEFAULT_MAX_VALUE; pixels.len()]
        };

        ImageBuffer::from_vec(self.width, self.height, mask)
            .expect("used the right pixel and channel count")
    }
}

impl<P, Container> ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]> + DerefMut,
{
    /// Returns a mutable slice of the subpixels of this image.
    ///
    /// This is guaranteed to contain exactly `width * height * channels` subpixels.
    pub fn subpixels_mut(&mut self) -> &mut [P::Subpixel] {
        let len = Self::image_buffer_len(self.width, self.height).unwrap();
        &mut self.data[..len]
    }

    /// Returns a mutable slice of the pixels of this image.
    ///
    /// This is guaranteed to contain exactly `width * height` pixels.
    pub fn pixels_mut(&mut self) -> &mut [P] {
        let subpixels = self.subpixels_mut();
        <P as Pixel>::pixels_from_channels_mut(subpixels)
    }

    /// Returns an iterator over the mutable rows of this image.
    ///
    /// Only non-empty rows can be iterated in this manner. In particular the iterator will not
    /// yield any item when the width of the image is `0` or a pixel type without any channels is
    /// used. This ensures that its length can always be represented by `usize`.
    pub fn rows_mut(&mut self) -> RowsMut<'_, P> {
        let width = self.width;
        let height = self.height;
        RowsMut::with_image(self.pixels_mut(), width, height)
    }

    /// Enumerates over the pixels of the image.
    /// The iterator yields the coordinates of each pixel
    /// along with a mutable reference to them.
    pub fn enumerate_pixels_mut(&mut self) -> EnumeratePixelsMut<'_, P> {
        let width = self.width;
        EnumeratePixelsMut {
            pixels: self.pixels_mut().iter_mut(),
            x: 0,
            y: 0,
            width,
        }
    }

    /// Enumerates over the rows of the image.
    /// The iterator yields the y-coordinate of each row
    /// along with a mutable reference to them.
    pub fn enumerate_rows_mut(&mut self) -> EnumerateRowsMut<'_, P> {
        let width = self.width;
        EnumerateRowsMut {
            rows: self.rows_mut(),
            y: 0,
            width,
        }
    }

    /// Gets a reference to the mutable pixel at location `(x, y)`
    ///
    /// # Panics
    ///
    /// Panics if `(x, y)` is out of the bounds `(width, height)`.
    #[inline]
    #[track_caller]
    pub fn get_pixel_mut(&mut self, x: u32, y: u32) -> &mut P {
        match self.pixel_indices(x, y) {
            None => panic!(
                "Image index {:?} out of bounds {:?}",
                (x, y),
                (self.width, self.height)
            ),
            Some(pixel_indices) => <P as Pixel>::from_slice_mut(&mut self.data[pixel_indices]),
        }
    }

    /// Gets a reference to the mutable pixel at location `(x, y)` or returns
    /// `None` if the index is out of the bounds `(width, height)`.
    pub fn get_pixel_mut_checked(&mut self, x: u32, y: u32) -> Option<&mut P> {
        let range = self.pixel_indices(x, y)?;
        self.data.get_mut(range).map(<P as Pixel>::from_slice_mut)
    }

    /// Puts a pixel at location `(x, y)`
    ///
    /// # Panics
    ///
    /// Panics if `(x, y)` is out of the bounds `(width, height)`.
    #[inline]
    #[track_caller]
    pub fn put_pixel(&mut self, x: u32, y: u32, pixel: P) {
        *self.get_pixel_mut(x, y) = pixel;
    }

    /// Crop this image in place, removing pixels outside of the bounding rectangle.
    ///
    /// This behaves similar to [`imageops::crop`](crate::imageops::crop) except no additional
    /// allocation takes place. The width and height of this buffer are adjusted as part of the
    /// operation. The selection is shrunk to the overlap with this image if it is out of bounds.
    ///
    /// The pixel buffer is *not* shrunk and will continue to occupy the same amount of memory as
    /// before. See [`ImageBuffer::shrink_to_fit`] if the container is a [`Vec`].
    ///
    /// # Examples
    ///
    /// ```
    /// use image::{RgbImage, math::Rect};
    ///
    /// let mut img = RgbImage::new(128, 128);
    /// img.put_pixel(64, 64, image::Rgb([255, 0, 0]));
    ///
    /// let selection = Rect::from_xy_ranges(64..128, 64..128);
    /// img.crop_in_place(selection);
    ///
    /// assert_eq!(img.dimensions(), (64, 64));
    /// assert_eq!(img.get_pixel(0, 0), &image::Rgb([255, 0, 0]));
    /// ```
    ///
    /// Selections beyond the image bounds are clamped.
    ///
    /// ```
    /// use image::{RgbImage, math::Rect};
    ///
    /// let mut img = RgbImage::new(32, 32);
    /// let selection = Rect::from_xy_ranges(16..40, 16..24);
    /// # use image::GenericImageView as _;
    /// # assert_eq!(image::imageops::crop(&img, selection).dimensions(), (16, 8));
    ///
    /// img.crop_in_place(selection);
    /// assert_eq!(img.dimensions(), (16, 8));
    /// ```
    pub fn crop_in_place(&mut self, selection: Rect) {
        let selection = selection.shrink_to_bounds_of(self);
        assert!(selection.test_in_bounds_of(self).is_ok());

        fn copy_within<T: Copy>(data: &mut [T], src: usize, len: usize, dst: usize) {
            if src == dst || len == 0 {
                return;
            }
            data.copy_within(src..src + len, dst);
        }

        // We're now running essentially `copy_within` with differing source and destination row
        // pitches. The above ensures that the target row pitch is smaller than our current one and
        // we copy to offset `0` so always all data backwards.
        //
        // Since `selection` describes a smaller layout than our own, all indices that are computed
        // from the pitches as type `usize` are within the bounds of the type and the underlying
        // storage and we assume them to be valid. (If the `DerefMut` is malicious you'll get
        // panics at runtime but that is not our problem, violating the contract of the container
        // type for channels).
        let rowlen = (selection.width as usize) * usize::from(<P as Pixel>::CHANNEL_COUNT);

        for y in 0..selection.height {
            let sy = selection.y + y;
            let source = self.pixel_indices_unchecked(selection.x, sy).start;
            let dst = y as usize * rowlen;
            copy_within(&mut self.data, source, rowlen, dst);
        }

        self.width = selection.width;
        self.height = selection.height;
    }

    /// Fill the alpha channel of this image from a Luma mask.
    ///
    /// Returns an [`ImageError::Parameter`] if the mask dimensions do not match the image
    /// dimensions or if there is no alpha channel in the pixel's color type.
    ///
    /// NOTE: pending the generic constant argument MVP (#132980) this may gain a trait bound on
    /// available alpha channel instead of an error. Please do consider the design trade-off here.
    /// The standard library refrained from adding a non-zero bound to the length of
    /// `slice::as_chunks`. The bound would look like:
    ///
    /// ```text
    /// where
    ///     P: Pixel<HAS_ALPHA = true>
    /// ```
    ///
    /// Similar arguments apply as presented in [#99471], with post-monomorphization error and
    /// inability to type-check code on a const-dependent branch. We must consider if a slice length
    /// of `0` and non-alpha pixel types are similar usage patterns.
    ///
    /// [#99471]: https://github.com/rust-lang/rust/pull/99471
    /// [#132980]: https://github.com/rust-lang/rust/issues/132980
    pub fn set_alpha_channel<RhsContainer>(
        &mut self,
        mask: &ImageBuffer<Luma<P::Subpixel>, RhsContainer>,
    ) -> ImageResult<()>
    where
        RhsContainer: Deref<Target = [P::Subpixel]>,
    {
        if (self.width, self.height) != (mask.width(), mask.height()) {
            return Err(ImageError::Parameter(ParameterError::from_kind(
                ParameterErrorKind::DimensionMismatch,
            )));
        }

        if !P::HAS_ALPHA {
            return Err(ImageError::Parameter(ParameterError::from_kind(
                ParameterErrorKind::NoAlphaChannel,
            )));
        }

        assert!(
            P::CHANNEL_COUNT > 0,
            "Pixel with zero channels indicated an alpha channel"
        );

        let pixels = self.pixels_mut().iter_mut();
        let mask = mask.subpixels();

        for (p, alpha) in pixels.zip(mask.iter()) {
            // If the pixel has an alpha channel, use it.
            p.apply_with_alpha(|c| c, |_| *alpha);
        }

        Ok(())
    }
}

impl<S: Primitive> ImageBuffer<Luma<S>, Vec<S>> {
    /// Insert an alpha channel at every pixel.
    ///
    /// Before exposing this:
    /// - should it be generic, if so, how?
    /// - buffer reuse would works but only for `Vec` since we must resize.
    pub(crate) fn add_alpha_channel(
        &self,
        mask: &ImageBuffer<Luma<S>, Vec<S>>,
    ) -> ImageResult<ImageBuffer<LumaA<S>, Vec<S>>> {
        if (self.width, self.height) != (mask.width(), mask.height()) {
            return Err(ImageError::Parameter(ParameterError::from_kind(
                ParameterErrorKind::DimensionMismatch,
            )));
        }

        let data = self
            .pixels()
            .iter()
            .zip(mask.subpixels())
            .map(|(&luma, &alpha)| [luma.0[0], alpha])
            .collect::<Vec<_>>();

        Ok(ImageBuffer::from_vec(self.width, self.height, data.into_flattened()).unwrap())
    }
}

impl<S: Primitive> ImageBuffer<Rgb<S>, Vec<S>> {
    /// See: `add_alpha_channel` for `ImageBuffer<Luma<S>>`.
    pub(crate) fn add_alpha_channel(
        &self,
        mask: &ImageBuffer<Luma<S>, Vec<S>>,
    ) -> ImageResult<ImageBuffer<Rgba<S>, Vec<S>>> {
        if (self.width, self.height) != (mask.width(), mask.height()) {
            return Err(ImageError::Parameter(ParameterError::from_kind(
                ParameterErrorKind::DimensionMismatch,
            )));
        }

        let data = self
            .pixels()
            .iter()
            .zip(mask.subpixels())
            .map(|(&Rgb([r, g, b]), &alpha)| [r, g, b, alpha])
            .collect::<Vec<_>>();

        Ok(ImageBuffer::from_vec(self.width, self.height, data.into_flattened()).unwrap())
    }
}

impl<P: Pixel, Container> ImageBuffer<P, Container> {
    /// Define the color space for the image.
    ///
    /// The color data is unchanged. Reinterprets the existing red, blue, green channels as points
    /// in the new set of primary colors, changing the apparent shade of pixels.
    ///
    /// Note that the primaries also define a reference whitepoint When this buffer contains Luma
    /// data, the luminance channel is interpreted as the `Y` channel of a related `YCbCr` color
    /// space as if by a non-constant chromaticity derived matrix. That is, coefficients are *not*
    /// applied in the linear RGB space but use encoded channel values. (In a color space with the
    /// linear transfer function there is no difference).
    ///
    /// The default color space is [`Cicp::SRGB`].
    pub fn set_rgb_primaries(&mut self, color: CicpColorPrimaries) {
        self.color.primaries = color;
    }

    /// Define the transfer function for the image.
    ///
    /// The color data is unchanged. Reinterprets all (non-alpha) components in the image,
    /// potentially changing the apparent shade of pixels. Individual components are always
    /// interpreted as encoded numbers. To denote numbers in a linear RGB space, use
    /// [`CicpTransferCharacteristics::Linear`].
    ///
    /// The default color space is [`Cicp::SRGB`].
    pub fn set_transfer_function(&mut self, tf: CicpTransferCharacteristics) {
        self.color.transfer = tf;
    }

    /// Get the Cicp encoding of this buffer's color data.
    pub fn color_space(&self) -> Cicp {
        self.color.into()
    }

    /// Set primaries and transfer characteristics from a Cicp color space.
    ///
    /// Returns an error if `cicp` uses features that are not supported with an RGB color space, e.g.
    /// a matrix or narrow range (studio encoding) channels.
    pub fn set_color_space(&mut self, cicp: Cicp) -> ImageResult<()> {
        self.color = cicp.try_into_rgb()?;
        Ok(())
    }

    pub(crate) fn set_rgb_color_space(&mut self, color: CicpRgb) {
        self.color = color;
    }
}

impl<P, Container> ImageBuffer<P, Container>
where
    P: Pixel + PixelWithColorType,
    [P::Subpixel]: EncodableLayout,
    Container: Deref<Target = [P::Subpixel]>,
{
    /// Saves the buffer to a file at the path specified.
    ///
    /// The image format is derived from the file extension.
    pub fn save<Q>(&self, path: Q) -> ImageResult<()>
    where
        Q: AsRef<Path>,
    {
        save_buffer(
            path,
            self.subpixels().as_bytes(),
            self.width(),
            self.height(),
            P::COLOR_TYPE,
        )
    }

    /// Saves the buffer to a file at the specified path in
    /// the specified format.
    ///
    /// See [`save_buffer_with_format`](crate::save_buffer_with_format) for
    /// supported types.
    pub fn save_with_format<Q>(&self, path: Q, format: ImageFormat) -> ImageResult<()>
    where
        Q: AsRef<Path>,
    {
        save_buffer_with_format(
            path,
            self.subpixels().as_bytes(),
            self.width(),
            self.height(),
            P::COLOR_TYPE,
            format,
        )
    }

    /// Writes the buffer to a writer in the specified format.
    ///
    /// Assumes the writer is buffered. In most cases, you should wrap your writer in a `BufWriter`
    /// for best performance.
    pub fn write_to<W>(&self, writer: &mut W, format: ImageFormat) -> ImageResult<()>
    where
        W: std::io::Write + std::io::Seek,
    {
        write_buffer_with_format(
            writer,
            self.subpixels().as_bytes(),
            self.width(),
            self.height(),
            P::COLOR_TYPE,
            format,
        )
    }

    /// Writes the buffer with the given encoder.
    pub fn write_with_encoder<E>(&self, encoder: E) -> ImageResult<()>
    where
        E: ImageEncoder,
    {
        encoder.write_image(
            self.subpixels().as_bytes(),
            self.width(),
            self.height(),
            P::COLOR_TYPE,
        )
    }
}

impl<P, Container> Default for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Default,
{
    fn default() -> Self {
        Self {
            width: 0,
            height: 0,
            _phantom: PhantomData,
            color: Cicp::SRGB.into_rgb(),
            data: Default::default(),
        }
    }
}

impl<P, Container> Deref for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]>,
{
    type Target = [P::Subpixel];

    fn deref(&self) -> &<Self as Deref>::Target {
        &self.data
    }
}

impl<P, Container> DerefMut for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]> + DerefMut,
{
    fn deref_mut(&mut self) -> &mut <Self as Deref>::Target {
        &mut self.data
    }
}

impl<P, Container> Index<(u32, u32)> for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]>,
{
    type Output = P;

    fn index(&self, (x, y): (u32, u32)) -> &P {
        self.get_pixel(x, y)
    }
}

impl<P, Container> IndexMut<(u32, u32)> for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]> + DerefMut,
{
    fn index_mut(&mut self, (x, y): (u32, u32)) -> &mut P {
        self.get_pixel_mut(x, y)
    }
}

impl<P, Container> Clone for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Clone,
{
    fn clone(&self) -> ImageBuffer<P, Container> {
        ImageBuffer {
            data: self.data.clone(),
            width: self.width,
            height: self.height,
            color: self.color,
            _phantom: PhantomData,
        }
    }

    fn clone_from(&mut self, source: &Self) {
        self.data.clone_from(&source.data);
        self.width = source.width;
        self.height = source.height;
        self.color = source.color;
    }
}

impl<P, Container> fmt::Debug for ImageBuffer<P, Container>
where
    P: Pixel + fmt::Debug,
    Container: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut pixel = std::any::type_name::<P>();
        pixel = pixel.strip_prefix("image::color::").unwrap_or(pixel);

        let mut debug_struct = f.debug_struct(&format!("ImageBuffer::<{pixel}, _>"));
        debug_struct.field("width", &self.width);
        debug_struct.field("height", &self.height);

        if let Some(color_name) = self.color.known_name() {
            debug_struct.field("color", &color_name);
        } else {
            debug_struct.field("color", &self.color);
        }

        debug_struct.finish()
    }
}

impl<P, Container> GenericImageView for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]>,
{
    type Pixel = P;

    fn dimensions(&self) -> (u32, u32) {
        self.dimensions()
    }

    fn get_pixel(&self, x: u32, y: u32) -> P {
        *self.get_pixel(x, y)
    }

    fn to_pixel_view(&self) -> Option<ViewOfPixel<'_, Self::Pixel>> {
        Some(self.as_pixel_view())
    }

    /// Returns the pixel located at (x, y), ignoring bounds checking.
    #[inline(always)]
    unsafe fn unsafe_get_pixel(&self, x: u32, y: u32) -> P {
        let indices = self.pixel_indices_unchecked(x, y);
        *<P as Pixel>::from_slice(self.data.get_unchecked(indices))
    }

    fn buffer_with_dimensions(&self, width: u32, height: u32) -> ImageBuffer<P, Vec<P::Subpixel>> {
        let mut buffer = ImageBuffer::new(width, height);
        buffer.copy_color_space_from(self);
        buffer
    }
}

impl<P, Container> GenericImage for ImageBuffer<P, Container>
where
    P: Pixel,
    Container: Deref<Target = [P::Subpixel]> + DerefMut,
{
    fn put_pixel(&mut self, x: u32, y: u32, pixel: P) {
        *self.get_pixel_mut(x, y) = pixel;
    }

    /// Puts a pixel at location (x, y), ignoring bounds checking.
    #[inline(always)]
    unsafe fn unsafe_put_pixel(&mut self, x: u32, y: u32, pixel: P) {
        let indices = self.pixel_indices_unchecked(x, y);
        let p = <P as Pixel>::from_slice_mut(self.data.get_unchecked_mut(indices));
        *p = pixel;
    }

    fn copy_from_samples(
        &mut self,
        view: ViewOfPixel<'_, Self::Pixel>,
        x: u32,
        y: u32,
    ) -> ImageResult<()> {
        let (width, height) = view.dimensions();
        let pix_stride = usize::from(<Self::Pixel as Pixel>::CHANNEL_COUNT);
        Rect::from_image_at(&view, x, y).test_in_bounds_of(self)?;

        if width == 0 || height == 0 || pix_stride == 0 {
            return Ok(());
        }

        // Since this image is not empty, all its indices fit into `usize` as they address the
        // memory resident buffer of `self`.
        let row_len = width as usize * pix_stride;
        let img_sh = self.width as usize;

        let (sc, sw, sh) = view.flat().strides_cwh();
        let channels_packed = sc == 1 || pix_stride == 1;
        let view_samples: &[_] = view.samples();
        let inner = self.subpixels_mut();

        let img_pixel_indices_unchecked =
            |x: u32, y: u32| (y as usize * img_sh + x as usize) * pix_stride;

        // Can we use row-by-row byte copy?
        if channels_packed && sw == pix_stride {
            for j in 0..height {
                let start = img_pixel_indices_unchecked(x, j + y);
                let img_row = &mut inner[start..][..row_len];
                let view_row = &view_samples[j as usize * sh..][..row_len];
                img_row.copy_from_slice(view_row);
            }

            return Ok(());
        }

        // Fallback behavior.
        if channels_packed {
            for j in 0..height {
                let img_start = img_pixel_indices_unchecked(x, j + y);
                let img_row = &mut inner[img_start..][..row_len];
                let pixels = img_row.chunks_exact_mut(pix_stride);

                let view_start = j as usize * sh;

                for (i, sp) in pixels.enumerate() {
                    let view_pixel = &view_samples[i * sw + view_start..][..pix_stride];
                    sp.copy_from_slice(view_pixel);
                }
            }
        } else {
            for j in 0..height {
                let img_start = img_pixel_indices_unchecked(x, j + y);
                let img_row = &mut inner[img_start..][..row_len];
                let pixels = img_row.chunks_exact_mut(pix_stride);

                let view_start = j as usize * sh;

                for (i, sp) in pixels.enumerate() {
                    let view_pixel_start = i * sw + view_start;
                    for (c, channel) in sp.iter_mut().enumerate() {
                        *channel = view_samples[view_pixel_start + c * sc];
                    }
                }
            }
        }

        Ok(())
    }

    fn copy_within(&mut self, source: Rect, x: u32, y: u32) -> bool {
        let Rect {
            x: sx,
            y: sy,
            width,
            height,
        } = source;
        let dx = x;
        let dy = y;
        assert!(sx < self.width() && dx < self.width());
        assert!(sy < self.height() && dy < self.height());
        if self.width() - dx.max(sx) < width || self.height() - dy.max(sy) < height {
            return false;
        }

        if sy < dy {
            for y in (0..height).rev() {
                let sy = sy + y;
                let dy = dy + y;
                let Range { start, .. } = self.pixel_indices_unchecked(sx, sy);
                let Range { end, .. } = self.pixel_indices_unchecked(sx + width - 1, sy);
                let dst = self.pixel_indices_unchecked(dx, dy).start;
                self.data.copy_within(start..end, dst);
            }
        } else {
            for y in 0..height {
                let sy = sy + y;
                let dy = dy + y;
                let Range { start, .. } = self.pixel_indices_unchecked(sx, sy);
                let Range { end, .. } = self.pixel_indices_unchecked(sx + width - 1, sy);
                let dst = self.pixel_indices_unchecked(dx, dy).start;
                self.data.copy_within(start..end, dst);
            }
        }
        true
    }

    fn to_pixel_view_mut(&mut self) -> Option<ViewMutOfPixel<'_, Self::Pixel>> {
        Some(self.as_pixel_view_mut())
    }
}

// concrete implementation for `Vec`-backed buffers
// TODO: I think that rustc does not "see" this impl any more: the impl with
// Container meets the same requirements. At least, I got compile errors that
// there is no such function as `into_vec`, whereas `into_raw` did work, and
// `into_vec` is redundant anyway, because `into_raw` will give you the vector,
// and it is more generic.
impl<P: Pixel> ImageBuffer<P, Vec<P::Subpixel>> {
    /// Creates a new image buffer based on a `Vec<P::Subpixel>`.
    ///
    /// all the pixels of this image have a value of zero, regardless of the data type or number of channels.
    ///
    /// The color space is initially set to [`sRGB`][`Cicp::SRGB`].
    ///
    /// # Panics
    ///
    /// Panics when the resulting image is larger than the maximum size of a vector.
    #[must_use]
    pub fn new(width: u32, height: u32) -> ImageBuffer<P, Vec<P::Subpixel>> {
        let size = Self::image_buffer_len(width, height)
            .expect("Buffer length in `ImageBuffer::new` overflows usize");
        ImageBuffer {
            data: vec![Zero::zero(); size],
            width,
            height,
            color: Cicp::SRGB.into_rgb(),
            _phantom: PhantomData,
        }
    }

    /// Constructs a new `ImageBuffer` by copying a pixel
    ///
    /// # Panics
    ///
    /// Panics when the resulting image is larger than the maximum size of a vector.
    pub fn from_pixel(width: u32, height: u32, pixel: P) -> ImageBuffer<P, Vec<P::Subpixel>> {
        let mut buf = ImageBuffer::new(width, height);
        buf.pixels_mut().fill(pixel);
        buf
    }

    /// Constructs a new `ImageBuffer` by repeated application of the supplied function.
    ///
    /// The arguments to the function are the pixel's x and y coordinates.
    ///
    /// # Panics
    ///
    /// Panics when the resulting image is larger than the maximum size of a vector.
    pub fn from_fn<F>(width: u32, height: u32, mut f: F) -> ImageBuffer<P, Vec<P::Subpixel>>
    where
        F: FnMut(u32, u32) -> P,
    {
        let mut buf = ImageBuffer::new(width, height);
        for (x, y, p) in buf.enumerate_pixels_mut() {
            *p = f(x, y);
        }
        buf
    }

    /// Creates an image buffer out of an existing buffer.
    /// Returns None if the buffer is not big enough.
    #[must_use]
    pub fn from_vec(
        width: u32,
        height: u32,
        buf: Vec<P::Subpixel>,
    ) -> Option<ImageBuffer<P, Vec<P::Subpixel>>> {
        ImageBuffer::from_raw(width, height, buf)
    }

    /// Consumes the image buffer and returns the underlying data
    /// as an owned buffer
    #[must_use]
    pub fn into_vec(self) -> Vec<P::Subpixel> {
        self.into_raw()
    }

    /// Shrink the length and capacity of the data buffer to fit the image size.
    ///
    /// This is useful after shrinking an image in-place, e.g. via cropping, to free unused memory
    /// or in case the image was created from a buffer with excess capacity.
    ///
    /// ```
    /// use image::RgbImage;
    ///
    /// let data = vec![0u8; 10000];
    /// // `from_raw` allows excess data
    /// let mut img = RgbImage::from_raw(16, 16, data).unwrap();
    /// img.shrink_to_fit();
    ///
    /// assert_eq!(img.into_vec().len(), 16 * 16 * 3);
    /// ```
    pub fn shrink_to_fit(&mut self) {
        let need = self.subpixels().len();
        self.data.truncate(need);
        self.data.shrink_to_fit();
    }

    /// Transfer the meta data, not the pixel values.
    ///
    /// This will reinterpret all the pixels.
    ///
    /// We may want to export this but under what name?
    pub(crate) fn copy_color_space_from<O: Pixel, C>(&mut self, other: &ImageBuffer<O, C>) {
        self.color = other.color;
    }
}

impl<S, Container> ImageBuffer<Rgb<S>, Container>
where
    Rgb<S>: PixelWithColorType<Subpixel = S>,
    S: Primitive,
    Container: DerefMut<Target = [S]>,
{
    /// Construct an image by swapping `Bgr` channels into an `Rgb` order.
    pub fn from_raw_bgr(width: u32, height: u32, container: Container) -> Option<Self> {
        let mut img = Self::from_raw(width, height, container)?;
        S::swizzle_rgb_bgr(img.subpixels_mut());
        Some(img)
    }

    /// Return the underlying raw buffer after converting it into `Bgr` channel order.
    pub fn into_raw_bgr(mut self) -> Container {
        S::swizzle_rgb_bgr(self.subpixels_mut());
        self.into_raw()
    }
}

impl<S, Container> ImageBuffer<Rgba<S>, Container>
where
    Rgba<S>: PixelWithColorType<Subpixel = S>,
    S: Primitive,
    Container: DerefMut<Target = [S]>,
{
    /// Construct an image by swapping `BgrA` channels into an `RgbA` order.
    pub fn from_raw_bgra(width: u32, height: u32, container: Container) -> Option<Self> {
        let mut img = Self::from_raw(width, height, container)?;
        S::swizzle_rgba_bgra(img.subpixels_mut());
        Some(img)
    }

    /// Return the underlying raw buffer after converting it into `BgrA` channel order.
    pub fn into_raw_bgra(mut self) -> Container {
        S::swizzle_rgba_bgra(self.subpixels_mut());
        self.into_raw()
    }
}

impl GrayImage {
    /// Expands a color palette into an RGBA image. Uses an optionally
    /// transparent index to adjust its alpha value accordingly.
    ///
    /// Color indexes not in the palette are mapped to transparent black,
    /// i.e. (0, 0, 0, 0).
    #[must_use]
    pub fn expand_palette(
        &self,
        palette: &[(u8, u8, u8)],
        transparent_idx: Option<u8>,
    ) -> RgbaImage {
        let (width, height) = self.dimensions();

        let mut full_palette = vec![[0_u8; 4]; 256];
        let full_palette: &mut [[u8; 4]; 256] = full_palette.as_mut_slice().try_into().unwrap();
        for ((r, g, b), entry) in palette.iter().zip(full_palette.iter_mut()) {
            *entry = [*r, *g, *b, 255];
        }
        if let Some(palette_index) = transparent_idx {
            full_palette[palette_index as usize][3] = 0;
        }

        let rgba_data: Vec<[u8; 4]> = self
            .subpixels()
            .iter()
            .map(|&palette_index| full_palette[palette_index as usize])
            .collect();

        ImageBuffer::from_vec(width, height, rgba_data.into_flattened()).unwrap()
    }
}

impl<P: Pixel, Container> ImageBuffer<P, Container>
where
    Container: Deref<Target = [P::Subpixel]>,
{
    /// Convert this image buffer to another pixel type, copying the color space information.
    ///
    /// The conversion uses [`FromColor`] and ignores color space information. The resulting image
    /// will have the same color space as the original, which may lead to incorrect colors if the
    /// source and target pixel types have different color types, e.g. `Rgb` and `Luma`.
    /// In that case, the conversion is a best effort and may be inaccurate.
    /// Conversions between alpha and non-alpha variants of Pixels are correct regarding the color space.
    ///
    /// # Examples
    ///
    /// Convert RGB image to gray image.
    ///
    /// ```no_run
    /// use image::GrayImage;
    ///
    /// let image_path = "examples/fractal.png";
    /// let image = image::open(&image_path)
    ///     .expect("Open file failed")
    ///     .to_rgba8();
    ///
    /// let gray_image: GrayImage = image.convert();
    /// ```
    pub fn convert<ToType>(&self) -> ImageBuffer<ToType, Vec<ToType::Subpixel>>
    where
        ToType: Pixel + FromColor<P>,
    {
        let mut buffer: ImageBuffer<ToType, Vec<ToType::Subpixel>> =
            ImageBuffer::new(self.width, self.height);
        buffer.copy_color_space_from(self);
        for (to, from) in buffer.pixels_mut().iter_mut().zip(self.pixels().iter()) {
            to.from_color(from);
        }
        buffer
    }
}

/// Inputs to [`ImageBuffer::copy_from_color_space`].
#[non_exhaustive]
#[derive(Default)]
pub struct ConvertColorOptions {
    /// A pre-calculated transform. This is only used when the actual colors of the input and
    /// output image match the color spaces with which the was constructed.
    ///
    /// FIXME: Clarify that the transform is cheap to clone, i.e. internally an Arc of precomputed
    /// tables and not expensive despite having `Clone`.
    pub(crate) transform: Option<CicpTransform>,
    /// Make sure we can later add options that are bound to the thread. That does not mean that
    /// all attributes will be bound to the thread, only that we can add `!Sync` options later. You
    /// should be constructing the options at the call site with each attribute being cheap to move
    /// into here.
    pub(crate) _auto_traits: PhantomData<std::rc::Rc<()>>,
}

impl ConvertColorOptions {
    pub(crate) fn as_transform(
        &mut self,
        from_color: Cicp,
        into_color: Cicp,
    ) -> Result<&CicpTransform, ImageError> {
        if let Some(tr) = &self.transform {
            tr.check_applicable(from_color, into_color)?;
        }

        if self.transform.is_none() {
            self.transform = CicpTransform::new(from_color, into_color);
        }

        self.transform.as_ref().ok_or_else(|| {
            ImageError::Unsupported(UnsupportedError::from_format_and_kind(
                crate::error::ImageFormatHint::Unknown,
                // One of them is responsible.
                UnsupportedErrorKind::ColorspaceCicp(if from_color.qualify_stability() {
                    into_color
                } else {
                    from_color
                }),
            ))
        })
    }

    pub(crate) fn as_transform_fn<FromType, IntoType>(
        &mut self,
        from_color: Cicp,
        into_color: Cicp,
    ) -> Result<&'_ CicpApplicable<'_, FromType::Subpixel>, ImageError>
    where
        FromType: PixelWithColorType,
        IntoType: PixelWithColorType,
    {
        Ok(self
            .as_transform(from_color, into_color)?
            .supported_transform_fn::<FromType, IntoType>())
    }
}

impl<C, SelfPixel: Pixel> ImageBuffer<SelfPixel, C>
where
    SelfPixel: PixelWithColorType,
    C: Deref<Target = [SelfPixel::Subpixel]> + DerefMut,
{
    /// Convert the color data to another pixel type, the color space.
    ///
    /// This method is supposed to be called by exposed monomorphized methods, not directly by
    /// users. In particular it serves to implement `DynamicImage`'s casts that go beyond those
    /// offered by `PixelWithColorType` and include, e.g., `LumaAlpha<f32>`.
    ///
    /// Before exposing this method, decide if we want a design like [`DynamicImage::to`] (many
    /// trait parameters) with color space aware `FromColor` or if we want a design that takes a
    /// `ColorType` parameter / `PixelWithColorType`. The latter is not quite as flexible but
    /// allows much greater internal changes that do not tie in with the _external_ stable API.
    pub(crate) fn cast_in_color_space<IntoPixel>(
        &self,
    ) -> ImageBuffer<IntoPixel, Vec<IntoPixel::Subpixel>>
    where
        SelfPixel: Pixel,
        IntoPixel: Pixel,
        IntoPixel: CicpPixelCast<SelfPixel>,
        SelfPixel::Subpixel: ColorComponentForCicp,
        IntoPixel::Subpixel: ColorComponentForCicp + FromPrimitive<SelfPixel::Subpixel>,
    {
        let vec = self
            .color
            .cast_pixels::<SelfPixel, IntoPixel>(self.subpixels(), &|| [0.2126, 0.7152, 0.0722]);
        let mut buffer = ImageBuffer::from_vec(self.width, self.height, vec)
            .expect("cast_pixels returned the right number of pixels");
        buffer.copy_color_space_from(self);
        buffer
    }

    /// Copy pixel data from one buffer to another, calculating equivalent color representations
    /// for the target's color space.
    ///
    /// Returns `Ok` if:
    /// - Both images to have the same dimensions, otherwise returns a [`ImageError::Parameter`].
    /// - The primaries and transfer functions of both image's color spaces must be supported,
    ///   otherwise returns a [`ImageError::Unsupported`].
    /// - The pixel's channel layout must be supported for conversion, otherwise returns a
    ///   [`ImageError::Unsupported`]. You can rely on RGB and RGBA always being supported. If a
    ///   layout is supported for one color space it is supported for all of them.
    ///
    /// To copy color data of arbitrary channel layouts use `DynamicImage` with the overhead of
    /// having data converted into and from RGB representation.
    pub fn copy_from_color_space<FromType, D>(
        &mut self,
        from: &ImageBuffer<FromType, D>,
        mut options: ConvertColorOptions,
    ) -> ImageResult<()>
    where
        FromType: Pixel<Subpixel = SelfPixel::Subpixel> + PixelWithColorType,
        D: Deref<Target = [SelfPixel::Subpixel]>,
    {
        if self.dimensions() != from.dimensions() {
            return Err(ImageError::Parameter(ParameterError::from_kind(
                ParameterErrorKind::DimensionMismatch,
            )));
        }

        let transform = options
            .as_transform_fn::<FromType, SelfPixel>(from.color_space(), self.color_space())?;

        let from = from.subpixels();
        let into = self.subpixels_mut();

        debug_assert_eq!(
            from.len() / usize::from(FromType::CHANNEL_COUNT),
            into.len() / usize::from(SelfPixel::CHANNEL_COUNT),
            "Diverging pixel count despite same size",
        );

        transform(from, into);

        Ok(())
    }

    /// Convert this buffer into a newly allocated buffer, changing the color representation.
    ///
    /// This will avoid an allocation if the target layout or the color conversion is not supported
    /// (yet).
    ///
    /// See [`ImageBuffer::copy_from_color_space`] if you intend to assign to an existing buffer,
    /// swapping the argument with `self`.
    pub fn to_color_space<IntoType>(
        &self,
        color: Cicp,
        mut options: ConvertColorOptions,
    ) -> Result<ImageBuffer<IntoType, Vec<SelfPixel::Subpixel>>, ImageError>
    where
        IntoType: Pixel<Subpixel = SelfPixel::Subpixel> + PixelWithColorType,
    {
        let transform =
            options.as_transform_fn::<SelfPixel, IntoType>(self.color_space(), color)?;

        let (width, height) = self.dimensions();
        let mut target = ImageBuffer::new(width, height);

        let from = self.subpixels();
        let into = target.subpixels_mut();

        transform(from, into);

        Ok(target)
    }

    /// Apply a color space to an image, transforming the pixel representation.
    pub fn apply_color_space(
        &mut self,
        color: Cicp,
        mut options: ConvertColorOptions,
    ) -> ImageResult<()> {
        if self.color_space() == color {
            return Ok(());
        }

        let transform =
            options.as_transform_fn::<SelfPixel, SelfPixel>(self.color_space(), color)?;

        let mut scratch = [<SelfPixel::Subpixel as Primitive>::DEFAULT_MIN_VALUE; 1200];
        let chunk_len = scratch.len() / usize::from(<SelfPixel as Pixel>::CHANNEL_COUNT)
            * usize::from(<SelfPixel as Pixel>::CHANNEL_COUNT);

        for chunk in self.subpixels_mut().chunks_mut(chunk_len) {
            let scratch = &mut scratch[..chunk.len()];
            scratch.copy_from_slice(chunk);
            transform(scratch, chunk);
        }

        self.color = color.into_rgb();

        Ok(())
    }
}

/// Sendable Rgb image buffer
pub type RgbImage = ImageBuffer<Rgb<u8>, Vec<u8>>;
/// Sendable Rgb + alpha channel image buffer
pub type RgbaImage = ImageBuffer<Rgba<u8>, Vec<u8>>;
/// Sendable grayscale image buffer
pub type GrayImage = ImageBuffer<Luma<u8>, Vec<u8>>;
/// Sendable grayscale + alpha channel image buffer
pub type GrayAlphaImage = ImageBuffer<LumaA<u8>, Vec<u8>>;
/// Sendable 16-bit Rgb image buffer
pub(crate) type Rgb16Image = ImageBuffer<Rgb<u16>, Vec<u16>>;
/// Sendable 16-bit Rgb + alpha channel image buffer
pub(crate) type Rgba16Image = ImageBuffer<Rgba<u16>, Vec<u16>>;
/// Sendable 16-bit grayscale image buffer
pub(crate) type Gray16Image = ImageBuffer<Luma<u16>, Vec<u16>>;
/// Sendable 16-bit grayscale + alpha channel image buffer
pub(crate) type GrayAlpha16Image = ImageBuffer<LumaA<u16>, Vec<u16>>;

/// An image buffer for 32-bit float grayscale pixels,
/// where the backing container is a flattened vector of floats.
pub(crate) type Gray32FImage = ImageBuffer<Luma<f32>, Vec<f32>>;
/// An image buffer for 32-bit float grayscale + alpha pixels,
/// where the backing container is a flattened vector of floats.
pub(crate) type GrayAlpha32FImage = ImageBuffer<LumaA<f32>, Vec<f32>>;
/// An image buffer for 32-bit float RGB pixels,
/// where the backing container is a flattened vector of floats.
pub type Rgb32FImage = ImageBuffer<Rgb<f32>, Vec<f32>>;
/// An image buffer for 32-bit float RGBA pixels,
/// where the backing container is a flattened vector of floats.
pub type Rgba32FImage = ImageBuffer<Rgba<f32>, Vec<f32>>;

impl From<DynamicImage> for RgbImage {
    fn from(value: DynamicImage) -> Self {
        value.into_rgb8()
    }
}

impl From<DynamicImage> for RgbaImage {
    fn from(value: DynamicImage) -> Self {
        value.into_rgba8()
    }
}

impl From<DynamicImage> for GrayImage {
    fn from(value: DynamicImage) -> Self {
        value.into_luma8()
    }
}

impl From<DynamicImage> for GrayAlphaImage {
    fn from(value: DynamicImage) -> Self {
        value.into_luma_alpha8()
    }
}

impl From<DynamicImage> for Rgb16Image {
    fn from(value: DynamicImage) -> Self {
        value.into_rgb16()
    }
}

impl From<DynamicImage> for Rgba16Image {
    fn from(value: DynamicImage) -> Self {
        value.into_rgba16()
    }
}

impl From<DynamicImage> for Gray16Image {
    fn from(value: DynamicImage) -> Self {
        value.into_luma16()
    }
}

impl From<DynamicImage> for GrayAlpha16Image {
    fn from(value: DynamicImage) -> Self {
        value.into_luma_alpha16()
    }
}

impl From<DynamicImage> for Rgb32FImage {
    fn from(value: DynamicImage) -> Self {
        value.into_rgb32f()
    }
}
impl From<DynamicImage> for Rgba32FImage {
    fn from(value: DynamicImage) -> Self {
        value.into_rgba32f()
    }
}
impl From<DynamicImage> for Gray32FImage {
    fn from(value: DynamicImage) -> Self {
        value.into_luma32f()
    }
}
impl From<DynamicImage> for GrayAlpha32FImage {
    fn from(value: DynamicImage) -> Self {
        value.into_luma_alpha32f()
    }
}

#[cfg(test)]
mod test {
    use super::{GrayImage, ImageBuffer, RgbImage};
    use crate::math::Rect;
    use crate::metadata::Cicp;
    use crate::metadata::CicpMatrixCoefficients;
    use crate::metadata::CicpTransform;
    use crate::metadata::CicpVideoFullRangeFlag;
    use crate::ImageFormat;
    use crate::{GenericImage as _, GenericImageView as _};
    use crate::{Luma, LumaA, Pixel, Rgb, Rgba};
    use num_traits::Zero;

    #[test]
    /// Tests if image buffers from slices work
    fn slice_buffer() {
        let data = [0; 9];
        let buf: ImageBuffer<Luma<u8>, _> = ImageBuffer::from_raw(3, 3, &data[..]).unwrap();
        assert_eq!(&*buf, &data[..]);
    }

    macro_rules! new_buffer_zero_test {
        ($test_name:ident, $pxt:ty) => {
            #[test]
            fn $test_name() {
                let buffer = ImageBuffer::<$pxt, Vec<<$pxt as Pixel>::Subpixel>>::new(2, 2);
                assert!(buffer
                    .iter()
                    .all(|p| *p == <$pxt as Pixel>::Subpixel::zero()));
            }
        };
    }

    new_buffer_zero_test!(luma_u8_zero_test, Luma<u8>);
    new_buffer_zero_test!(luma_u16_zero_test, Luma<u16>);
    new_buffer_zero_test!(luma_f32_zero_test, Luma<f32>);
    new_buffer_zero_test!(luma_a_u8_zero_test, LumaA<u8>);
    new_buffer_zero_test!(luma_a_u16_zero_test, LumaA<u16>);
    new_buffer_zero_test!(luma_a_f32_zero_test, LumaA<f32>);
    new_buffer_zero_test!(rgb_u8_zero_test, Rgb<u8>);
    new_buffer_zero_test!(rgb_u16_zero_test, Rgb<u16>);
    new_buffer_zero_test!(rgb_f32_zero_test, Rgb<f32>);
    new_buffer_zero_test!(rgb_a_u8_zero_test, Rgba<u8>);
    new_buffer_zero_test!(rgb_a_u16_zero_test, Rgba<u16>);
    new_buffer_zero_test!(rgb_a_f32_zero_test, Rgba<f32>);

    #[test]
    fn get_pixel() {
        let mut a: RgbImage = ImageBuffer::new(10, 10);
        {
            let b = a.get_mut(3 * 10).unwrap();
            *b = 255;
        }
        assert_eq!(a.get_pixel(0, 1)[0], 255);
    }

    #[test]
    fn get_pixel_checked() {
        let mut a: RgbImage = ImageBuffer::new(10, 10);
        a.get_pixel_mut_checked(0, 1).unwrap()[0] = 255;

        assert_eq!(a.get_pixel_checked(0, 1), Some(&Rgb([255, 0, 0])));
        assert_eq!(a.get_pixel_checked(0, 1).unwrap(), a.get_pixel(0, 1));
        assert_eq!(a.get_pixel_checked(10, 0), None);
        assert_eq!(a.get_pixel_checked(0, 10), None);
        assert_eq!(a.get_pixel_mut_checked(10, 0), None);
        assert_eq!(a.get_pixel_mut_checked(0, 10), None);

        // From image/issues/1672
        const WHITE: Rgb<u8> = Rgb([255_u8, 255, 255]);
        let mut a = RgbImage::new(2, 1);
        a.put_pixel(1, 0, WHITE);

        assert_eq!(a.get_pixel_checked(1, 0), Some(&WHITE));
        assert_eq!(a.get_pixel_checked(1, 0).unwrap(), a.get_pixel(1, 0));
    }

    #[test]
    fn mut_iter() {
        let mut a: RgbImage = ImageBuffer::new(10, 10);
        {
            let val = a.pixels_mut().first_mut().unwrap();
            *val = Rgb([42, 0, 0]);
        }
        assert_eq!(a.data[0], 42);
    }

    #[test]
    fn zero_width_zero_height() {
        let mut image = RgbImage::new(0, 0);

        assert_eq!(image.rows_mut().count(), 0);
        assert_eq!(image.pixels_mut().len(), 0);
        assert_eq!(image.rows().count(), 0);
        assert_eq!(image.pixels().len(), 0);
    }

    #[test]
    fn zero_width_nonzero_height() {
        let mut image = RgbImage::new(0, 2);

        assert_eq!(image.rows_mut().count(), 0);
        assert_eq!(image.pixels_mut().len(), 0);
        assert_eq!(image.rows().count(), 0);
        assert_eq!(image.pixels().len(), 0);
    }

    #[test]
    fn nonzero_width_zero_height() {
        let mut image = RgbImage::new(2, 0);

        assert_eq!(image.rows_mut().count(), 0);
        assert_eq!(image.pixels_mut().len(), 0);
        assert_eq!(image.rows().count(), 0);
        assert_eq!(image.pixels().len(), 0);
    }

    #[test]
    fn pixels_on_large_buffer() {
        let mut image = RgbImage::from_raw(1, 1, vec![0; 6]).unwrap();

        assert_eq!(image.pixels().len(), 1);
        assert_eq!(image.enumerate_pixels().count(), 1);
        assert_eq!(image.pixels_mut().len(), 1);
        assert_eq!(image.enumerate_pixels_mut().count(), 1);

        assert_eq!(image.rows().count(), 1);
        assert_eq!(image.rows_mut().count(), 1);
    }

    #[test]
    fn default() {
        let image = ImageBuffer::<Rgb<u8>, Vec<u8>>::default();
        assert_eq!(image.dimensions(), (0, 0));
    }

    #[test]
    #[rustfmt::skip]
    fn test_image_buffer_copy_within_oob() {
        let mut image: GrayImage = ImageBuffer::from_raw(4, 4, vec![0u8; 16]).unwrap();
        assert!(!image.copy_within(Rect { x: 0, y: 0, width: 5, height: 4 }, 0, 0));
        assert!(!image.copy_within(Rect { x: 0, y: 0, width: 4, height: 5 }, 0, 0));
        assert!(!image.copy_within(Rect { x: 1, y: 0, width: 4, height: 4 }, 0, 0));
        assert!(!image.copy_within(Rect { x: 0, y: 0, width: 4, height: 4 }, 1, 0));
        assert!(!image.copy_within(Rect { x: 0, y: 1, width: 4, height: 4 }, 0, 0));
        assert!(!image.copy_within(Rect { x: 0, y: 0, width: 4, height: 4 }, 0, 1));
        assert!(!image.copy_within(Rect { x: 1, y: 1, width: 4, height: 4 }, 0, 0));
    }

    #[test]
    fn test_image_buffer_copy_within_tl() {
        let data = &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];
        let expected = [0, 1, 2, 3, 4, 0, 1, 2, 8, 4, 5, 6, 12, 8, 9, 10];
        let mut image: GrayImage = ImageBuffer::from_raw(4, 4, Vec::from(&data[..])).unwrap();
        assert!(image.copy_within(
            Rect {
                x: 0,
                y: 0,
                width: 3,
                height: 3
            },
            1,
            1
        ));
        assert_eq!(&image.into_raw(), &expected);
    }

    #[test]
    fn test_image_buffer_copy_within_tr() {
        let data = &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];
        let expected = [0, 1, 2, 3, 1, 2, 3, 7, 5, 6, 7, 11, 9, 10, 11, 15];
        let mut image: GrayImage = ImageBuffer::from_raw(4, 4, Vec::from(&data[..])).unwrap();
        assert!(image.copy_within(
            Rect {
                x: 1,
                y: 0,
                width: 3,
                height: 3
            },
            0,
            1
        ));
        assert_eq!(&image.into_raw(), &expected);
    }

    #[test]
    fn test_image_buffer_copy_within_bl() {
        let data = &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];
        let expected = [0, 4, 5, 6, 4, 8, 9, 10, 8, 12, 13, 14, 12, 13, 14, 15];
        let mut image: GrayImage = ImageBuffer::from_raw(4, 4, Vec::from(&data[..])).unwrap();
        assert!(image.copy_within(
            Rect {
                x: 0,
                y: 1,
                width: 3,
                height: 3
            },
            1,
            0
        ));
        assert_eq!(&image.into_raw(), &expected);
    }

    #[test]
    fn test_image_buffer_copy_within_br() {
        let data = &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];
        let expected = [5, 6, 7, 3, 9, 10, 11, 7, 13, 14, 15, 11, 12, 13, 14, 15];
        let mut image: GrayImage = ImageBuffer::from_raw(4, 4, Vec::from(&data[..])).unwrap();
        assert!(image.copy_within(
            Rect {
                x: 1,
                y: 1,
                width: 3,
                height: 3
            },
            0,
            0
        ));
        assert_eq!(&image.into_raw(), &expected);
    }

    #[test]
    #[cfg(feature = "png")]
    fn write_to_with_large_buffer() {
        // A buffer of 1 pixel, padded to 4 bytes as would be common in, e.g. BMP.

        let img: GrayImage = ImageBuffer::from_raw(1, 1, vec![0u8; 4]).unwrap();
        let mut buffer = std::io::Cursor::new(vec![]);
        assert!(img.write_to(&mut buffer, ImageFormat::Png).is_ok());
    }

    #[test]
    fn exact_size_iter_size_hint() {
        // The docs for `std::iter::ExactSizeIterator` requires that the implementation of
        // `size_hint` on the iterator returns the same value as the `len` implementation.

        // This test should work for any size image.
        const N: u32 = 10;

        let mut image = RgbImage::from_raw(N, N, vec![0; (N * N * 3) as usize]).unwrap();

        let iter = image.rows();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));

        let iter = image.rows_mut();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));

        let iter = image.enumerate_pixels();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));

        let iter = image.enumerate_rows();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));

        let iter = image.enumerate_pixels_mut();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));

        let iter = image.enumerate_rows_mut();
        let exact_len = ExactSizeIterator::len(&iter);
        assert_eq!(iter.size_hint(), (exact_len, Some(exact_len)));
    }

    #[test]
    fn color_conversion() {
        let mut source = ImageBuffer::from_fn(128, 128, |_, _| Rgb([255, 0, 0]));
        let mut target = ImageBuffer::from_fn(128, 128, |_, _| Rgba(Default::default()));

        source.set_rgb_primaries(Cicp::SRGB.primaries);
        source.set_transfer_function(Cicp::SRGB.transfer);

        target.set_rgb_primaries(Cicp::DISPLAY_P3.primaries);
        target.set_transfer_function(Cicp::DISPLAY_P3.transfer);

        let result = target.copy_from_color_space(&source, Default::default());

        assert!(result.is_ok(), "{result:?}");
        assert_eq!(target[(0, 0)], Rgba([234u8, 51, 35, 255]));
    }

    #[test]
    fn gray_conversions() {
        let mut source = ImageBuffer::from_fn(128, 128, |_, _| Luma([255u8]));
        let mut target = ImageBuffer::from_fn(128, 128, |_, _| Rgba(Default::default()));

        source.set_rgb_primaries(Cicp::SRGB.primaries);
        source.set_transfer_function(Cicp::SRGB.transfer);

        target.set_rgb_primaries(Cicp::SRGB.primaries);
        target.set_transfer_function(Cicp::SRGB.transfer);

        let result = target.copy_from_color_space(&source, Default::default());

        assert!(result.is_ok(), "{result:?}");
        assert_eq!(target[(0, 0)], Rgba([u8::MAX; 4]));
    }

    #[test]
    fn rgb_to_gray_conversion() {
        let mut source = ImageBuffer::from_fn(128, 128, |_, _| Rgb([128u8; 3]));
        let mut target = ImageBuffer::from_fn(128, 128, |_, _| Luma(Default::default()));

        source.set_rgb_primaries(Cicp::SRGB.primaries);
        source.set_transfer_function(Cicp::SRGB.transfer);

        target.set_rgb_primaries(Cicp::SRGB.primaries);
        target.set_transfer_function(Cicp::SRGB.transfer);

        let result = target.copy_from_color_space(&source, Default::default());

        assert!(result.is_ok(), "{result:?}");
        assert_eq!(target[(0, 0)], Luma([128u8]));
    }

    #[test]
    fn apply_color() {
        let mut buffer = ImageBuffer::from_fn(128, 128, |_, _| Rgb([255u8, 0, 0]));

        buffer.set_rgb_primaries(Cicp::SRGB.primaries);
        buffer.set_transfer_function(Cicp::SRGB.transfer);

        buffer
            .apply_color_space(Cicp::DISPLAY_P3, Default::default())
            .expect("supported transform");

        buffer.pixels().iter().for_each(|&p| {
            assert_eq!(p, Rgb([234u8, 51, 35]));
        });
    }

    #[test]
    fn to_color() {
        let mut source = ImageBuffer::from_fn(128, 128, |_, _| Rgba([255u8, 0, 0, 255]));
        source.set_rgb_primaries(Cicp::SRGB.primaries);
        source.set_transfer_function(Cicp::SRGB.transfer);

        let target = source
            .to_color_space::<Rgb<u8>>(Cicp::DISPLAY_P3, Default::default())
            .expect("supported transform");

        assert_eq!(target[(0, 0)], Rgb([234u8, 51, 35]));
    }

    #[test]
    fn transformation_mismatch() {
        let mut source = ImageBuffer::from_fn(128, 128, |_, _| Luma([255u8]));
        let mut target = ImageBuffer::from_fn(128, 128, |_, _| Rgba(Default::default()));

        source.set_color_space(Cicp::SRGB).unwrap();
        target.set_color_space(Cicp::DISPLAY_P3).unwrap();

        let options = super::ConvertColorOptions {
            transform: CicpTransform::new(Cicp::SRGB, Cicp::SRGB),
            ..super::ConvertColorOptions::default()
        };

        let result = target.copy_from_color_space(&source, options);
        assert!(matches!(result, Err(crate::ImageError::Parameter(_))));
    }

    #[test]
    fn pleasant_debug() {
        use super::*;

        assert_eq!(
            format!("{:?}", GrayImage::new(100, 100)),
            "ImageBuffer::<Luma<u8>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", GrayAlphaImage::new(100, 100)),
            "ImageBuffer::<LumaA<u8>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", RgbImage::new(100, 100)),
            "ImageBuffer::<Rgb<u8>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", RgbaImage::new(100, 100)),
            "ImageBuffer::<Rgba<u8>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", Gray16Image::new(100, 100)),
            "ImageBuffer::<Luma<u16>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", GrayAlpha16Image::new(100, 100)),
            "ImageBuffer::<LumaA<u16>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", Rgb16Image::new(100, 100)),
            "ImageBuffer::<Rgb<u16>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", Rgba16Image::new(100, 100)),
            "ImageBuffer::<Rgba<u16>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", Rgb32FImage::new(100, 100)),
            "ImageBuffer::<Rgb<f32>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:?}", Rgba32FImage::new(100, 100)),
            "ImageBuffer::<Rgba<f32>, _> { width: 100, height: 100, color: \"sRGB\" }"
        );

        let gray8 = ImageBuffer::from_pixel(16, 16, Luma([255u8]));
        assert_eq!(
            format!("{:?}", gray8),
            "ImageBuffer::<Luma<u8>, _> { width: 16, height: 16, color: \"sRGB\" }"
        );
        assert_eq!(
            format!("{:#?}", gray8),
           "ImageBuffer::<Luma<u8>, _> {\n    width: 16,\n    height: 16,\n    color: \"sRGB\",\n}"
        );

        let mut rgba32f = ImageBuffer::from_pixel(16, 16, Rgba([0.0_f32; 4]));
        rgba32f.set_color_space(Cicp::DISPLAY_P3).unwrap();
        assert_eq!(
            format!("{:?}", rgba32f),
            "ImageBuffer::<Rgba<f32>, _> { width: 16, height: 16, color: \"Display P3\" }"
        );

        let mut custom_color_space = ImageBuffer::from_pixel(16, 16, Rgba([0.0_f32; 4]));
        custom_color_space
            .set_color_space(Cicp {
                primaries: CicpColorPrimaries::Rgb240m,
                transfer: CicpTransferCharacteristics::LogSqrt,
                matrix: CicpMatrixCoefficients::Identity,
                full_range: CicpVideoFullRangeFlag::FullRange,
            })
            .unwrap();
        assert_eq!(
            format!("{:?}", custom_color_space),
            "ImageBuffer::<Rgba<f32>, _> { width: 16, height: 16, color: CicpRgb { primaries: Rgb240m, transfer: LogSqrt, luminance: NonConstant } }"
        );
    }

    /// We specialize copy_from on types that provide `as_samples` so test that.
    #[test]
    fn copy_from_subimage_to_middle() {
        let mut source = RgbImage::new(16, 16);
        let mut target = RgbImage::new(16, 16);

        source.put_pixel(8, 8, Rgb([255, 8, 8]));
        source.put_pixel(9, 8, Rgb([255, 9, 8]));
        source.put_pixel(9, 9, Rgb([255, 9, 9]));

        let view = source.view(Rect::from_xy_ranges(8..10, 8..10));
        assert!(target.copy_from(&*view, 4, 4).is_ok());

        // Check the pixel was copied.
        assert_eq!(*target.get_pixel(4, 4), Rgb([255, 8, 8]));
        assert_eq!(*target.get_pixel(5, 4), Rgb([255, 9, 8]));
        assert_eq!(*target.get_pixel(5, 5), Rgb([255, 9, 9]));

        // Check that were the only copied pixel.
        assert_eq!(
            target.iter().copied().map(usize::from).sum::<usize>(),
            3 * (255 + 8 + 9)
        );
    }

    #[test]
    fn copy_from_band() {
        let source = RgbImage::from_fn(16, 8, |x, y| Rgb([x as u8, y as u8, 0]));
        let mut target = RgbImage::new(16, 16);

        assert!(target.copy_from(&source, 0, 4).is_ok());

        let lhs = source.as_chunks::<48>().0;
        let rhs = &target.as_chunks::<48>().0[4..12];

        assert!(lhs.eq(rhs));
    }

    #[test]
    fn copy_from_pixel() {
        let bg = Rgb([255, 0, 128]);
        let samples = crate::flat::FlatSamples::with_monocolor(&bg, 4, 4);
        let source = samples.as_view().unwrap();

        let mut target = RgbImage::new(16, 16);
        assert!(target.copy_from(&source, 4, 4).is_ok());

        for i in 4..8 {
            for j in 4..8 {
                assert_eq!(*target.get_pixel(i, j), bg);
            }
        }

        assert_eq!(
            target.iter().copied().map(usize::from).sum::<usize>(),
            16 * (255 + 128)
        );
    }

    #[test]
    fn copy_from_strided() {
        #[rustfmt::skip]
        let sample_data = [
            1, 0xff, 0, 0, 2, 0xff,
            3, 0xff, 0, 0, 4, 0xff
        ];

        let samples = crate::flat::FlatSamples {
            samples: &sample_data,
            layout: crate::flat::SampleLayout {
                channels: 2,
                channel_stride: 1,
                width: 2,
                width_stride: 4,
                height: 2,
                height_stride: 6,
            },
            color_hint: None,
        };

        let source = samples.as_view::<LumaA<u8>>().unwrap();
        let mut target = crate::GrayAlphaImage::new(16, 16);
        assert!(target.copy_from(&source, 4, 4).is_ok());

        assert_eq!(*target.get_pixel(4, 4), LumaA([1, 0xff]));
        assert_eq!(*target.get_pixel(5, 4), LumaA([2, 0xff]));
        assert_eq!(*target.get_pixel(4, 5), LumaA([3, 0xff]));
        assert_eq!(*target.get_pixel(5, 5), LumaA([4, 0xff]));

        assert_eq!(
            target.iter().copied().map(usize::from).sum::<usize>(),
            sample_data.iter().copied().map(usize::from).sum::<usize>(),
        );
    }

    #[test]
    fn copy_from_strided_subimage() {
        #[rustfmt::skip]
        let sample_data = [
            1, 0xff, 0, 0, 2, 0xff,
            3, 0xff, 0, 0, 4, 0xff
        ];

        let samples = crate::flat::FlatSamples {
            samples: &sample_data,
            layout: crate::flat::SampleLayout {
                channels: 2,
                channel_stride: 1,
                width: 2,
                width_stride: 4,
                height: 2,
                height_stride: 6,
            },
            color_hint: None,
        };

        let view = samples.as_view::<LumaA<u8>>().unwrap();
        let source = view.view(Rect::from_xy_ranges(1..2, 0..2));

        let mut target = crate::GrayAlphaImage::new(16, 16);
        assert!(target.copy_from(&*source, 4, 4).is_ok());

        assert_eq!(*target.get_pixel(4, 4), LumaA([2, 0xff]));
        assert_eq!(*target.get_pixel(4, 5), LumaA([4, 0xff]));

        assert_eq!(
            target.iter().copied().map(usize::from).sum::<usize>(),
            2usize + 0xff + 4 + 0xff
        );
    }

    #[test]
    fn copy_from_subimage_subimage() {
        let mut source = RgbImage::new(16, 16);
        let mut target = RgbImage::new(16, 16);

        source.put_pixel(8, 8, Rgb([255, 8, 8]));
        source.put_pixel(9, 8, Rgb([255, 9, 8]));
        source.put_pixel(9, 9, Rgb([255, 9, 9]));

        let view = source.view(Rect::from_xy_ranges(8..10, 8..10));
        let view = view.view(Rect::from_xy_ranges(1..2, 0..1));
        assert!(target.copy_from(&*view, 4, 4).is_ok());

        // Check the pixel was copied.
        assert_eq!(*target.get_pixel(4, 4), Rgb([255, 9, 8]));

        // Check that was the only copied pixel.
        assert_eq!(
            target.iter().copied().map(usize::from).sum::<usize>(),
            255 + 9 + 8
        );
    }

    #[test]
    fn copy_from_planar() {
        #[rustfmt::skip]
        let sample_data = [
            // R plane (2x2)
            10, 20,
            30, 40,
            // G plane (2x2)
            50, 60,
            70, 80,
            // B plane (2x2)
            90, 100,
            110, 120,
        ];

        let samples = crate::flat::FlatSamples {
            samples: &sample_data,
            layout: crate::flat::SampleLayout {
                channels: 3,
                channel_stride: 4,
                width: 2,
                width_stride: 1,
                height: 2,
                height_stride: 2,
            },
            color_hint: None,
        };

        let source = samples.as_view::<Rgb<u8>>().unwrap();
        let mut target = RgbImage::new(4, 4);
        assert!(target.copy_from(&source, 1, 1).is_ok());

        assert_eq!(*target.get_pixel(1, 1), Rgb([10, 50, 90]));
        assert_eq!(*target.get_pixel(2, 1), Rgb([20, 60, 100]));
        assert_eq!(*target.get_pixel(1, 2), Rgb([30, 70, 110]));
        assert_eq!(*target.get_pixel(2, 2), Rgb([40, 80, 120]));

        // Also test a sub-view of the planar image.
        let sub = source.view(Rect::from_xy_ranges(1..2, 0..2));
        let mut sub_target = RgbImage::new(2, 2);
        assert!(sub_target.copy_from(&*sub, 0, 0).is_ok());
        assert_eq!(*sub_target.get_pixel(0, 0), Rgb([20, 60, 100]));
        assert_eq!(*sub_target.get_pixel(0, 1), Rgb([40, 80, 120]));
    }

    #[test]
    fn copy_from_aliased_channels() {
        let samples = crate::flat::FlatSamples {
            samples: &[42u8],
            layout: crate::flat::SampleLayout {
                channels: 3,
                channel_stride: 0,
                width: 2,
                width_stride: 0,
                height: 2,
                height_stride: 0,
            },
            color_hint: None,
        };

        let source = samples.as_view::<Rgb<u8>>().unwrap();
        let mut target = RgbImage::new(2, 2);
        assert!(target.copy_from(&source, 0, 0).is_ok());

        for p in target.pixels() {
            assert_eq!(*p, Rgb([42, 42, 42]));
        }

        // Case where width_stride == CHANNEL_COUNT while channel_stride == 0.
        let row_strided_samples = crate::flat::FlatSamples {
            samples: &[10u8, 0, 0, 20, 0, 0, 30, 0, 0, 40],
            layout: crate::flat::SampleLayout {
                channels: 3,
                channel_stride: 0,
                width: 2,
                width_stride: 3,
                height: 2,
                height_stride: 6,
            },
            color_hint: None,
        };

        let source = row_strided_samples.as_view::<Rgb<u8>>().unwrap();
        let mut target = RgbImage::new(2, 2);
        assert!(target.copy_from(&source, 0, 0).is_ok());

        assert_eq!(*target.get_pixel(0, 0), Rgb([10, 10, 10]));
        assert_eq!(*target.get_pixel(1, 0), Rgb([20, 20, 20]));
        assert_eq!(*target.get_pixel(0, 1), Rgb([30, 30, 30]));
        assert_eq!(*target.get_pixel(1, 1), Rgb([40, 40, 40]));
    }

    #[test]
    fn expend_palette() {
        let gray = GrayImage::from_fn(3, 1, |x, _| Luma([x as u8]));
        let expanded = gray.expand_palette(&[(255, 0, 0), (1, 2, 3), (255, 255, 255)], None);

        assert_eq!(expanded.get_pixel(0, 0), &Rgba([255, 0, 0, 255]));
        assert_eq!(expanded.get_pixel(1, 0), &Rgba([1, 2, 3, 255]));
        assert_eq!(expanded.get_pixel(2, 0), &Rgba([255, 255, 255, 255]));

        // issue #2918
        let indexes = GrayImage::from_pixel(2, 2, Luma([0]));
        let expanded = indexes.expand_palette(&[(255, 255, 255)], None);

        assert_eq!(expanded.get_pixel(1, 0), &Rgba([255, 255, 255, 255]));
        assert_eq!(expanded.get_pixel(0, 1), &Rgba([255, 255, 255, 255]));
        assert_eq!(expanded.get_pixel(1, 1), &Rgba([255, 255, 255, 255]));
        assert_eq!(expanded.get_pixel(0, 0), &Rgba([255, 255, 255, 255]));
    }

    #[test]
    fn alpha_mask_of_gray() {
        let image: GrayImage = ImageBuffer::new(4, 4);
        let mask = image.to_alpha_mask();
        assert_eq!(mask.as_raw(), &[255; 16]);
    }

    #[test]
    #[rustfmt::skip]
    fn alpha_mask_extraction() {
        let image: ImageBuffer<LumaA<u8>, _> = ImageBuffer::from_raw(4, 4, vec![
            0, 1, 0, 2, 0, 3, 0, 4,
            0, 5, 0, 6, 0, 7, 0, 8,
            0, 9, 0, 10, 0, 11, 0, 12,
            0, 13, 0, 14, 0, 15, 0, 16,
        ]).unwrap();

        let mask = image.to_alpha_mask();
        assert_eq!(mask.as_raw(), &(1u8..17).collect::<Vec<_>>());
    }

    #[test]
    fn apply_alpha_mask() {
        let mut image: ImageBuffer<LumaA<u8>, _> = ImageBuffer::new(4, 4);

        let alpha = ImageBuffer::from_pixel(4, 4, Luma([255]));
        image.set_alpha_channel(&alpha).expect("can apply");

        for pixel in image.pixels() {
            assert_eq!(pixel.0, [0, 255]);
        }
    }

    #[test]
    fn apply_alpha_mask_rgb() {
        let mut image: ImageBuffer<Rgba<u8>, _> = ImageBuffer::new(4, 4);

        let alpha = ImageBuffer::from_pixel(4, 4, Luma([255]));
        image.set_alpha_channel(&alpha).expect("can apply");

        for pixel in image.pixels() {
            assert_eq!(pixel.0, [0, 0, 0, 255]);
        }
    }

    #[test]
    fn can_not_apply_alpha_mask() {
        ImageBuffer::<LumaA<u8>, _>::new(4, 4)
            .set_alpha_channel(&ImageBuffer::new(1, 1))
            .expect_err("can not apply with wrong dimensions");

        ImageBuffer::<Luma<u8>, _>::new(4, 4)
            .set_alpha_channel(&ImageBuffer::new(4, 4))
            .expect_err("can not apply without alpha channel");
        ImageBuffer::<Rgb<u8>, _>::new(4, 4)
            .set_alpha_channel(&ImageBuffer::new(4, 4))
            .expect_err("can not apply without alpha channel");
    }
}

#[cfg(test)]
#[cfg(feature = "benchmarks")]
mod benchmarks {
    use super::{GrayImage, ImageBuffer, Pixel, RgbImage};

    #[bench]
    fn conversion(b: &mut test::Bencher) {
        let mut a: RgbImage = ImageBuffer::new(1000, 1000);
        for p in a.pixels_mut() {
            let rgb = p.channels_mut();
            rgb[0] = 255;
            rgb[1] = 23;
            rgb[2] = 42;
        }

        assert!(a.data[0] != 0);
        b.iter(|| {
            let b: GrayImage = a.convert();
            assert!(0 != b.data[0]);
            assert!(a.data[0] != b.data[0]);
            test::black_box(b);
        });
        b.bytes = 1000 * 1000 * 3;
    }

    #[bench]
    fn image_access_row_by_row(b: &mut test::Bencher) {
        let mut a: RgbImage = ImageBuffer::new(1000, 1000);
        for p in a.pixels_mut() {
            let rgb = p.channels_mut();
            rgb[0] = 255;
            rgb[1] = 23;
            rgb[2] = 42;
        }

        b.iter(move || {
            let image: &RgbImage = test::black_box(&a);
            let mut sum: usize = 0;
            for y in 0..1000 {
                for x in 0..1000 {
                    let pixel = image.get_pixel(x, y);
                    sum = sum.wrapping_add(pixel[0] as usize);
                    sum = sum.wrapping_add(pixel[1] as usize);
                    sum = sum.wrapping_add(pixel[2] as usize);
                }
            }
            test::black_box(sum)
        });

        b.bytes = 1000 * 1000 * 3;
    }

    #[bench]
    fn image_access_col_by_col(b: &mut test::Bencher) {
        let mut a: RgbImage = ImageBuffer::new(1000, 1000);
        for p in a.pixels_mut() {
            let rgb = p.channels_mut();
            rgb[0] = 255;
            rgb[1] = 23;
            rgb[2] = 42;
        }

        b.iter(move || {
            let image: &RgbImage = test::black_box(&a);
            let mut sum: usize = 0;
            for x in 0..1000 {
                for y in 0..1000 {
                    let pixel = image.get_pixel(x, y);
                    sum = sum.wrapping_add(pixel[0] as usize);
                    sum = sum.wrapping_add(pixel[1] as usize);
                    sum = sum.wrapping_add(pixel[2] as usize);
                }
            }
            test::black_box(sum)
        });

        b.bytes = 1000 * 1000 * 3;
    }
}
