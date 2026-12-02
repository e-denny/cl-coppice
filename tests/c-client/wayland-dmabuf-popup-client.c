/* SPDX-FileCopyrightText: 2026 Edgar Denny
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * wayland-dmabuf-popup-client.c -- the fixture phase 5's second sentence needs.
 *
 * The gate sentence is "direct scanout engages for a fullscreen 1080p client and
 * disengages on popup".  The engaging half has been measured on card1 three times
 * (D126, D134); the disengaging half has not, because no client here could hold both
 * a fullscreen dma-buf toplevel and an xdg_popup: `weston-simple-vulkan` has no menu,
 * and `wayland-popup-client.c` is a shared-memory window with no dma-buf parent.
 * This is that client.
 *
 * What it does, on a timer, with no input at all -- the card run happens on a VT
 * where nobody can inject a click:
 *
 *   phase direct   a fullscreen, opaque, dma-buf toplevel, redrawn every frame
 *   phase popup    an xdg_popup (shared memory, magenta) opened over it
 *   phase settle   the popup destroyed, the window alone again
 *   done           exits 0
 *
 * Each phase prints one line with a timestamp, so the run's log can say *when* the
 * compositor's `direct=' changed; and the buffer it hands over is named with its
 * size, stride, modifier and buffer scale, because the one thing a direct-scanout
 * run must not leave unstated is what memory it was asked to scan.
 *
 * The buffer is the *physical* size of the configure: the compositor configures
 * fullscreen in layout pixels and a wl_output.scale says how many device pixels each
 * of them is, so a scale-2 screen gets a buffer twice as wide with buffer_scale 2.
 * That is what makes the framebuffer the size of the CRTC's source rectangle -- a flip
 * changes the plane's FB_ID and nothing else (D97's presenter), so a buffer that is
 * not the mode's size is a scaling request nothing here asks for.
 *
 * Like the other fixtures here it is the peer, not the product: it links
 * libwayland-client and libdrm on purpose (D1 applies to what we ship), and it is
 * compiled by the gate and the run script, never installed.
 *
 *   --hold SECONDS         per phase, default 6 (the card run wants seconds to move)
 *   --popup-hold SECONDS   the popup phase alone, default `--hold'
 *   --no-popup             the control: phase direct, then phase settle, no menu
 *   --card PATH            the DRM node the dumb buffer is made on (default card1)
 *   --help                 this text
 */

#define _GNU_SOURCE

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <wayland-client.h>
#include <xf86drm.h>
#include <xf86drmMode.h>
#include <drm/drm_fourcc.h>
#include "xdg-shell-client-protocol.h"
#include "linux-dmabuf-v1-client-protocol.h"

#define POPUP_WIDTH 120
#define POPUP_HEIGHT 80
#define POPUP_COLOUR 0xFFCC33CCu /* premultiplied, opaque magenta */

/* The colours the window cycles through: one per phase, so a captured frame says
 * which phase it came from without reading a clock. */
#define WINDOW_COLOUR_DIRECT 0xFF1E6E28u /* opaque dark green */
#define WINDOW_COLOUR_POPUP 0xFF203060u  /* opaque dark blue */
#define WINDOW_COLOUR_SETTLE 0xFF6E1E28u /* opaque dark red */
#define WINDOW_SQUARE_COLOUR 0xFFFFE000u /* opaque yellow: the moving square */

static struct wl_display *display;
static struct wl_registry *registry;
static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct wl_output *output;
static struct xdg_wm_base *wm_base;
static struct zwp_linux_dmabuf_v1 *dmabuf;

/* What the compositor said it will import: the format/modifier pairs of version 3,
 * which is the version this client binds whatever newer one is offered. */
struct format_pair {
	uint32_t format;
	uint64_t modifier;
};
static struct format_pair *format_pairs;
static size_t format_pair_count;
static int dmabuf_version;

static int output_scale = 1;
static int output_mode_width;
static int output_mode_height;
/* Copied, not kept: libwayland's event strings are only valid inside the callback
 * (the server's buffer is reused once it returns), which is how a diagnostic line
 * once read `output HEAD<garbage>` instead of the connector's name. */
static char output_name[64] = "?";

/* The toplevel and its buffer. */
static struct wl_surface *toplevel_surface;
static struct xdg_surface *toplevel_xdg_surface;
static struct xdg_toplevel *toplevel;
static struct wl_callback *frame_callback;
static int toplevel_width;  /* layout pixels, from the configure */
static int toplevel_height;

struct dmabuf {
	int drm_fd;
	uint32_t handle;
	uint32_t stride;
	uint64_t size;
	void *mapping;
	int exported_fd;
	struct wl_buffer *buffer;
	int width;
	int height;
	uint64_t frames;
};
static struct dmabuf dumb;

/* The menu. */
static struct wl_surface *popup_surface;
static struct xdg_surface *popup_xdg_surface;
static struct xdg_popup *popup;
static struct wl_buffer *popup_buffer;
static int popup_width = POPUP_WIDTH;
static int popup_height = POPUP_HEIGHT;
static int popup_mapped;

/* The phases, in the order the sentence names them. */
enum phase {
	PHASE_WAITING, /* no buffer on screen yet */
	PHASE_DIRECT,
	PHASE_OPENING, /* the popup's configure handshake is in flight */
	PHASE_POPUP,
	PHASE_SETTLE,
	PHASE_DONE
};
static enum phase phase = PHASE_WAITING;
static double phase_started;
static int running = 1;
static int dirty;
static int popup_wanted = 1;
static double hold_seconds = 6.0;
static double popup_hold_seconds = -1.0; /* -1: the same as --hold */
static const char *card_path = "/dev/dri/card1";
static int commit_count;

static double now_seconds(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (double)ts.tv_sec + (double)ts.tv_nsec / 1e9;
}

static void say(const char *format, ...) __attribute__((format(printf, 1, 2)));

static void say(const char *format, ...)
{
	va_list arguments;
	va_start(arguments, format);
	printf("[%9.3f] dmabuf-popup: ", now_seconds());
	vprintf(format, arguments);
	printf("\n");
	va_end(arguments);
	fflush(stdout);
}

static void fail(const char *what)
{
	fprintf(stderr, "dmabuf-popup: FAIL %s: %s\n", what, strerror(errno));
	exit(1);
}

/* ------------------------------------------------------------------------- */
/* Shared memory, for the menu                                               */
/* ------------------------------------------------------------------------- */

static struct wl_buffer *make_shm_buffer(int width, int height, uint32_t colour)
{
	size_t stride = (size_t)width * 4;
	size_t size = stride * (size_t)height;
	int fd = memfd_create("cl-wayland-dmabuf-popup", MFD_CLOEXEC);
	if (fd < 0)
		return NULL;
	if (ftruncate(fd, (off_t)size) < 0) {
		close(fd);
		return NULL;
	}
	uint32_t *pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (pixels == MAP_FAILED) {
		close(fd);
		return NULL;
	}
	for (size_t index = 0; index < (size_t)width * (size_t)height; index++)
		pixels[index] = colour;
	munmap(pixels, size);

	struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, (int32_t)size);
	struct wl_buffer *buffer = wl_shm_pool_create_buffer(pool, 0, width, height,
							    (int32_t)stride,
							    WL_SHM_FORMAT_ARGB8888);
	wl_shm_pool_destroy(pool);
	close(fd);
	return buffer;
}

/* ------------------------------------------------------------------------- */
/* The dma-buf: a libdrm dumb buffer, exported and described                 */
/* ------------------------------------------------------------------------- */

static int modifiers_supported(void)
{
	/* Version 3 sends `modifier' after each `format'; below that a client may only
	 * assume LINEAR, which is what a dumb buffer is. */
	return dmabuf_version >= 3;
}

static int pair_offered(uint32_t format, uint64_t modifier)
{
	if (!modifiers_supported())
		return format == DRM_FORMAT_XRGB8888;
	for (size_t index = 0; index < format_pair_count; index++) {
		if (format_pairs[index].format == format &&
		    format_pairs[index].modifier == modifier)
			return 1;
	}
	return 0;
}

static void destroy_dmabuf(void)
{
	if (dumb.buffer) {
		wl_buffer_destroy(dumb.buffer);
		dumb.buffer = NULL;
	}
	if (dumb.mapping && dumb.mapping != MAP_FAILED) {
		munmap(dumb.mapping, dumb.size);
		dumb.mapping = NULL;
	}
	if (dumb.drm_fd >= 0) {
		struct drm_mode_destroy_dumb destroy = { .handle = dumb.handle };
		if (dumb.handle)
			ioctl(dumb.drm_fd, DRM_IOCTL_MODE_DESTROY_DUMB, &destroy);
		if (dumb.exported_fd >= 0)
			close(dumb.exported_fd);
		close(dumb.drm_fd);
	}
	memset(&dumb, 0, sizeof(dumb));
	dumb.drm_fd = -1;
	dumb.exported_fd = -1;
}

/* What the last frame painted, so the next one can be a square and not a memset: at
 * 3840x2160 a full repaint of every frame is 33 MB per commit, which would make this
 * client's own cost part of what the compositor is being measured for. */
static int square_x = -1;
static int square_y = -1;
static int square_size;
static int erased_x = -1; /* where the square was painted out this frame */
static int erased_y = -1;
static int erased_size;
static uint32_t painted_background;
static int needs_full_paint = 1;

static uint32_t phase_colour(void);

static void create_dmabuf(int width, int height)
{
	if (!pair_offered(DRM_FORMAT_XRGB8888, DRM_FORMAT_MOD_LINEAR)) {
		fprintf(stderr,
			"dmabuf-popup: FAIL the compositor does not offer XRGB8888 with "
			"LINEAR, which is what a dumb buffer is (%zu pair(s) offered)\n",
			format_pair_count);
		exit(1);
	}

	destroy_dmabuf();
	dumb.drm_fd = open(card_path, O_RDWR | O_CLOEXEC);
	if (dumb.drm_fd < 0)
		fail(card_path);

	struct drm_mode_create_dumb create = {
		.width = (uint32_t)width,
		.height = (uint32_t)height,
		.bpp = 32,
	};
	if (ioctl(dumb.drm_fd, DRM_IOCTL_MODE_CREATE_DUMB, &create) < 0)
		fail("DRM_IOCTL_MODE_CREATE_DUMB");
	dumb.handle = create.handle;
	dumb.stride = create.pitch;
	dumb.size = create.size;

	struct drm_mode_map_dumb map = { .handle = create.handle };
	if (ioctl(dumb.drm_fd, DRM_IOCTL_MODE_MAP_DUMB, &map) < 0)
		fail("DRM_IOCTL_MODE_MAP_DUMB");
	dumb.mapping = mmap(NULL, dumb.size, PROT_READ | PROT_WRITE, MAP_SHARED,
			    dumb.drm_fd, (off_t)map.offset);
	if (dumb.mapping == MAP_FAILED)
		fail("mmap(dumb buffer)");

	if (drmPrimeHandleToFD(dumb.drm_fd, dumb.handle, DRM_CLOEXEC,
			       &dumb.exported_fd) < 0)
		fail("drmPrimeHandleToFD");

	struct zwp_linux_buffer_params_v1 *params =
		zwp_linux_dmabuf_v1_create_params(dmabuf);
	zwp_linux_buffer_params_v1_add(params, dumb.exported_fd, 0, 0, dumb.stride,
				       (uint32_t)(DRM_FORMAT_MOD_LINEAR >> 32),
				       (uint32_t)(DRM_FORMAT_MOD_LINEAR & 0xffffffffu));
	dumb.buffer = zwp_linux_buffer_params_v1_create_immed(params, width, height,
							      DRM_FORMAT_XRGB8888, 0);
	zwp_linux_buffer_params_v1_destroy(params);
	if (!dumb.buffer) {
		fprintf(stderr, "dmabuf-popup: FAIL create_immed answered nothing\n");
		exit(1);
	}
	dumb.width = width;
	dumb.height = height;
	needs_full_paint = 1;
	square_size = 0;
	say("buffer %dx%d, stride %u, %ju bytes, XR24 modifier #x0, buffer_scale %d",
	    width, height, dumb.stride, (uintmax_t)dumb.size, output_scale);
}

static void fill_rect(uint32_t *pixels, size_t pitch_words, int x0, int y0, int width,
		      int height, uint32_t colour)
{
	for (int y = 0; y < height; y++) {
		int py = y0 + y;
		if (py < 0 || py >= dumb.height)
			continue;
		for (int x = 0; x < width; x++) {
			int px = x0 + x;
			if (px >= 0 && px < dumb.width)
				pixels[(size_t)py * pitch_words + (size_t)px] = colour;
		}
	}
}

/* Returns 1 when the whole buffer changed (a phase began), 0 when only the square
 * moved -- which is also the damage the caller then names. */
static int paint_dmabuf(int tick)
{
	uint32_t *pixels = dumb.mapping;
	size_t pitch_words = dumb.stride / 4;
	uint32_t background = phase_colour();
	int size = dumb.height / 6 + 2; /* a square, never zero, never the whole screen */
	int full = 0;

	erased_x = -1;
	if (needs_full_paint || background != painted_background) {
		fill_rect(pixels, pitch_words, 0, 0, dumb.width, dumb.height, background);
		painted_background = background;
		needs_full_paint = 0;
		square_size = 0;
		full = 1;
	} else if (square_size > 0) {
		erased_x = square_x;
		erased_y = square_y;
		erased_size = square_size;
		fill_rect(pixels, pitch_words, square_x, square_y, square_size, square_size,
			  painted_background);
	}
	/* One moving square, so every commit changes something: a client that draws the
	 * same pixels is a client whose frames the compositor may rightly decide not to
	 * draw, and the run would then have no `direct=' lines to read. */
	square_x = (tick * 7) % (dumb.width > size ? dumb.width - size : 1);
	square_y = dumb.height / 3;
	square_size = size;
	fill_rect(pixels, pitch_words, square_x, square_y, size, size,
		  WINDOW_SQUARE_COLOUR);
	return full;
}

/* ------------------------------------------------------------------------- */
/* The toplevel                                                              */
/* ------------------------------------------------------------------------- */

static uint32_t phase_colour(void)
{
	switch (phase) {
	case PHASE_POPUP:
	case PHASE_OPENING:
		return WINDOW_COLOUR_POPUP;
	case PHASE_SETTLE:
		return WINDOW_COLOUR_SETTLE;
	default:
		return WINDOW_COLOUR_DIRECT;
	}
}

static void arm_frame_callback(void);

static void commit_toplevel(void)
{
	int full;

	if (!dumb.buffer)
		return;
	full = paint_dmabuf(commit_count);
	wl_surface_set_buffer_scale(toplevel_surface, output_scale);
	wl_surface_attach(toplevel_surface, dumb.buffer, 0, 0);
	if (full) {
		wl_surface_damage(toplevel_surface, 0, 0,
				  dumb.width / output_scale, dumb.height / output_scale);
	} else {
		/* Both where it was and where it is: the compositor needs the square
		 * painted out as well as in. */
		if (erased_x >= 0)
			wl_surface_damage(toplevel_surface,
					  erased_x / output_scale,
					  erased_y / output_scale,
					  erased_size / output_scale + 1,
					  erased_size / output_scale + 1);
		wl_surface_damage(toplevel_surface,
				  square_x / output_scale, square_y / output_scale,
				  square_size / output_scale + 1,
				  square_size / output_scale + 1);
	}
	arm_frame_callback();
	wl_surface_commit(toplevel_surface);
	dumb.frames++;
	commit_count++;
}

static void frame_done(void *data, struct wl_callback *callback, uint32_t time)
{
	(void)data;
	(void)time;
	wl_callback_destroy(callback);
	frame_callback = NULL;
	dirty = 1;
}

static const struct wl_callback_listener frame_listener = {
	.done = frame_done,
};

static void arm_frame_callback(void)
{
	if (!frame_callback) {
		frame_callback = wl_surface_frame(toplevel_surface);
		wl_callback_add_listener(frame_callback, &frame_listener, NULL);
	}
}

static void wm_base_ping(void *data, struct xdg_wm_base *base, uint32_t serial)
{
	(void)data;
	xdg_wm_base_pong(base, serial);
}

static const struct xdg_wm_base_listener wm_base_listener = {
	.ping = wm_base_ping,
};

static void enter_phase(enum phase next)
{
	phase = next;
	phase_started = now_seconds();
	switch (next) {
	case PHASE_DIRECT:
		say("phase direct: a fullscreen dma-buf window, no menu");
		break;
	case PHASE_POPUP:
		say("phase popup: the menu is up");
		break;
	case PHASE_SETTLE:
		say("phase settle: the menu is gone");
		break;
	case PHASE_DONE:
		say("done: %d commits, %ju frames presented through the window",
		    commit_count, (uintmax_t)dumb.frames);
		break;
	default:
		break;
	}
}

static void toplevel_surface_configure(void *data, struct xdg_surface *surface,
				       uint32_t serial)
{
	(void)data;
	xdg_surface_ack_configure(surface, serial);

	int width = toplevel_width > 0 ? toplevel_width : 200;
	int height = toplevel_height > 0 ? toplevel_height : 150;
	int device_width = width * output_scale;
	int device_height = height * output_scale;

	if (device_width != dumb.width || device_height != dumb.height) {
		create_dmabuf(device_width, device_height);
		say("toplevel configured %dx%d layout (%dx%d device) at scale %d",
		    width, height, device_width, device_height, output_scale);
	}
	arm_frame_callback();
	commit_toplevel();
	dirty = 0;
	if (phase == PHASE_WAITING)
		enter_phase(PHASE_DIRECT);
}

static const struct xdg_surface_listener toplevel_surface_listener = {
	.configure = toplevel_surface_configure,
};

static void toplevel_configure(void *data, struct xdg_toplevel *t, int32_t width,
			       int32_t height, struct wl_array *states)
{
	(void)data;
	(void)t;
	(void)states;
	if (width > 0)
		toplevel_width = (int)width;
	if (height > 0)
		toplevel_height = (int)height;
	say("toplevel configure %dx%d", (int)width, (int)height);
}

static void toplevel_close(void *data, struct xdg_toplevel *t)
{
	(void)data;
	(void)t;
	say("the compositor asked the window to close");
	running = 0;
}

static const struct xdg_toplevel_listener toplevel_listener = {
	.configure = toplevel_configure,
	.close = toplevel_close,
};

/* ------------------------------------------------------------------------- */
/* The menu                                                                  */
/* ------------------------------------------------------------------------- */

static void popup_configure(void *data, struct xdg_popup *p, int32_t x, int32_t y,
			    int32_t width, int32_t height)
{
	(void)data;
	(void)p;
	popup_width = width > 0 ? (int)width : POPUP_WIDTH;
	popup_height = height > 0 ? (int)height : POPUP_HEIGHT;
	say("popup configure %d,%d %dx%d", (int)x, (int)y, popup_width, popup_height);
}

static void popup_done(void *data, struct xdg_popup *p)
{
	(void)data;
	(void)p;
	say("popup_done: the compositor dismissed the menu");
	popup_mapped = 0;
}

static const struct xdg_popup_listener popup_listener = {
	.configure = popup_configure,
	.popup_done = popup_done,
};

static void popup_surface_configure(void *data, struct xdg_surface *surface,
				    uint32_t serial)
{
	(void)data;
	xdg_surface_ack_configure(surface, serial);
	if (!popup_mapped) {
		popup_buffer = make_shm_buffer(popup_width, popup_height, POPUP_COLOUR);
		if (!popup_buffer) {
			fprintf(stderr, "dmabuf-popup: FAIL the menu's shm buffer\n");
			running = 0;
			return;
		}
		wl_surface_attach(popup_surface, popup_buffer, 0, 0);
		wl_surface_damage(popup_surface, 0, 0, popup_width, popup_height);
		wl_surface_commit(popup_surface);
		popup_mapped = 1;
		/* The menu is on screen only once this handshake is done, so the
		 * popup phase's clock starts here rather than at the request. */
		enter_phase(PHASE_POPUP);
	}
}

static const struct xdg_surface_listener popup_surface_listener = {
	.configure = popup_surface_configure,
};

static void open_popup(void)
{
	struct xdg_positioner *positioner = xdg_wm_base_create_positioner(wm_base);
	if (!positioner) {
		fprintf(stderr, "dmabuf-popup: FAIL create_positioner\n");
		exit(1);
	}
	xdg_positioner_set_size(positioner, POPUP_WIDTH, POPUP_HEIGHT);
	/* Anchored inside the parent's window: the compositor constrains it to the
	 * output from here, which is the same path a real menu takes. */
	xdg_positioner_set_anchor_rect(positioner, toplevel_width / 3,
				       toplevel_height / 3, 8, 8);
	xdg_positioner_set_anchor(positioner, XDG_POSITIONER_ANCHOR_TOP_LEFT);
	xdg_positioner_set_gravity(positioner, XDG_POSITIONER_GRAVITY_BOTTOM_RIGHT);
	xdg_positioner_set_constraint_adjustment(
		positioner,
		XDG_POSITIONER_CONSTRAINT_ADJUSTMENT_SLIDE_X |
			XDG_POSITIONER_CONSTRAINT_ADJUSTMENT_SLIDE_Y);

	popup_surface = wl_compositor_create_surface(compositor);
	popup_xdg_surface = xdg_wm_base_get_xdg_surface(wm_base, popup_surface);
	xdg_surface_add_listener(popup_xdg_surface, &popup_surface_listener, NULL);
	popup = xdg_surface_get_popup(popup_xdg_surface, toplevel_xdg_surface,
				      positioner);
	xdg_popup_add_listener(popup, &popup_listener, NULL);
	xdg_positioner_destroy(positioner);
	say("popup requested %dx%d, parent-relative", POPUP_WIDTH, POPUP_HEIGHT);
	phase = PHASE_OPENING;
	wl_surface_commit(popup_surface);
}

static void close_popup(void)
{
	/* The order the protocol requires: the role first, then the surface that
	 * carried it.  Destroying the popup unmaps it, which is what the compositor's
	 * frame after this one says. */
	if (popup) {
		xdg_popup_destroy(popup);
		popup = NULL;
	}
	if (popup_xdg_surface) {
		xdg_surface_destroy(popup_xdg_surface);
		popup_xdg_surface = NULL;
	}
	if (popup_surface) {
		wl_surface_destroy(popup_surface);
		popup_surface = NULL;
	}
	if (popup_buffer) {
		wl_buffer_destroy(popup_buffer);
		popup_buffer = NULL;
	}
	popup_mapped = 0;
}

/* ------------------------------------------------------------------------- */
/* Registry                                                                  */
/* ------------------------------------------------------------------------- */

static void dmabuf_format(void *data, struct zwp_linux_dmabuf_v1 *object,
			  uint32_t format)
{
	(void)data;
	(void)object;
	format_pairs = realloc(format_pairs,
			       (format_pair_count + 1) * sizeof(*format_pairs));
	if (!format_pairs)
		fail("realloc(format pairs)");
	format_pairs[format_pair_count].format = format;
	format_pairs[format_pair_count].modifier = DRM_FORMAT_MOD_LINEAR;
	format_pair_count++;
}

static void dmabuf_modifier(void *data, struct zwp_linux_dmabuf_v1 *object,
			    uint32_t format, uint32_t modifier_hi,
			    uint32_t modifier_lo)
{
	(void)data;
	(void)object;
	/* A format event's entry and its modifier events: the pair is (format,
	 * modifier), so a modifier replaces the LINEAR a bare format implied. */
	uint64_t modifier = ((uint64_t)modifier_hi << 32) | modifier_lo;
	for (size_t index = 0; index < format_pair_count; index++) {
		if (format_pairs[index].format == format &&
		    format_pairs[index].modifier == DRM_FORMAT_MOD_LINEAR &&
		    modifier != DRM_FORMAT_MOD_LINEAR) {
			format_pairs[index].modifier = modifier;
			return;
		}
	}
	format_pairs = realloc(format_pairs,
			       (format_pair_count + 1) * sizeof(*format_pairs));
	if (!format_pairs)
		fail("realloc(format pairs)");
	format_pairs[format_pair_count].format = format;
	format_pairs[format_pair_count].modifier = modifier;
	format_pair_count++;
}

static const struct zwp_linux_dmabuf_v1_listener dmabuf_listener = {
	.format = dmabuf_format,
	.modifier = dmabuf_modifier,
};

static void output_geometry(void *data, struct wl_output *o, int32_t x, int32_t y,
			    int32_t physical_width, int32_t physical_height,
			    int32_t subpixel, const char *make, const char *model,
			    int32_t transform)
{
	(void)data;
	(void)o;
	(void)x;
	(void)y;
	(void)physical_width;
	(void)physical_height;
	(void)subpixel;
	(void)make;
	(void)model;
	(void)transform;
}

static void output_mode(void *data, struct wl_output *o, uint32_t flags,
			int32_t width, int32_t height, int32_t refresh)
{
	(void)data;
	(void)o;
	(void)refresh;
	if (flags & WL_OUTPUT_MODE_CURRENT) {
		output_mode_width = (int)width;
		output_mode_height = (int)height;
	}
}

static void output_done(void *data, struct wl_output *o)
{
	(void)data;
	(void)o;
}

static void output_scale_event(void *data, struct wl_output *o, int32_t factor)
{
	(void)data;
	(void)o;
	output_scale = factor > 0 ? (int)factor : 1;
}

static void output_name_event(void *data, struct wl_output *o, const char *name)
{
	(void)data;
	(void)o;
	snprintf(output_name, sizeof(output_name), "%s", name ? name : "?");
}

static void output_description(void *data, struct wl_output *o, const char *description)
{
	(void)data;
	(void)o;
	(void)description;
}

static const struct wl_output_listener output_listener = {
	.geometry = output_geometry,
	.mode = output_mode,
	.done = output_done,
	.scale = output_scale_event,
	.name = output_name_event,
	.description = output_description,
};

static void registry_global(void *data, struct wl_registry *reg, uint32_t name,
			    const char *interface, uint32_t version)
{
	(void)data;
	if (strcmp(interface, "wl_compositor") == 0 && !compositor) {
		compositor = wl_registry_bind(reg, name, &wl_compositor_interface,
					      version < 3 ? version : 3);
	} else if (strcmp(interface, "wl_shm") == 0 && !shm) {
		shm = wl_registry_bind(reg, name, &wl_shm_interface, 1);
	} else if (strcmp(interface, "wl_output") == 0 && !output) {
		/* Version 4 for `name': a diagnostic that says "output ? 200x150" is half
		 * a diagnostic.  The listener below answers every event this version
		 * may send. */
		output = wl_registry_bind(reg, name, &wl_output_interface,
					  version < 4 ? version : 4);
		wl_output_add_listener(output, &output_listener, NULL);
	} else if (strcmp(interface, "xdg_wm_base") == 0 && !wm_base) {
		wm_base = wl_registry_bind(reg, name, &xdg_wm_base_interface, 1);
		xdg_wm_base_add_listener(wm_base, &wm_base_listener, NULL);
	} else if (strcmp(interface, "zwp_linux_dmabuf_v1") == 0 && !dmabuf) {
		/* Version 3 is the last one that needs no feedback parser, and the
		 * protocol keeps sending format/modifier to such a client. */
		dmabuf_version = version < 3 ? (int)version : 3;
		dmabuf = wl_registry_bind(reg, name, &zwp_linux_dmabuf_v1_interface,
					  (uint32_t)dmabuf_version);
		zwp_linux_dmabuf_v1_add_listener(dmabuf, &dmabuf_listener, NULL);
	}
}

static void registry_global_remove(void *data, struct wl_registry *reg, uint32_t name)
{
	(void)data;
	(void)reg;
	(void)name;
}

static const struct wl_registry_listener registry_listener = {
	.global = registry_global,
	.global_remove = registry_global_remove,
};

/* ------------------------------------------------------------------------- */
/* Timer                                                                    */
/* ------------------------------------------------------------------------- */

static void advance_phases(void)
{
	double now = now_seconds();
	double elapsed = now - phase_started;
	double popup_hold = popup_hold_seconds >= 0.0 ? popup_hold_seconds : hold_seconds;

	switch (phase) {
	case PHASE_DIRECT:
		if (elapsed >= hold_seconds) {
			if (popup_wanted)
				open_popup();
			else
				enter_phase(PHASE_SETTLE);
		}
		break;
	case PHASE_POPUP:
		if (elapsed >= popup_hold) {
			close_popup();
			enter_phase(PHASE_SETTLE);
		}
		break;
	case PHASE_SETTLE:
		if (elapsed >= hold_seconds) {
			enter_phase(PHASE_DONE);
			running = 0;
		}
		break;
	default:
		break;
	}
}

/* ------------------------------------------------------------------------- */

static void usage(FILE *stream)
{
	fprintf(stream,
		"usage: wayland-dmabuf-popup-client [OPTION...]\n"
		"  --hold SECONDS       seconds per phase (default 6)\n"
		"  --popup-hold SECONDS seconds with the menu up (default --hold)\n"
		"  --no-popup           no menu: the control run\n"
		"  --card PATH          the DRM node for the dumb buffer (default /dev/dri/card1)\n"
		"  --help               this text\n");
}

int main(int argc, char **argv)
{
	dumb.drm_fd = -1;
	dumb.exported_fd = -1;

	for (int index = 1; index < argc; index++) {
		if (strcmp(argv[index], "--hold") == 0 && index + 1 < argc) {
			hold_seconds = atof(argv[++index]);
		} else if (strcmp(argv[index], "--popup-hold") == 0 && index + 1 < argc) {
			popup_hold_seconds = atof(argv[++index]);
		} else if (strcmp(argv[index], "--no-popup") == 0) {
			popup_wanted = 0;
		} else if (strcmp(argv[index], "--card") == 0 && index + 1 < argc) {
			card_path = argv[++index];
		} else if (strcmp(argv[index], "--help") == 0) {
			usage(stdout);
			return 0;
		} else {
			fprintf(stderr, "dmabuf-popup: unknown argument %s\n", argv[index]);
			usage(stderr);
			return 2;
		}
	}
	if (hold_seconds <= 0.0) {
		fprintf(stderr, "dmabuf-popup: --hold must be positive\n");
		return 2;
	}

	/* Line-buffered even into a pipe: the run's log is the evidence, and a
	 * client that buffered its phases until exit would look like a hang. */
	setvbuf(stdout, NULL, _IOLBF, 0);

	display = wl_display_connect(NULL);
	if (!display)
		fail("cannot connect to WAYLAND_DISPLAY");

	registry = wl_display_get_registry(display);
	wl_registry_add_listener(registry, &registry_listener, NULL);
	if (wl_display_roundtrip(display) < 0)
		fail("the registry roundtrip");

	if (!compositor || !shm || !wm_base || !dmabuf) {
		fprintf(stderr,
			"dmabuf-popup: FAIL wl_compositor, wl_shm, xdg_wm_base and "
			"zwp_linux_dmabuf_v1 must all be offered (a pixman session "
			"offers no dma-buf global, D72)\n");
		return 1;
	}

	/* One more roundtrip: the format/modifier events follow the global. */
	if (wl_display_roundtrip(display) < 0)
		fail("the format roundtrip");
	say("zwp_linux_dmabuf_v1 at version %d, %zu format pair(s) on offer",
	    dmabuf_version, format_pair_count);
	say("output %s %dx%d at scale %d", output_name, output_mode_width,
	    output_mode_height, output_scale);

	toplevel_surface = wl_compositor_create_surface(compositor);
	toplevel_xdg_surface = xdg_wm_base_get_xdg_surface(wm_base, toplevel_surface);
	xdg_surface_add_listener(toplevel_xdg_surface, &toplevel_surface_listener, NULL);
	toplevel = xdg_surface_get_toplevel(toplevel_xdg_surface);
	xdg_toplevel_add_listener(toplevel, &toplevel_listener, NULL);
	xdg_toplevel_set_title(toplevel, "dmabuf-popup-client");
	xdg_toplevel_set_app_id(toplevel, "org.example.dmabuf-popup-client");
	xdg_toplevel_set_fullscreen(toplevel, output);
	wl_surface_commit(toplevel_surface);

	while (running) {
		struct pollfd poll_fd = {
			.fd = wl_display_get_fd(display),
			.events = POLLIN,
		};
		wl_display_flush(display);
		int ready = poll(&poll_fd, 1, 20);
		if (ready < 0 && errno != EINTR)
			fail("poll on the display");
		if (ready > 0 && (poll_fd.revents & POLLIN)) {
			if (wl_display_dispatch(display) < 0)
				fail("dispatch");
		} else if (wl_display_dispatch_pending(display) < 0) {
			fail("dispatch_pending");
		}
		if (dirty) {
			arm_frame_callback();
			commit_toplevel();
			dirty = 0;
		}
		advance_phases();
	}

	close_popup();
	if (toplevel) {
		xdg_toplevel_destroy(toplevel);
		toplevel = NULL;
	}
	if (toplevel_xdg_surface) {
		xdg_surface_destroy(toplevel_xdg_surface);
		toplevel_xdg_surface = NULL;
	}
	if (toplevel_surface) {
		wl_surface_destroy(toplevel_surface);
		toplevel_surface = NULL;
	}
	destroy_dmabuf();
	wl_display_flush(display);
	wl_display_disconnect(display);
	free(format_pairs);
	say("exited 0");
	return 0;
}
