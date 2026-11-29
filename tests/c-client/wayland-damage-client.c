/* SPDX-FileCopyrightText: 2026 Edgar Denny
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * wayland-damage-client.c -- the phase-5 gate's client for clause 27's cache case.
 *
 * A real libwayland client that paints one buffer with a pattern every pixel of which
 * is different from its neighbours, then changes *one small rectangle* at a time and
 * damages only that rectangle.  It is the client a renderer's per-buffer texture cache
 * is supposed to be invisible to: the compositor may draw the whole window from a copy
 * it took frames ago, and the pixels still have to be the ones in this mapping.
 *
 * The pattern is a function of the pixel's own position -- red rises with x, green with
 * y, blue with x+y -- so a rectangle uploaded at the wrong offset, or a row uploaded
 * from the wrong place, lands as a visibly wrong patch of colour rather than as a
 * plausible-looking region.  The changed rectangle is magenta, which no pattern pixel
 * can be (red and blue are multiples of 4).
 *
 * --transform N turns the buffer without changing which pixels it changes: the
 * rectangles below are stated in *buffer* pixels, and the damage this client sends is
 * converted to surface coordinates by the same inverse of wl_output's rotation that the
 * compositor has to apply in the other direction.  That is the arithmetic a renderer
 * uses to know which of its copy's pixels are stale, so it is worth a real client.
 *
 * The sequence, and why each frame exists:
 *
 *   frame 0   the whole pattern, damage (0,0,w,h)        -- the texture's first upload
 *   frame 1   ONE rectangle changed, damage that rect    -- a partial upload
 *   frame 2   another rectangle, one row taller          -- and again, elsewhere
 *   park      a commit with no attach and no damage      -- nothing changed, so a
 *                                                           full repaint has nothing
 *                                                           to read
 *
 * Then it exits 0 after the frame callback the compositor owes it.  Like
 * wayland-probe.c this is the *peer*, not the product: it links libwayland-client on
 * purpose (D1 applies to what we ship).
 *
 * --buffers N keeps N buffers alive in one pool and cycles them, which is the client a
 * cache with no bound grows on: each buffer is drawn on its own turn, so each gets a
 * texture of its own, and none of them dies while the client lives.  The sequence
 * becomes one whole-buffer frame per buffer, then the same three rectangles into the
 * buffers in turn; a change is painted into *the buffer it damages*, so every buffer
 * holds the picture as of the last time it was used.  With N = 1 the output and the
 * pixels are exactly what they were, which is why the gate can keep its numbers.
 */

#define _GNU_SOURCE

#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/mman.h>
#include <wayland-client.h>

#define BUFFER_WIDTH 64
#define BUFFER_HEIGHT 48

/* The three changed rectangles, in the buffer's own pixels.  Small on purpose: the
 * gate's evidence is that a full repaint after one of these reads 240 bytes rather
 * than 12,288. */
struct rect {
	int x, y, width, height;
	uint32_t colour;
};

static const struct rect changes[] = {
	{ 8,  6, 10, 6, 0xFFFF00FFu },   /* magenta */
	{ 30, 20, 12, 7, 0xFF00FFFFu },  /* cyan */
	{ 50, 34, 9,  9, 0xFFFFFF00u },  /* yellow */
};

#define N_CHANGES ((int)(sizeof(changes) / sizeof(changes[0])))

static int buffer_transform;
static int buffer_count = 1;

static struct wl_display *display;
static struct wl_registry *registry;
static struct wl_compositor *compositor;
static struct wl_shm *shm;
static int got_frame_callback;

static void frame_done(void *data, struct wl_callback *callback, uint32_t time)
{
	(void)data;
	(void)time;
	got_frame_callback = 1;
	wl_callback_destroy(callback);
}

static const struct wl_callback_listener frame_listener = {
	.done = frame_done,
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

static int create_shm_file(size_t size)
{
	int fd;
	char name[64];

	snprintf(name, sizeof(name), "wayland-damage-client-%d", getpid());
	fd = memfd_create(name, MFD_CLOEXEC);
	if (fd < 0) {
		perror("memfd_create");
		return -1;
	}
	if (ftruncate(fd, (off_t)size) < 0) {
		perror("ftruncate");
		close(fd);
		return -1;
	}
	return fd;
}

/* The pattern: a 2D ramp, so every pixel says where it came from. */
static uint32_t pattern_colour(int x, int y)
{
	uint32_t red = (uint32_t)((x * 4) & 0xFF);
	uint32_t green = (uint32_t)((y * 5) & 0xFF);
	uint32_t blue = (uint32_t)(((x + y) * 2) & 0xFF);

	return 0xFF000000u | (red << 16) | (green << 8) | blue;
}

static void paint_pattern(uint32_t *pixels)
{
	for (int y = 0; y < BUFFER_HEIGHT; y++)
		for (int x = 0; x < BUFFER_WIDTH; x++)
			pixels[y * BUFFER_WIDTH + x] = pattern_colour(x, y);
}

static void paint_rect(uint32_t *pixels, const struct rect *rect)
{
	for (int y = rect->y; y < rect->y + rect->height; y++)
		for (int x = rect->x; x < rect->x + rect->width; x++)
			pixels[y * BUFFER_WIDTH + x] = rect->colour;
}

/* A rectangle of the buffer as a rectangle of the surface, which is the space damage
 * is stated in.  Rotation 0 and the three quarter turns only: the flipped family is a
 * different picture, not a different arithmetic, and this client does not need it. */
static void surface_rect(int bx, int by, int bw, int bh,
			 int *sx, int *sy, int *sw, int *sh)
{
	switch (buffer_transform) {
	case 0:
		*sx = bx; *sy = by; *sw = bw; *sh = bh;
		break;
	case 1:   /* 90 counter-clockwise: the surface's x is the buffer's y */
		*sx = by; *sy = BUFFER_WIDTH - (bx + bw); *sw = bh; *sh = bw;
		break;
	case 2:   /* 180: mirrored into the opposite corner */
		*sx = BUFFER_WIDTH - (bx + bw);
		*sy = BUFFER_HEIGHT - (by + bh);
		*sw = bw; *sh = bh;
		break;
	case 3:   /* 270 counter-clockwise */
		*sx = BUFFER_HEIGHT - (by + bh); *sy = bx; *sw = bh; *sh = bw;
		break;
	default:
		fprintf(stderr, "damage-client: transform %d is not supported\n",
			buffer_transform);
		exit(2);
	}
}

/* Commit and wait for the compositor's frame callback: the one moment at which this
 * client knows a frame containing its pixels has been presented. */
static int commit_and_wait(struct wl_surface *surface)
{
	struct wl_callback *callback;

	got_frame_callback = 0;
	callback = wl_surface_frame(surface);
	wl_callback_add_listener(callback, &frame_listener, NULL);
	wl_surface_commit(surface);
	while (!got_frame_callback) {
		if (wl_display_dispatch(display) < 0) {
			fprintf(stderr, "damage-client: the display connection failed\n");
			return -1;
		}
	}
	return 0;
}

int main(int argc, char **argv)
{
	struct wl_surface *surface;
	struct wl_buffer **buffers;
	uint32_t **pixels;
	struct wl_shm_pool *pool;
	int stride = BUFFER_WIDTH * 4;
	int buffer_size = stride * BUFFER_HEIGHT;
	int size;
	int fd;
	void *mapping;

	for (int i = 1; i < argc; i++) {
		if (strcmp(argv[i], "--transform") == 0 && i + 1 < argc) {
			buffer_transform = atoi(argv[++i]);
		} else if (strcmp(argv[i], "--buffers") == 0 && i + 1 < argc) {
			buffer_count = atoi(argv[++i]);
			if (buffer_count < 1 || buffer_count > 64) {
				fprintf(stderr, "damage-client: --buffers takes 1..64\n");
				return 2;
			}
		} else {
			fprintf(stderr, "damage-client: unknown option: %s\n", argv[i]);
			return 2;
		}
	}

	display = wl_display_connect(NULL);
	if (!display) {
		fprintf(stderr, "damage-client: no display: %s\n", getenv("WAYLAND_DISPLAY"));
		return 1;
	}
	registry = wl_display_get_registry(display);
	wl_registry_add_listener(registry, &registry_listener, NULL);
	wl_display_roundtrip(display);
	if (!compositor || !shm) {
		fprintf(stderr, "damage-client: the compositor offers no wl_compositor and wl_shm\n");
		return 1;
	}

	size = buffer_size * buffer_count;
	fd = create_shm_file((size_t)size);
	if (fd < 0)
		return 1;
	mapping = mmap(NULL, (size_t)size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (mapping == MAP_FAILED) {
		perror("mmap");
		return 1;
	}
	buffers = calloc((size_t)buffer_count, sizeof(*buffers));
	pixels = calloc((size_t)buffer_count, sizeof(*pixels));
	if (!buffers || !pixels) {
		fprintf(stderr, "damage-client: out of memory\n");
		return 1;
	}

	pool = wl_shm_create_pool(shm, fd, size);
	for (int index = 0; index < buffer_count; index++) {
		/* One pool, one subrange per buffer: the pool is the allocation and the
		 * buffers are views of it, which is how a real client with a small pool
		 * behaves (and why a cache keyed on the buffer, not the pool, is the
		 * thing that can grow). */
		buffers[index] = wl_shm_pool_create_buffer(pool, index * buffer_size,
							   BUFFER_WIDTH, BUFFER_HEIGHT,
							   stride, WL_SHM_FORMAT_ARGB8888);
		pixels[index] = (uint32_t *)mapping + index * (BUFFER_WIDTH * BUFFER_HEIGHT);
		paint_pattern(pixels[index]);
	}
	wl_shm_pool_destroy(pool);
	close(fd);

	surface = wl_compositor_create_surface(compositor);
	if (buffer_transform != 0)
		wl_surface_set_buffer_transform(surface, buffer_transform);

	/* one whole-buffer frame per buffer, and the client says so. */
	for (int index = 0; index < buffer_count; index++) {
		wl_surface_attach(surface, buffers[index], 0, 0);
		wl_surface_damage(surface, 0, 0, BUFFER_WIDTH, BUFFER_HEIGHT);
		printf("damage-client: frame %d whole buffer %dx%d", index,
		       BUFFER_WIDTH, BUFFER_HEIGHT);
		if (buffer_count > 1)
			printf(" buffer %d", index);
		printf("\n");
		fflush(stdout);
		if (commit_and_wait(surface) < 0)
			return 1;
	}

	/* one rectangle each, and only that rectangle is damaged.  The rectangle is
	 * painted into the buffer it is stated against, so a buffer that comes back
	 * after a few frames away is still the picture as of its last use. */
	for (int index = 0; index < N_CHANGES; index++) {
		const struct rect *rect = &changes[index];
		int which = index % buffer_count;
		int sx, sy, sw, sh;

		paint_rect(pixels[which], rect);
		surface_rect(rect->x, rect->y, rect->width, rect->height,
			     &sx, &sy, &sw, &sh);
		wl_surface_attach(surface, buffers[which], 0, 0);
		wl_surface_damage(surface, sx, sy, sw, sh);
		printf("damage-client: frame %d rect %d,%d %dx%d damage %d,%d %dx%d",
		       buffer_count + index, rect->x, rect->y, rect->width, rect->height,
		       sx, sy, sw, sh);
		if (buffer_count > 1)
			printf(" buffer %d", which);
		printf("\n");
		fflush(stdout);
		if (commit_and_wait(surface) < 0)
			return 1;
	}

	/* Park: a commit that changes nothing, so that a full repaint forced by the
	 * compositor has a reason to be full and still has nothing to read.  The
	 * callback this arms is the one that lets this client exit after that frame. */
	printf("damage-client: parked\n");
	fflush(stdout);
	if (commit_and_wait(surface) < 0)
		return 1;

	wl_display_roundtrip(display);
	wl_display_disconnect(display);
	return 0;
}
