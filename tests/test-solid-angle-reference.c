/*
 * The exact solid angle kernel against independent references, in every
 * region of the geometry, with and without a collimator.
 *
 * The geometry: a detector disk of radius a in the plane z = 0, centred on the
 * origin. An optional conical collimator with an opaque wall: its radius is a
 * at z = 0 and c < a at the aperture, at height H, and the aperture plane is
 * opaque outside the aperture. The point of view is P = (rho, 0, z), z > 0.
 * A point X of the detector is visible from P when
 *   - there is no collimator, or
 *   - z <= H and P is inside the wall: rho <= a - (a - c) z / H (the wall is
 *     convex, so the whole detector is visible), or
 *   - z > H and the line from P to X crosses the aperture plane inside the aperture.
 *
 * Reference A integrates 1/d^2 cos(angle) over the visible part of the detector
 * in cartesian slices: the integral over y is exact, the one over x is an
 * adaptive Gauss-Legendre quadrature. Reference B casts rays from P with a
 * quasi-random sequence and applies the visibility rule above directly, so it
 * does not share the projection of the aperture with the kernel or with A. The
 * kernel is a boundary integral over at most two circular arcs.
 */
#include <config.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include "xmi_private.h"
#include <glib.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
	double a, c, H, rho, z;
	int collimated;
} Config;

static double kernel(const Config *s) {
	// the polar angle of the point of view above the detector plane and its distance
	double r = sqrt(s->rho * s->rho + s->z * s->z);
	double theta = atan2(s->z, s->rho);
	return xmi_solid_angle_exact(s->a, s->c, s->H, s->collimated, r, theta);
}

/* ------------------------------------------------------------ reference A */

#define NGL 20
static double gl_x[NGL], gl_w[NGL];

static void gl_init(void) {
	int i, j;
	for (i = 0 ; i < NGL ; i++) {
		double z = cos(M_PI * (i + 0.75) / (NGL + 0.5)), pp = 0.0;
		for (j = 0 ; j < 100 ; j++) {
			double p1 = 1.0, p2 = 0.0, p3, dz;
			int k;
			for (k = 1 ; k <= NGL ; k++) {
				p3 = p2;
				p2 = p1;
				p1 = ((2.0 * k - 1.0) * z * p2 - (k - 1.0) * p3) / k;
			}
			pp = NGL * (z * p1 - p2) / (z * z - 1.0);
			dz = p1 / pp;
			z -= dz;
			if (fabs(dz) < 1E-16)
				break;
		}
		gl_x[i] = z;
		gl_w[i] = 2.0 / ((1.0 - z * z) * pp * pp);
	}
}

typedef struct {
	const Config *s;
	int mode; // 0: nothing visible, 1: the whole detector, 2: detector and the projection of the aperture
	double xc, R2;
} Ref;

static void ref_setup(const Config *s, Ref *ref) {
	ref->s = s;
	ref->xc = 0.0;
	ref->R2 = 0.0;
	if (!s->collimated) {
		ref->mode = 1;
	}
	else if (s->z <= s->H) {
		ref->mode = s->rho <= s->a - (s->a - s->c) * s->z / s->H ? 1 : 0;
	}
	else {
		ref->mode = 2;
		ref->xc = -s->rho * s->H / (s->z - s->H);
		ref->R2 = s->c * s->z / (s->z - s->H);
	}
}

// integrand of the slice at x: the integral over y of z/(d^2)^(3/2), from -w to w, in closed form
static double slice(const Ref *ref, double x) {
	const Config *s = ref->s;
	double w2 = (s->a - x) * (s->a + x);
	if (w2 <= 0.0)
		return 0.0;
	double w = sqrt(w2);
	if (ref->mode == 2) {
		double wa2 = (ref->R2 - (x - ref->xc)) * (ref->R2 + (x - ref->xc));
		if (wa2 <= 0.0)
			return 0.0;
		double wa = sqrt(wa2);
		if (wa < w)
			w = wa;
	}
	double A2 = (x - s->rho) * (x - s->rho) + s->z * s->z;
	return 2.0 * s->z * w / (A2 * sqrt(A2 + w * w));
}

static double gl(const Ref *ref, double lo, double hi) {
	double mid = 0.5 * (lo + hi), half = 0.5 * (hi - lo), sum = 0.0;
	int i;
	for (i = 0 ; i < NGL ; i++)
		sum += gl_w[i] * slice(ref, mid + half * gl_x[i]);
	return sum * half;
}

// set when the reference did not converge: a sliver of nearly tangent circles that is cut off by the budget
static double ref_tol = 1E-11;
static int adapt_budget, adapt_budget_start = 2000000, reference_failed;

static double adapt(const Ref *ref, double lo, double hi, double whole, double tol, int depth) {
	double mid = 0.5 * (lo + hi);
	double left = gl(ref, lo, mid), right = gl(ref, mid, hi);
	adapt_budget--;
	if (depth >= 40 || adapt_budget <= 0 || fabs(left + right - whole) <= tol)
		return left + right;
	return adapt(ref, lo, mid, left, 0.5 * tol, depth + 1) + adapt(ref, mid, hi, right, 0.5 * tol, depth + 1);
}

static int cmp_double(const void *a, const void *b) {
	double x = *(const double *) a, y = *(const double *) b;
	return x < y ? -1 : (x > y ? 1 : 0);
}

static double reference_a(const Config *s) {
	Ref ref;
	ref_setup(s, &ref);
	if (ref.mode == 0)
		return 0.0;

	double lo = -s->a, hi = s->a;
	if (ref.mode == 2) {
		lo = fmax(lo, ref.xc - ref.R2);
		hi = fmin(hi, ref.xc + ref.R2);
	}
	if (lo >= hi)
		return 0.0;

	// break points: the ends, the foot of the point of view, where the two chords are equally wide
	double pts[40], f;
	int n = 0, i;
	pts[n++] = lo;
	pts[n++] = hi;
	if (s->rho > lo && s->rho < hi)
		pts[n++] = s->rho;
	// the integrand varies on the scale of the height above the detector, around the foot of the point of view
	for (f = s->z ; f < 2.0 * s->a ; f *= 8.0) {
		if (n < 36 && s->rho + f > lo && s->rho + f < hi)
			pts[n++] = s->rho + f;
		if (n < 36 && s->rho - f > lo && s->rho - f < hi)
			pts[n++] = s->rho - f;
	}
	if (ref.mode == 2 && ref.xc != 0.0) {
		double xs = (s->a * s->a - ref.R2 * ref.R2 + ref.xc * ref.xc) / (2.0 * ref.xc);
		if (xs > lo && xs < hi)
			pts[n++] = xs;
	}
	qsort(pts, n, sizeof(double), cmp_double);

	double total = 0.0, wholes[40], scale = 0.0;
	for (i = 0 ; i + 1 < n ; i++) {
		wholes[i] = gl(&ref, pts[i], pts[i + 1]);
		scale += wholes[i];
	}
	adapt_budget = adapt_budget_start;
	for (i = 0 ; i + 1 < n ; i++)
		total += adapt(&ref, pts[i], pts[i + 1], wholes[i], ref_tol * scale + 1E-300, 0);
	if (adapt_budget <= 0)
		reference_failed++;
	return total;
}

/* ------------------------------------------------------------ reference B */

// Monte Carlo estimate of the visible solid angle, with its standard error. The rays are drawn
// uniformly in the azimuth and in the cosine of the polar angle between the rim of the detector and
// the foot of the point of view, so every ray hits the detector; the weight of a ray is the
// width of that range. measure is the estimate of the solid angle of the whole detector, with its error.
// floor is the solid angle below which a handful of hits cannot be told from none.
static double reference_b(const Config *s, unsigned n, double *error, double *floor_, double *measure, double *measure_error) {
	GRand *brng = g_rand_new_with_seed(12345);
	double sum = 0.0, sum2 = 0.0, full = 0.0, full2 = 0.0, max_term = 0.0;
	unsigned i;
	for (i = 0 ; i < n ; i++) {
		double phi = 2.0 * M_PI * g_rand_double(brng), cphi = cos(phi), sphi = sin(phi);
		double disc = s->a * s->a - s->rho * s->rho * sphi * sphi;
		double term = 0.0, vis = 0.0;
		if (disc > 0.0) {
			double sq = sqrt(disc), r1 = -s->rho * cphi - sq, r2 = -s->rho * cphi + sq;
			if (r2 > 0.0) {
				if (r1 < 0.0)
					r1 = 0.0;
				double u_hi = s->z / sqrt(r1 * r1 + s->z * s->z), u_lo = s->z / sqrt(r2 * r2 + s->z * s->z);
				double width = u_hi - u_lo;
				double u = u_lo + width * g_rand_double(brng);
				double r = s->z * sqrt(1.0 - u * u) / u;
				double xx = s->rho + r * cphi, yy = r * sphi;
				int visible = 1;
				if (s->collimated) {
					if (s->z <= s->H) {
						visible = s->rho <= s->a - (s->a - s->c) * s->z / s->H;
					}
					else {
						double t = (s->z - s->H) / s->z;
						double qx = s->rho + (xx - s->rho) * t, qy = yy * t;
						visible = qx * qx + qy * qy <= s->c * s->c;
					}
				}
				term = 2.0 * M_PI * width;
				vis = visible ? term : 0.0;
			}
		}
		full += term;
		full2 += term * term;
		if (term > max_term)
			max_term = term;
		sum += vis;
		sum2 += vis * vis;
	}
	g_rand_free(brng);
	double mean = sum / n, fmean = full / n;
	*error = sqrt(fmax(sum2 / n - mean * mean, 0.0) / n);
	*floor_ = 15.0 * max_term / n;
	if (measure)
		*measure = fmean;
	if (measure_error)
		*measure_error = sqrt(fmax(full2 / n - fmean * fmean, 0.0) / n);
	return mean;
}

/* ------------------------------------------------------------ scenarios */

static GRand *rng;

static double log_uniform(double lo, double hi) {
	return exp(log(lo) + (log(hi) - log(lo)) * g_rand_double(rng));
}

static void set_point(Config *s, double r, double theta) {
	s->rho = r * cos(theta);
	s->z = r * sin(theta);
}

// category: where the point of view is placed, to cover every branch of the kernel
static Config random_config(int category) {
	Config s;
	double scale = log_uniform(1E-3, 1E3);
	s.a = scale * log_uniform(0.05, 2.0);
	s.collimated = category != 0;
	s.c = s.a * log_uniform(1E-3, 0.999);
	s.H = s.a * log_uniform(0.02, 8.0);
	if (!s.collimated) {
		s.c = 0.0;
		s.H = 0.0;
	}
	double theta = 0.5 * M_PI * pow(g_rand_double(rng), 1.0 + 3.0 * g_rand_double(rng));
	double r = s.a * log_uniform(0.01, 300.0);
	switch (category) {
		case 0: // no collimator, anywhere
		case 1: // collimator, anywhere
			set_point(&s, r, theta);
			break;
		case 2: { // below the aperture plane, just inside or outside the wall
			s.z = s.H * g_rand_double(rng);
			if (s.z <= 0.0)
				s.z = 1E-3 * s.H;
			double wall = s.a - (s.a - s.c) * s.z / s.H;
			s.rho = wall * (1.0 + (g_rand_boolean(rng) ? 1.0 : -1.0) * pow(10.0, -9.0 * g_rand_double(rng)));
			break;
		}
		case 3: { // above the aperture, at the places where the detector and the projection of the aperture cross
			s.z = s.H * (1.0 + log_uniform(1E-3, 50.0));
			double zh = s.z - s.H, R2 = s.c * s.z / zh;
			double boundary[3] = {s.a + R2, fabs(R2 - s.a), fabs(s.a - R2)};
			double D = boundary[g_rand_int_range(rng, 0, 3)] * (1.0 + (g_rand_boolean(rng) ? 1.0 : -1.0) * pow(10.0, -10.0 * g_rand_double(rng)));
			s.rho = D * zh / s.H;
			break;
		}
		case 4: { // above the aperture, close to the axis
			s.z = s.H * (1.0 + log_uniform(1E-3, 50.0));
			s.rho = s.a * log_uniform(1E-6, 0.5);
			break;
		}
		default: { // just above the aperture plane
			s.z = s.H * (1.0 + log_uniform(1E-9, 1E-2));
			s.rho = s.c * log_uniform(0.01, 3.0);
			break;
		}
	}
	return s;
}

static void describe(const Config *s) {
	fprintf(stderr, "  a=%.17g c=%.17g H=%.17g rho=%.17g z=%.17g collimated=%d\n", s->a, s->c, s->H, s->rho, s->z, s->collimated);
}

static double bare_solid_angle(const Config *s) {
	Config b = *s;
	b.collimated = 0;
	return reference_a(&b);
}

/* ------------------------------------------------------------ tests */

// on axis everything is in closed form: the detector, or the aperture, whichever is smaller
static double on_axis(double a, double z) {
	double d = sqrt(z * z + a * a);
	return 2.0 * M_PI * a * a / (d * (d + z));
}

static void test_closed_forms(void) {
	int i;
	for (i = -9 ; i <= 6 ; i++) {
		double a = 0.37, c = 0.11, H = 1.3, z = 0.37 * pow(10.0, i);
		double bare = xmi_solid_angle_exact(a, 0.0, 0.0, 0, z, M_PI / 2.0);
		g_assert_cmpfloat(fabs(bare / on_axis(a, z) - 1.0), <, 1E-13);
		if (z <= H)
			g_assert_cmpfloat(fabs(xmi_solid_angle_exact(a, c, H, 1, z, M_PI / 2.0) / on_axis(a, z) - 1.0), <, 1E-13);
		else
			g_assert_cmpfloat(fabs(xmi_solid_angle_exact(a, c, H, 1, z, M_PI / 2.0) / on_axis(fmin(a, c * z / (z - H)), z) - 1.0), <, 1E-13);
	}
	// the on-axis value is continuous where the collimator ends
	double just_below = xmi_solid_angle_exact(0.4, 0.1, 1.0, 1, 1.0 - 1E-12, M_PI / 2.0);
	double just_above = xmi_solid_angle_exact(0.4, 0.1, 1.0, 1, 1.0 + 1E-12, M_PI / 2.0);
	g_assert_cmpfloat(fabs(just_below / just_above - 1.0), <, 1E-9);
}

static void test_against_reference_a(void) {
	// every category of scenario, with and without a collimator
	const int categories = 6, per_category[6] = {150, 200, 150, 250, 150, 150};
	int category, i;
	for (category = 0 ; category < categories ; category++) {
		double worst = 0.0, worst_abs = 0.0;
		for (i = 0 ; i < per_category[category] ; i++) {
			Config s = random_config(category);
			int failed_before = reference_failed;
			double k = kernel(&s), ref = reference_a(&s);
			if (reference_failed != failed_before)
				continue;
			double err = fabs(k - ref) / (ref > 0.0 ? ref : 1.0);
			// a point exactly on a boundary may be on either side: only a negligible value is accepted
			if (ref > 1E-6 && err > worst)
				worst = err;
			if (fabs(k - ref) > worst_abs)
				worst_abs = fabs(k - ref);
			if (err > 1E-8 && fabs(k - ref) > 1E-12 * bare_solid_angle(&s) + 1E-14) {
				fprintf(stderr, "kernel %.17g reference %.17g\n", k, ref);
				describe(&s);
			}
			g_assert_cmpfloat(fabs(k - ref), <=, 1E-8 * ref + 1E-12 * bare_solid_angle(&s) + 1E-14);
		}
		fprintf(stdout, "category %d: largest difference with reference A: %.3g relative (values above 1e-6 sr), %.3g sr absolute (all values)\n", category, worst, worst_abs);
	}
	// only extremely grazing slivers may defeat the reference
	fprintf(stdout, "reference A did not converge for %d of %d points\n", reference_failed, 1050);
	g_assert_cmpint(reference_failed, <, 25);
}

static void test_against_reference_b(void) {
	// a model check that does not use the projection of the aperture: ray casting. A statistical
	// comparison, with a tolerance of five standard errors of the estimate
	const int categories = 6;
	const unsigned n = 1U << 17;
	int category, i;
	for (category = 0 ; category < categories ; category++) {
		double worst = 0.0;
		for (i = 0 ; i < 15 ; i++) {
			Config s = random_config(category);
			double error, floor_, measure, measure_error;
			double b = reference_b(&s, n, &error, &floor_, &measure, &measure_error), k = kernel(&s);
			double tolerance = 5.0 * error + floor_;
			double bare = bare_solid_angle(&s);
			if (fabs(k - b) / tolerance > worst)
				worst = fabs(k - b) / tolerance;
			if (fabs(k - b) > tolerance) {
				fprintf(stderr, "kernel %.17g ray casting %.17g +/- %.3g\n", k, b, error);
				describe(&s);
			}
			g_assert_cmpfloat(fabs(k - b), <=, tolerance);
			// the sampled solid angle of the whole detector is the bare one
			g_assert_cmpfloat(fabs(measure - bare), <=, 5.0 * measure_error + floor_);
		}
		fprintf(stdout, "category %d: largest difference with ray casting: %.2g of the tolerance (5 standard errors)\n", category, worst);
	}
}

static void test_bounds_and_ordering(void) {
	int i;
	for (i = 0 ; i < 6000 ; i++) {
		Config s = random_config(i % 6);
		double k = kernel(&s);
		g_assert_true(isfinite(k));
		if (k < 0.0) {
			fprintf(stderr, "negative: %.17g\n", k);
			describe(&s);
		}
		g_assert_cmpfloat(k, >=, 0.0);
		g_assert_cmpfloat(k, <, 2.0 * M_PI);
		// the collimator can only take solid angle away
		Config b = s;
		b.collimated = 0;
		double bare = kernel(&b);
		g_assert_cmpfloat(k, <=, bare * (1.0 + 1E-9));
	}
}

static void test_scale_invariance(void) {
	// a solid angle does not depend on the unit of length
	int i;
	for (i = 0 ; i < 3000 ; i++) {
		Config s = random_config(i % 6), t = s;
		double f = log_uniform(1E-6, 1E6);
		t.a *= f;
		t.c *= f;
		t.H *= f;
		t.rho *= f;
		t.z *= f;
		double k = kernel(&s), l = kernel(&t);
		if (fabs(k - l) > 1E-9 * k + 1E-12 * bare_solid_angle(&s) + 1E-14) {
			fprintf(stderr, "scaled %.17g, unscaled %.17g, reference %.17g, factor %g\n", l, k, reference_a(&s), f);
			describe(&s);
		}
		g_assert_cmpfloat(fabs(k - l), <=, 1E-9 * k + 1E-12 * bare_solid_angle(&s) + 1E-14);
	}
}

static void test_far_field(void) {
	// far from the detector it is its projected area over the square of the distance
	int i;
	for (i = 0 ; i < 300 ; i++) {
		Config s = random_config(0);
		double d = s.a * log_uniform(1E3, 1E6), theta = 0.5 * M_PI * g_rand_double(rng);
		set_point(&s, d, theta);
		double expected = M_PI * s.a * s.a * s.z / (d * d * d);
		g_assert_cmpfloat(fabs(kernel(&s) / expected - 1.0), <, 2E-6);
	}
}

static void test_monotonic(void) {
	int i;
	for (i = 0 ; i < 200 ; i++) {
		Config s = random_config(0);
		double theta = 0.05 + 1.5 * g_rand_double(rng), previous = 2.0 * M_PI;
		int k;
		// further away along a ray from the centre of the detector: smaller
		for (k = 0 ; k < 40 ; k++) {
			set_point(&s, s.a * (0.01 + 0.4 * k * k / 40.0), theta);
			double v = kernel(&s);
			g_assert_cmpfloat(v, <=, previous * (1.0 + 1E-12));
			previous = v;
		}
	}
}

// the value cannot jump where the formulas of the kernel change (it does, by design, at the wall of the collimator)
static void test_continuity(void) {
	int i;
	for (i = 0 ; i < 2000 ; i++) {
		Config s = random_config(3);
		double zh = s.z - s.H, R2 = s.c * s.z / zh, D = s.rho * s.H / zh;
		double bounds[3] = {s.a + R2, fabs(R2 - s.a), fabs(s.a - R2)};
		int b;
		for (b = 0 ; b < 3 ; b++) {
			Config lo = s, hi = s;
			lo.rho = bounds[b] * (1.0 - 1E-10) * zh / s.H;
			hi.rho = bounds[b] * (1.0 + 1E-10) * zh / s.H;
			double klo = kernel(&lo), khi = kernel(&hi), full = bare_solid_angle(&lo);
			if (fabs(klo - khi) > 2E-6 * full) {
				fprintf(stderr, "boundary %d: below %.17g (reference A %.17g), above %.17g (reference A %.17g), detector %.17g\n", b, klo, reference_a(&lo), khi, reference_a(&hi), full);
				describe(&lo);
				describe(&hi);
			}
			g_assert_cmpfloat(fabs(klo - khi), <=, 2E-6 * full);
		}
		(void) D;
	}
	// where the collimator ends, for points that look through the aperture
	for (i = 0 ; i < 500 ; i++) {
		Config s = random_config(1), below = s, above = s;
		below.z = s.H * (1.0 - 1E-12);
		above.z = s.H * (1.0 + 1E-12);
		below.rho = above.rho = s.c * 0.9 * g_rand_double(rng);
		g_assert_cmpfloat(fabs(kernel(&below) - kernel(&above)), <=, 1E-6 * bare_solid_angle(&above));
	}
}

static void test_blocked(void) {
	int i;
	for (i = 0 ; i < 500 ; i++) {
		Config s = random_config(2);
		double wall = s.a - (s.a - s.c) * s.z / s.H;
		s.rho = wall * 1.0001;
		g_assert_cmpfloat(kernel(&s), ==, 0.0);
		s.rho = wall * 0.9999;
		Config b = s;
		b.collimated = 0;
		g_assert_cmpfloat(fabs(kernel(&s) / kernel(&b) - 1.0), <, 1E-12);
	}
	// above the aperture, too far to the side to look through it
	for (i = 0 ; i < 500 ; i++) {
		Config s = random_config(3);
		double zh = s.z - s.H, R2 = s.c * s.z / zh;
		s.rho = 1.001 * (s.a + R2) * zh / s.H;
		g_assert_cmpfloat(kernel(&s), ==, 0.0);
	}
}

/* ------------------------------------------------------------ the grid */

typedef struct {
	double area, diameter, height;
	const char *name;
} GridCase;

static xmi_solid_angle* fill_grid(const GridCase *gc, int threads, double *seconds) {
	xmi_input *input = xmi_input_init_empty();
	int Z[] = {26};
	double weight[] = {1.0};
	input->composition->n_layers = 1;
	input->composition->layers = xmi_layer_new(1, Z, weight, 7.874, 0.01);
	input->composition->reference_layer = 1;
	input->geometry->area_detector = gc->area;
	input->geometry->collimator_height = gc->height;
	input->geometry->collimator_diameter = gc->diameter;
	xmi_inputFPtr inputFPtr;
	xmi_input_C2F(input, &inputFPtr);
	g_assert(xmi_init_input(&inputFPtr) == 1);

	xmi_main_options *options = xmi_main_options_new();
	options->omp_num_threads = threads;
	xmi_solid_angle *solid_angle = NULL;
	gint64 start = g_get_monotonic_time();
	xmi_solid_angle_calculation(inputFPtr, &solid_angle, options);
	*seconds = (g_get_monotonic_time() - start) / 1E6;
	g_assert_nonnull(solid_angle);
	xmi_input_free(input);
	xmi_main_options_free(options);
	return solid_angle;
}

static void test_grids(void) {
	const GridCase cases[] = {
		{0.5, 0.0, 0.0, "bare detector"},
		{0.5, 0.2, 1.0, "collimated"},
		{0.5, 0.2, 0.01, "very short collimator"},
		{0.5, 0.2, 40.0, "very long collimator"},
		{0.5, 0.7, 1.0, "aperture almost as wide as the detector"},
		{0.5, 0.001, 1.0, "very narrow aperture"},
		{0.01, 0.05, 2.0, "tiny detector"},
		{50.0, 4.0, 3.0, "large detector"},
	};
	guint c;
	for (c = 0 ; c < G_N_ELEMENTS(cases) ; c++) {
		const GridCase *gc = &cases[c];
		double a = sqrt(gc->area / M_PI), cc = gc->diameter / 2.0;
		int collimated = gc->diameter > 0.0 && gc->height > 0.0;
		double seconds1 = 0.0, secondsN = 0.0;
		xmi_solid_angle *one = fill_grid(gc, 1, &seconds1);
		int both = c < 3;
		xmi_solid_angle *many = both ? fill_grid(gc, 4, &secondsN) : NULL;

		long int nr = one->grid_dims_r_n, nt = one->grid_dims_theta_n, ir, it;
		g_assert_cmpint(nr, ==, 1024);
		g_assert_cmpint(nt, ==, 1024);

		// the grid does not depend on the number of threads, down to the last bit
		if (both) {
			g_assert_cmpint(many->grid_dims_r_n, ==, nr);
			g_assert_cmpint(memcmp(one->solid_angles, many->solid_angles, sizeof(double) * nr * nt), ==, 0);
			g_assert_cmpint(memcmp(one->grid_dims_r_vals, many->grid_dims_r_vals, sizeof(double) * nr), ==, 0);
		}

		// the axes are increasing, and end on the axis of the detector
		for (ir = 1 ; ir < nr ; ir++)
			g_assert_cmpfloat(one->grid_dims_r_vals[ir], >, one->grid_dims_r_vals[ir - 1]);
		for (it = 1 ; it < nt ; it++)
			g_assert_cmpfloat(one->grid_dims_theta_vals[it], >, one->grid_dims_theta_vals[it - 1]);
		g_assert_cmpfloat(fabs(one->grid_dims_theta_vals[nt - 1] - M_PI / 2.0), <, 1E-15);

		// all nodes: finite, in range; a node of a bare detector decreases with the distance
		for (it = 0 ; it < nt ; it++) {
			for (ir = 0 ; ir < nr ; ir++) {
				double v = one->solid_angles[it * nr + ir];
				g_assert_true(isfinite(v));
				g_assert_cmpfloat(v, >=, 0.0);
				g_assert_cmpfloat(v, <, 2.0 * M_PI);
				if (!collimated && ir > 0)
					g_assert_cmpfloat(v, <=, one->solid_angles[it * nr + ir - 1] * (1.0 + 1E-12));
			}
		}

		// a sample of nodes against reference A
		GRand *grng = g_rand_new_with_seed(7 + c);
		int k;
		double worst = 0.0;
		for (k = 0 ; k < 150 ; k++) {
			ir = g_rand_int_range(grng, 0, nr);
			it = g_rand_int_range(grng, 0, nt);
			double r = one->grid_dims_r_vals[ir], theta = one->grid_dims_theta_vals[it];
			Config s = {a, cc, gc->height, r * cos(theta), r * sin(theta), collimated};
			int failed_before = reference_failed;
			double ref = reference_a(&s), v = one->solid_angles[it * nr + ir], bare = bare_solid_angle(&s);
			if (reference_failed != failed_before)
				continue;
			double err = fabs(v - ref) / (ref > 0.0 ? ref : bare);
			if (ref > 1E-6 * bare && err > worst)
				worst = err;
			g_assert_cmpfloat(fabs(v - ref), <=, 1E-8 * ref + 1E-12 * bare + 1E-14);
		}
		g_rand_free(grng);

		fprintf(stdout, "grid %-40s 1 thread %.3f s, 4 threads %.3f s (0 = not run), %.0f ns per node, largest difference with reference A %.3g\n", gc->name, seconds1, secondsN, 1E9 * seconds1 / (nr * nt), worst);
		// a generous budget: a debug build on a slow machine is not an excuse for a Monte Carlo-like run time
		g_assert_cmpfloat(seconds1, <, 60.0);

		xmi_free_solid_angle(one);
		if (many)
			xmi_free_solid_angle(many);
	}
}

static void test_speed(void) {
	// a call costs micro seconds, also close to the edges of the regions
	Config s = {0.4, 0.1, 1.0, 0.3, 0.7, 1};
	gint64 start = g_get_monotonic_time();
	double sum = 0.0;
	int i;
	for (i = 0 ; i < 200000 ; i++) {
		s.rho = 0.3 + 1E-6 * (i % 1000);
		s.z = 0.7 + 3.0 * (i % 7) * 0.1;
		sum += kernel(&s);
	}
	double per_call = (g_get_monotonic_time() - start) * 1E-6 / 200000;
	fprintf(stdout, "kernel: %.2f microseconds per call (checksum %g)\n", per_call * 1E6, sum);
	g_assert_cmpfloat(per_call, <, 200E-6);
}

int main(int argc, char *argv[]) {
	g_test_init(&argc, &argv, NULL);
	// fixed, so that a failure can be reproduced; another seed for a wider search
	rng = g_rand_new_with_seed(g_getenv("XMIMSIM_TEST_SEED") ? atoi(g_getenv("XMIMSIM_TEST_SEED")) : 20261231);
	gl_init();

	g_test_add_func("/solid-angle/closed-forms", test_closed_forms);
	g_test_add_func("/solid-angle/reference-a", test_against_reference_a);
	g_test_add_func("/solid-angle/reference-b-ray-casting", test_against_reference_b);
	g_test_add_func("/solid-angle/bounds-and-ordering", test_bounds_and_ordering);
	g_test_add_func("/solid-angle/scale-invariance", test_scale_invariance);
	g_test_add_func("/solid-angle/far-field", test_far_field);
	g_test_add_func("/solid-angle/monotonic", test_monotonic);
	g_test_add_func("/solid-angle/continuity", test_continuity);
	g_test_add_func("/solid-angle/blocked", test_blocked);
	g_test_add_func("/solid-angle/grids", test_grids);
	g_test_add_func("/solid-angle/speed", test_speed);

	return g_test_run();
}
