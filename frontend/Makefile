# Ports come from the root Makefile
BACKEND_PORT ?= 5001
FRONTEND_PORT ?= 1234

all: build serve

build:
	npm install
	npx spago bundle

watch:
	find src -name "*.purs" -o -name "*.js" | entr -r npx spago bundle

# Parcel reads its /api proxy from .proxyrc.json, which is written here so it follows BACKEND_PORT
serve:
	printf '{"/api": {"target": "http://localhost:%s"}}\n' $(BACKEND_PORT) > .proxyrc.json
	npx parcel serve assets/index.html --port $(FRONTEND_PORT)

test: lint
	npx spago test

# ESLint and the type check of the hand-written JavaScript
lint:
	npm run lint

# purs-tidy from package.json, the version CI checks with
format:
	npx purs-tidy format-in-place "src/**/*.purs" "test/**/*.purs"

clean:
	rm -rf .cache .spago node_modules output dist .parcel-cache

# Serve the dev server over HTTPS on your tailnet, e.g. to try it on a
# phone (browsers only give the location to https pages). Only devices on
# the tailnet can reach it. Uses sudo unless you have run
# `sudo tailscale set --operator=$USER` once.
SHARE_PORT ?= 8443

share:
	tailscale serve --bg --https=$(SHARE_PORT) http://localhost:$(FRONTEND_PORT) \
	  || sudo tailscale serve --bg --https=$(SHARE_PORT) http://localhost:$(FRONTEND_PORT)
	@tailscale serve status

unshare:
	tailscale serve --https=$(SHARE_PORT) off \
	  || sudo tailscale serve --https=$(SHARE_PORT) off

.PHONY: all build watch serve test lint format clean share unshare dist fit screenshots icons og

# Production build into dist/, as the Dockerfile does
dist:
	npx spago bundle
	npx parcel build assets/index.html --dist-dir dist --public-url / --no-source-maps
	@# Link previews need a fixed URL, which Parcel's hashed names aren't
	cp assets/og.png dist/og.png

# Whether each screen fits on a phone (test/fit), against a fresh dist/.
# Needs the browser once: npx playwright install chromium
fit: dist
	npx playwright test

# The README's screenshots, docs/screenshots.jpg, from the current UI
screenshots: dist
	README_SHOTS=1 npx playwright test readme

# The app's PNG icons, from the SVGs beside them. Needs rsvg-convert (librsvg).
ICONS = assets/icons

icons:
	rsvg-convert -w 192 $(ICONS)/icon.svg -o $(ICONS)/icon-192.png
	rsvg-convert -w 512 $(ICONS)/icon.svg -o $(ICONS)/icon-512.png
	rsvg-convert -w 512 $(ICONS)/icon-maskable.svg -o $(ICONS)/icon-maskable-512.png
	rsvg-convert -w 180 $(ICONS)/icon-maskable.svg -o $(ICONS)/apple-touch-icon.png

# The link preview image, assets/og.png, from og.svg. Needs rsvg-convert and
# the app's two fonts as TTFs (fontsource ships WOFF), found through FONTCONFIG_FILE.
og:
	rsvg-convert -w 1200 assets/og.svg -o assets/og.png
