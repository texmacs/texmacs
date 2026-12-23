# Linux environment for tests/keyboard: builds TeXmacs (Qt 6) and runs the
# shortcut tests in a headless Wayland session (sway) or a virtual X server
# (Xvfb), optionally with an input method (IBus or Fcitx 5).  See
# tests/keyboard/linux/run.sh.  The base image gives the version of Qt:
# ubuntu:noble (default) has Qt 6.4, debian:trixie has Qt 6.8.

ARG BASE=ubuntu:noble
FROM ${BASE}

# TeXmacs build dependencies (those of the Dockerfile at the top of src/,
# with package names which exist in Ubuntu 24.04 and Debian 13)
RUN apt-get update && \
	DEBIAN_FRONTEND=noninteractive apt-get install -y \
	build-essential \
	ccache \
	autoconf \
	automake \
	autopoint \
	libtool \
	pkg-config \
	git \
	rsync \
	gettext \
	texinfo \
	libx11-dev \
	libxpm-dev \
	libxext-dev \
	libpng-dev \
	libfreetype-dev \
	libgmp-dev \
	libgnutls28-dev \
	libxcb1-dev \
	libxml2-dev \
	libxkbcommon-dev \
	libfontconfig-dev \
	ghostscript \
	zlib1g-dev \
	qt6-base-dev \
	qt6-base-dev-tools \
	qt6-tools-dev \
	qt6-tools-dev-tools \
	qt6-svg-dev \
	&& apt-get clean && rm -rf /var/lib/apt/lists/*

# Test sessions: Wayland (sway, headless) and X11 (Xvfb), the Wayland
# virtual keyboard injector, the X11 injector (XTest) and fonts for the Qt
# widgets
RUN apt-get update && \
	DEBIAN_FRONTEND=noninteractive apt-get install -y \
	qt6-wayland \
	libwayland-dev \
	wayland-protocols \
	sway \
	xvfb \
	x11-xkb-utils \
	x11-utils \
	libxtst6 \
	xkb-data \
	python3 \
	fonts-dejavu-core \
	curl \
	ca-certificates \
	&& apt-get clean && rm -rf /var/lib/apt/lists/*

# Input methods (TMKBD_IM=ibus, fcitx5 or fcitx5-wayland) and their session
# bus
RUN apt-get update && \
	DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
	dbus \
	dbus-x11 \
	ibus \
	fcitx5 \
	fcitx5-frontend-qt6 \
	&& apt-get clean && rm -rf /var/lib/apt/lists/*

ENV QMAKE=/usr/lib/qt6/bin/qmake6
