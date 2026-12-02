#----------------------------------------------------------------------------bh-
# This RPM .spec file is part of the OpenHPC project.
#
# It may have been modified from the default version supplied by the underlying
# release package (if available) in order to apply patches, perform customized
# build/install configurations, and supply additional files to support
# desired integration conventions.
#
#----------------------------------------------------------------------------eh-

%include %{_sourcedir}/OHPC_macros

%define pname ipxe

# OpenHPC-provided iPXE boot images for Warewulf, built from upstream source.
# It exists for distributions whose ipxe-bootimgs does not carry the binaries
# warewulf.conf names (openEuler 24.03-SP4 x86_64 ships no
# ipxe-snponly-x86_64.efi, and openEuler ships no arm64 images on x86_64).
# Enterprise Linux ships ipxe-bootimgs-x86 and ipxe-bootimgs-aarch64, so this
# package is built and shipped only for openEuler.
#
# Each architecture builds its own images natively, into a noarch subpackage
# named for that architecture. The published repository holds both, so a head
# of either architecture can install both and boot x86_64 and aarch64 nodes.
# The files keep the distribution's names, so warewulf.conf needs no change.

Summary:   iPXE network boot images for Warewulf
Name:      %{pname}%{PROJ_DELIM}
Version:   2.0.0
Release:   1%{?dist}
License:   GPL-2.0-only
Group:     %{PROJ_NAME}/provisioning
URL:       https://ipxe.org
Source0:   https://github.com/ipxe/ipxe/archive/refs/tags/v%{version}.tar.gz#/%{pname}-%{version}.tar.gz

BuildRequires: gcc
BuildRequires: binutils
BuildRequires: make
BuildRequires: perl
BuildRequires: xz-devel

ExclusiveArch: x86_64 aarch64

%define install_path %{OHPC_ADMIN}/%{pname}

%description
iPXE network boot images, built from upstream source and installed under
%{install_path} for Warewulf.

%ifarch x86_64
%package x86_64
Summary:   iPXE network boot images for x86_64 (BIOS and UEFI)
BuildArch: noarch

%description x86_64
iPXE network boot images for x86_64 nodes (BIOS undionly.kpxe, UEFI snponly
and full ipxe), installed under %{install_path} for Warewulf.
%endif

%ifarch aarch64
%package aarch64
Summary:   iPXE network boot images for aarch64 (UEFI)
BuildArch: noarch

%description aarch64
iPXE network boot images for aarch64 nodes (UEFI snponly and full ipxe),
installed under %{install_path}/arm64-efi for Warewulf.
%endif

%prep
%setup -q -n %{pname}-%{version}

# Build options as warewulf's scripts/build-ipxe.sh sets them: gzip and zlib
# images for Warewulf's imgextract, and a serial console on x86.
cat > src/config/local/general.h << EOF
#define IMAGE_GZIP
#define IMAGE_ZLIB
EOF
cat > src/config/local/console.h << EOF
#if defined ( __i386__ ) || defined ( __x86_64__ )
#define CONSOLE_SERIAL
#endif
EOF

%build
%ifarch x86_64
%global ipxe_targets bin-x86_64-pcbios/undionly.kpxe bin-x86_64-efi/snponly.efi bin-x86_64-efi/ipxe.efi
%endif
%ifarch aarch64
%global ipxe_targets bin-arm64-efi/snponly.efi bin-arm64-efi/ipxe.efi
%endif
make -C src %{?_smp_mflags} V=1 %{ipxe_targets}

%install
%{__mkdir_p} %{buildroot}%{install_path}
%ifarch x86_64
install -m 0644 src/bin-x86_64-pcbios/undionly.kpxe %{buildroot}%{install_path}/undionly.kpxe
install -m 0644 src/bin-x86_64-efi/snponly.efi %{buildroot}%{install_path}/ipxe-snponly-x86_64.efi
install -m 0644 src/bin-x86_64-efi/ipxe.efi %{buildroot}%{install_path}/ipxe-x86_64.efi
%endif
%ifarch aarch64
%{__mkdir_p} %{buildroot}%{install_path}/arm64-efi
install -m 0644 src/bin-arm64-efi/snponly.efi %{buildroot}%{install_path}/arm64-efi/snponly.efi
install -m 0644 src/bin-arm64-efi/ipxe.efi %{buildroot}%{install_path}/arm64-efi/ipxe.efi
%endif

%ifarch x86_64
%files x86_64
%license COPYING COPYING.GPLv2 COPYING.UBDL
%dir %{install_path}
%{install_path}/undionly.kpxe
%{install_path}/ipxe-snponly-x86_64.efi
%{install_path}/ipxe-x86_64.efi
%endif

%ifarch aarch64
%files aarch64
%license COPYING COPYING.GPLv2 COPYING.UBDL
%dir %{install_path}
%dir %{install_path}/arm64-efi
%{install_path}/arm64-efi/snponly.efi
%{install_path}/arm64-efi/ipxe.efi
%endif
