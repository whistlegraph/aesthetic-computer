# nccd.spec — NCCd for Linux, packed from a build that package.sh has staged.
#   rpmbuild -bb nccd.spec --define "rpm_version X.Y.Z" --define "stage /path"
%global debug_package %{nil}

Name:           nccd
Version:        %{rpm_version}
Release:        1%{?dist}
Summary:        The NELA Computer Club's circles, chat and wiki in one window
License:        AGPL-3.0-only
URL:            https://aesthetic.nela.computer/nccd/
Requires:       gtk4
Requires:       libadwaita
Requires:       webkitgtk6.0
Recommends:     polkit

%description
NCCd shows the NELA Computer Club's Signal chats and circles, the club wiki
and the club's code in one window. It is a Signal linked device, as Signal
Desktop is, on Signal's own library (libsignal). The d is for donut.

%install
install -Dm755 %{stage}/nccd %{buildroot}%{_bindir}/nccd
install -Dm644 %{stage}/computer.aesthetic.nccd.desktop %{buildroot}%{_datadir}/applications/computer.aesthetic.nccd.desktop
install -Dm644 %{stage}/computer.aesthetic.nccd.png %{buildroot}%{_datadir}/icons/hicolor/256x256/apps/computer.aesthetic.nccd.png
install -Dm644 %{stage}/computer.aesthetic.nccd.metainfo.xml %{buildroot}%{_metainfodir}/computer.aesthetic.nccd.metainfo.xml

%files
%{_bindir}/nccd
%{_datadir}/applications/computer.aesthetic.nccd.desktop
%{_datadir}/icons/hicolor/256x256/apps/computer.aesthetic.nccd.png
%{_metainfodir}/computer.aesthetic.nccd.metainfo.xml
