#!/bin/bash
# Integration test for OpenHPC recipe on EL-based distros.
#
# Runs the full recipe inside a VM (or container with KVM access),
# provisioning QEMU-based compute nodes via PXE and verifying they boot.
#
# Requirements:
#   - /dev/kvm access (nested virt or bare-metal)
#   - ~8 GB RAM, 4+ CPUs recommended
#
# Usage:
#   sudo bash tests/ci/integration-test.sh [-k] [-p warewulf|openchami] \
#       [-t "test ..."]
#
# -t (or INTEGRATION_TESTS in the environment) lists optional tests to run in
# addition to the default set, named after the --enable options of
# tests/configure. In CI the list comes from an [INTEGRATION:test,...] marker
# in the PR description (see .github/actions/check-integration-tests).

# shellcheck disable=SC2034,SC2154

set -ex

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SHUTDOWN_VMS="${SHUTDOWN_VMS:-1}"
PROVISIONER="${PROVISIONER:-warewulf}"
INTEGRATION_TESTS="${INTEGRATION_TESTS:-}"

while getopts "kp:t:" opt; do
	case "${opt}" in
	k) SHUTDOWN_VMS=0 ;;
	p) PROVISIONER="${OPTARG}" ;;
	t) INTEGRATION_TESTS="${OPTARG}" ;;
	*)
		echo "Usage: $0 [-k] [-p warewulf|openchami] [-t \"test ...\"]" >&2
		exit 1
		;;
	esac
done

if [[ "${PROVISIONER}" != "warewulf" && "${PROVISIONER}" != "openchami" ]]; then
	echo "ERROR: invalid provisioner '${PROVISIONER}'" >&2
	echo "Must be 'warewulf' or 'openchami'" >&2
	exit 1
fi

echo "Provisioner: ${PROVISIONER}"

# ---------------------------------------------------------------------------
# Optional tests
#
# Every name must be an --enable option of tests/configure. The tables below
# restrict a test to the provisioners that support it (unlisted tests are
# supported everywhere) and name the input.local flag that enables the
# corresponding feature in the recipe, if there is one. Unsupported tests are
# skipped rather than failing, so that one list serves every matrix job.
# ---------------------------------------------------------------------------
declare -A TEST_PROVISIONERS=(
	[eessi]="warewulf"
)
declare -A TEST_RECIPE_FLAGS=(
	[eessi]="enable_eessi"
)
KNOWN_TESTS="$(sed -n 's/^AC_ARG_ENABLE(\[\([a-z0-9_-]*\)\].*/\1/p' \
	"${SCRIPT_DIR}/../configure.ac")"
ENABLE_TESTS=()
RECIPE_FLAGS=()
read -ra REQUESTED_TESTS <<<"${INTEGRATION_TESTS}"
for test in "${REQUESTED_TESTS[@]}"; do
	if ! grep -qx "${test}" <<<"${KNOWN_TESTS}"; then
		echo "ERROR: unknown test '${test}', see --enable options of tests/configure" >&2
		exit 1
	fi
	if [[ -n "${TEST_PROVISIONERS[${test}]:-}" &&
		" ${TEST_PROVISIONERS[${test}]} " != *" ${PROVISIONER} "* ]]; then
		echo "Skipping test '${test}': not supported with ${PROVISIONER}"
		continue
	fi
	ENABLE_TESTS+=("--enable-${test}")
	if [[ -n "${TEST_RECIPE_FLAGS[${test}]:-}" ]]; then
		RECIPE_FLAGS+=("${TEST_RECIPE_FLAGS[${test}]}=1")
	fi
done
echo "Optional tests: ${ENABLE_TESTS[*]:-none}"

# ---------------------------------------------------------------------------
# System info
# ---------------------------------------------------------------------------
ls -la /dev/kvm 2>/dev/null || echo "WARNING: /dev/kvm not found"
lscpu

# ---------------------------------------------------------------------------
# Speed up dnf and reduce log noise
# ---------------------------------------------------------------------------
echo "max_parallel_downloads=10" >>/etc/dnf/dnf.conf
echo "debuglevel=1" >>/etc/dnf/dnf.conf

# ---------------------------------------------------------------------------
# Enable EPEL (not enabled by default on AlmaLinux Lima images)
# ---------------------------------------------------------------------------
dnf -y install epel-release createrepo_c libselinux-utils 'dnf-command(config-manager)'
dnf config-manager --set-enabled epel
dnf config-manager --set-enabled crb

# ---------------------------------------------------------------------------
# Add local RPM repository (if /tmp/RPMS exists)
# ---------------------------------------------------------------------------
LOCAL_RPMS_HTTP_PORT=8095
LOCAL_RPMS_HTTP_PID=""
if [ -d /tmp/RPMS ]; then
	createrepo_c /tmp/RPMS
	cat >/etc/yum.repos.d/local-rpms.repo <<-'EOF'
		[local-rpms]
		name=Local RPMs
		baseurl=file:///tmp/RPMS
		enabled=1
		gpgcheck=0
		priority=1
	EOF

	# The compute node image build cannot read /tmp/RPMS. "wwctl image
	# exec" runs in the warewulf chroot, and the openchami image-build
	# runs in a podman container. The warewulf chroot and the podman
	# container use the network of the host, so serve the repo over
	# HTTP on localhost.
	python3 -m http.server "${LOCAL_RPMS_HTTP_PORT}" --directory /tmp/RPMS \
		&>/var/log/local-rpms-http.log &
	LOCAL_RPMS_HTTP_PID=$!
fi

# ---------------------------------------------------------------------------
# Prepare CI environment (installs OpenHPC repos, base packages)
# ---------------------------------------------------------------------------
bash "${SCRIPT_DIR}/prepare-ci-environment.sh"

# ---------------------------------------------------------------------------
# Install docs-ohpc (provides recipe.sh + input.local template)
# ---------------------------------------------------------------------------
dnf -y install docs-ohpc

# ---------------------------------------------------------------------------
# Install VM and networking dependencies
#
# systemd-udev owns /etc/sysctl.d, which the recipe writes to, and runs
# systemd-sysctl. Every installed head node has it (kernel-core and dracut
# require it); the head container does not, and the packages the recipe
# installs no longer pull it in.
# ---------------------------------------------------------------------------
dnf -y install qemu-kvm ipxe-roms-qemu iproute initscripts-service fuse-overlayfs nftables systemd-udev

# ---------------------------------------------------------------------------
# Compute node definitions
# ---------------------------------------------------------------------------
num_computes=2
num_cpus=6

c_name[0]=c1
c_name[1]=c2

c_ip[0]=192.168.100.100
c_ip[1]=192.168.100.101

c_mac[0]=52:54:00:00:01:00
c_mac[1]=52:54:00:00:01:01

c_bmc[0]=10.16.1.1
c_bmc[1]=10.16.1.2

# ---------------------------------------------------------------------------
# Network setup: bridge + TAP interfaces
# ---------------------------------------------------------------------------
ip link add br0 type bridge
ip addr add 192.168.100.1/24 dev br0
ip link set br0 up

for ((i = 0; i < num_computes; i++)); do
	ip tuntap add "tap${i}" mode tap
	ip link set "tap${i}" up
	ip link set "tap${i}" master br0
	echo "${c_ip[${i}]} ${c_name[${i}]}" >>/etc/hosts
done

echo "192.168.100.1 sms" >>/etc/hosts
hostnamectl hostname sms

# Route the compute nodes to the Internet through the SMS. The recipe sets
# the SMS as gateway and 1.1.1.1 as DNS on the nodes; this is needed for
# anything that fetches from outside, such as CernVM-FS for EESSI. The
# masquerade is local to this network namespace, the host NATs it again.
# Only traffic leaving through the uplink is masqueraded: requests to the
# OpenCHAMI services, which haproxy forwards to nested containers on
# 10.89.0.0/24, must keep the node's address, because the cloud-init
# server identifies a node by the source address of its request.
uplink="$(ip route show default | awk '/^default/ { print $5; exit }')"
sysctl -w net.ipv4.ip_forward=1
nft add table ip nat
nft add chain ip nat postrouting '{ type nat hook postrouting priority srcnat; }'
nft add rule ip nat postrouting ip saddr 192.168.100.0/24 \
	oifname "${uplink}" masquerade

# ---------------------------------------------------------------------------
# Generate input.local
# ---------------------------------------------------------------------------
# Detect base OS version from PLATFORM_ID
# shellcheck disable=SC1091
source /etc/os-release
case "${PLATFORM_ID}" in
"platform:el10") RECIPE_DIR="/opt/ohpc/pub/doc/recipes/almalinux10" ;;
"platform:el9") RECIPE_DIR="/opt/ohpc/pub/doc/recipes/almalinux9" ;;
*)
	echo "ERROR: unsupported PLATFORM_ID=${PLATFORM_ID}" >&2
	exit 1
	;;
esac
ARCH="$(uname -m)"
RECIPE="${RECIPE_DIR}/${ARCH}/${PROVISIONER}/slurm/recipe.sh"
INPUT_LOCAL="${RECIPE_DIR}/input.local"

cat >"${INPUT_LOCAL}" <<'INPUTEOF'
# -*-sh-*-
# Auto-generated input.local for integration testing

sms_name="${sms_name:-sms}"
sms_ip="${sms_ip:-192.168.100.1}"
sms_eth_internal="${sms_eth_internal:-br0}"

internal_netmask="${internal_netmask:-255.255.255.0}"
internal_prefix_length="${internal_prefix_length:-24}"
internal_network="${internal_network:-192.168.100.0}"

ipv4_gateway="${ipv4_gateway:-192.168.100.1}"
ntp_server="${ntp_server:-0.centos.pool.ntp.org}"

dns_servers="${dns_servers:-1.1.1.1}"
dns_domain="${dns_domain:-local}"

has_ipmi="${has_ipmi:-1}"
bmc_username="${bmc_username:-admin}"
bmc_password="${bmc_password:-password}"

eth_provision="${eth_provision:-eth0}"

enable_ib="${enable_ib:-0}"
enable_opa="${enable_opa:-0}"
enable_opafm="${enable_opafm:-0}"
enable_ipoib="${enable_ipoib:-0}"
enable_clustershell="${enable_clustershell:-0}"
enable_ipmisol="${enable_ipmisol:-0}"
enable_opensm="${enable_opensm:-0}"
enable_genders="${enable_genders:-0}"
enable_magpie="${enable_magpie:-0}"
enable_kargs="${enable_kargs:-0}"
enable_lustre_client="${enable_lustre_client:-0}"
enable_pmix="${enable_pmix:-0}"
enable_nhc="${enable_nhc:-0}"
enable_todisk="${enable_todisk:-0}"
enable_dracut="${enable_dracut:-0}"
enable_default_mpi="${enable_default_mpi:-1}"
enable_mpich_ucx="${enable_mpich_ucx:-1}"
enable_intel_packages="${enable_intel_packages:-0}"
update_slurm_nodeconfig="${update_slurm_nodeconfig:-1}"

num_computes="${num_computes:-2}"
compute_regex="${compute_regex:-c*}"
compute_prefix="${compute_prefix:-c}"

c_name[0]=${c_name[0]:-c1}
c_name[1]=${c_name[1]:-c2}

c_ip[0]=${c_ip[0]:-192.168.100.100}
c_ip[1]=${c_ip[1]:-192.168.100.101}

c_mac[0]=${c_mac[0]:-52:54:00:00:01:00}
c_mac[1]=${c_mac[1]:-52:54:00:00:01:01}

c_bmc[0]=${c_bmc[0]:-10.16.1.1}
c_bmc[1]=${c_bmc[1]:-10.16.1.2}

num_cpus="${num_cpus:-6}"

slurm_node_config="${slurm_node_config:-NodeName=c[1-2] Sockets=1 CoresPerSocket=${num_cpus} ThreadsPerCore=1 State=UNKNOWN}"

kargs="${kargs:-acpi_pad.disable=1}"

ipoib_netmask="${ipoib_netmask:-255.255.0.0}"
sms_ipoib="${sms_ipoib:-192.168.0.1}"
c_ipoib[0]=${c_ipoib[0]:-192.168.1.1}
c_ipoib[1]=${c_ipoib[1]:-192.168.1.2}
INPUTEOF

# Enable the recipe features needed by the optional tests
for flag in "${RECIPE_FLAGS[@]}"; do
	echo "${flag}" >>"${INPUT_LOCAL}"
done

# ---------------------------------------------------------------------------
# Install fake ipmitool
#
# The recipe calls ipmitool to power-reset compute nodes. We intercept
# "chassis power reset" and launch a QEMU VM on the corresponding TAP
# interface instead.
# ---------------------------------------------------------------------------
cat >/usr/local/bin/ipmitool <<'IPMIEOF'
#!/bin/bash
# Fake ipmitool: intercepts "chassis power reset" to launch QEMU VMs.

# BMC address -> compute index mapping
declare -A BMC_TO_IDX=(
	[10.16.1.1]=0
	[10.16.1.2]=1
)

# MAC addresses per compute index
declare -a MACS=(
	"52:54:00:00:01:00"
	"52:54:00:00:01:01"
)

# Compute node names (for log prefixing)
declare -a NAMES=(
	"c1"
	"c2"
)

# Parse the BMC host from arguments (-H <host>)
bmc_host=""
args=("$@")
for ((j = 0; j < ${#args[@]}; j++)); do
	if [[ "${args[$j]}" == "-H" ]]; then
		bmc_host="${args[$((j + 1))]}"
		break
	fi
done

# Check if this is a "chassis power reset" command
is_power_reset=0
for ((j = 0; j < ${#args[@]} - 2; j++)); do
	if [[ "${args[$j]}" == "chassis" && \
		"${args[$((j + 1))]}" == "power" && \
		"${args[$((j + 2))]}" == "reset" ]]; then
		is_power_reset=1
		break
	fi
done

if [[ "${is_power_reset}" -ne 1 ]] || [[ -z "${bmc_host}" ]]; then
	# Not a power reset or no host specified — try real ipmitool if available
	if command -v /usr/sbin/ipmitool > /dev/null 2>&1; then
		exec /usr/sbin/ipmitool "$@"
	fi
	echo "fake ipmitool: ignoring: $*" >&2
	exit 0
fi

idx="${BMC_TO_IDX[${bmc_host}]}"
if [[ -z "${idx}" ]]; then
	echo "fake ipmitool: unknown BMC host ${bmc_host}" >&2
	exit 1
fi

mac="${MACS[${idx}]}"
name="${NAMES[${idx}]}"
tap="tap${idx}"

echo "fake ipmitool: launching QEMU VM ${name} on ${tap} (mac=${mac})"

# Find the iPXE ROM
ROMFILE=""
for candidate in \
	/usr/share/ipxe/qemu/pxe-virtio.rom \
	/usr/share/ipxe/virtio-net.rom \
	/usr/share/qemu/pxe-virtio.rom; do
	if [[ -f "${candidate}" ]]; then
		ROMFILE="${candidate}"
		break
	fi
done

# Architecture-specific QEMU flags
ARCH_FLAGS=()
case "$(uname -m)" in
aarch64)
	ARCH_FLAGS=(
		-M virt,gic-version=max
		-drive "if=pflash,format=raw,readonly=on,file=/usr/share/AAVMF/AAVMF_CODE.fd"
	)
	;;
esac

NETDEV_OPTS="tap,id=net0,ifname=${tap},script=no,downscript=no"
DEVICE_OPTS="virtio-net-pci,netdev=net0,mac=${mac}"
if [[ -n "${ROMFILE}" ]]; then
	DEVICE_OPTS+=",romfile=${ROMFILE}"
fi

/usr/libexec/qemu-kvm \
	"${ARCH_FLAGS[@]}" \
	-pidfile "/tmp/vm-${idx}.pid" \
	-m 5120 -smp "${num_cpus}" \
	-accel kvm -cpu host \
	-boot n \
	-netdev "${NETDEV_OPTS}" \
	-device "${DEVICE_OPTS}" \
	-device virtio-balloon,deflate-on-oom=on,free-page-reporting=on \
	-device virtio-rng-pci,rng=rng0 \
	-object rng-random,id=rng0,filename=/dev/urandom \
	-display none -vga none -machine graphics=off \
	-chardev "stdio,id=char0,mux=on" \
	-serial chardev:char0 \
	-device virtio-serial-pci \
	-device virtconsole,chardev=char0 \
	-mon chardev=char0 \
	< /dev/null 2>&1 |
	sed -u "s/\x1b\[[0-9;]*[a-zA-Z]//g; s/\r//g" |
	awk '{ printf "[%s %s]: %s\n", "'"${name}"'", strftime("%H:%M:%S"), $0; fflush() }' &

echo "fake ipmitool: QEMU VM ${name} launched (pid=$!)"
IPMIEOF

sed -i "s/\${num_cpus}/${num_cpus}/" /usr/local/bin/ipmitool
chmod +x /usr/local/bin/ipmitool

# ---------------------------------------------------------------------------
# Fix /opt permissions (GitHub Actions runner sets 777)
# ---------------------------------------------------------------------------
chmod 755 /opt

# ---------------------------------------------------------------------------
# Give the compute node image build access to the Factory (OBS) repo and
# to the local-rpms repo (see above). Neither is otherwise visible to the
# compute image: both the warewulf chroot and the openchami image-build
# containers install strictly from the released OpenHPC repos baked into
# the recipe.
# ---------------------------------------------------------------------------
FACTORY_REPO_URL=""
FACTORY_REPO_GPG=""
if [ -f /etc/yum.repos.d/obs.repo ]; then
	FACTORY_REPO_URL=$(awk -F= '/^baseurl=/{print $2; exit}' /etc/yum.repos.d/obs.repo)
	FACTORY_REPO_GPG=$(awk -F= '/^gpgkey=/{print $2; exit}' /etc/yum.repos.d/obs.repo)
fi

sed_escape() {
	printf '%s' "$1" | sed -e 's/[&|\]/\\&/g'
}

# Everything known about a failed provisioning attempt, dumped while the head
# node is still up. The node consoles in the job log show what the node saw;
# without this there is nothing at all about what the head node answered, so
# a failure here cannot be told apart from a failure there.
dump_diagnostics() {
	echo "=== journal since boot ==="
	journalctl -b --no-pager || true

	[[ "${PROVISIONER}" == "openchami" ]] || return 0

	echo "=== openchami.target ==="
	systemctl list-dependencies --no-pager openchami.target || true
	systemctl list-units --failed --no-pager || true

	echo "=== containers ==="
	podman ps -a || true

	# The metadata-service resolves a node by the source address of its
	# request, which haproxy passes on in X-Forwarded-For. Ask it the same
	# question each compute node asks, so the instance-id here shows which
	# node the server took the request for. Ask the server directly:
	# haproxy replaces X-Forwarded-For with the address the request came
	# from. The boot-service's answer for each node's MAC is the iPXE
	# script the node got.
	metadata_ip=$(podman inspect --format \
		'{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}' \
		metadata-service 2>/dev/null) || true
	for ((i = 0; i < num_computes; i++)); do
		echo "=== metadata-service meta-data as ${c_name[${i}]} ==="
		curl -sS -m 5 --noproxy '*' \
			-H "X-Forwarded-For: ${c_ip[${i}]}" \
			"http://${metadata_ip}:8080/meta-data" |
			grep '^instance-id:' || true
		echo "=== boot-service bootscript for ${c_name[${i}]} ==="
		curl -sS -m 5 --noproxy '*' \
			"http://127.0.0.1:8081/boot-service/bootscript?mac=${c_mac[${i}]}" ||
			true
	done

	for container in metadata-service boot-service smd haproxy; do
		echo "=== podman logs ${container} ==="
		podman logs --tail 200 "${container}" 2>&1 || true
	done
}

# Extra "repos:" entries for openchami's image-build YAML files. No "gpg:"
# is set for local-rpms: image-build only imports a GPG key when one is
# given and otherwise adds the repo unsigned (see
# OpenCHAMI/image-builder's src/installer.py).
OPENCHAMI_REPO_YAML=""
if [ -n "${FACTORY_REPO_URL}" ]; then
	OPENCHAMI_REPO_YAML+="  - alias: 'OpenHPC-Factory'\n    url: '$(sed_escape "${FACTORY_REPO_URL}")'\n"
	if [ -n "${FACTORY_REPO_GPG}" ]; then
		OPENCHAMI_REPO_YAML+="    gpg: '$(sed_escape "${FACTORY_REPO_GPG}")'\n"
	fi
fi
if [ -d /tmp/RPMS ]; then
	OPENCHAMI_REPO_YAML+="  - alias: 'local-rpms'\n    url: 'http://127.0.0.1:${LOCAL_RPMS_HTTP_PORT}/'\n"
fi

# Extra commands for the warewulf "ohpc_proxy:compute" marker, run on the
# host right after $CHROOT is defined and before any packages are
# installed into it. $CHROOT must stay unexpanded here: it's only defined
# once this text is substituted into the recipe and executed there.
# shellcheck disable=SC2016
WAREWULF_PROXY_REPL='echo "max_parallel_downloads=10" >> $CHROOT/etc/dnf/dnf.conf\necho "debuglevel=1" >> $CHROOT/etc/dnf/dnf.conf'
if [ -n "${FACTORY_REPO_URL}" ]; then
	# shellcheck disable=SC2016
	WAREWULF_PROXY_REPL+='\ncp -v /etc/yum.repos.d/obs.repo $CHROOT/etc/yum.repos.d/'
fi
if [ -d /tmp/RPMS ]; then
	# shellcheck disable=SC2016
	# A copy of /tmp/RPMS in the chroot would be part of the node image.
	# The node unpacks the image into memory, and a node with 5 GB of
	# memory does not boot when the RPMs add several hundred MB.
	WAREWULF_PROXY_REPL+='\nsed -e "s,file:///tmp/RPMS,http://127.0.0.1:'"${LOCAL_RPMS_HTTP_PORT}"'/," /etc/yum.repos.d/local-rpms.repo > $CHROOT/etc/yum.repos.d/local-rpms.repo'
fi

# ---------------------------------------------------------------------------
# Run the recipe
# ---------------------------------------------------------------------------
export PATH=/usr/local/bin:${PATH}
export OHPC_INPUT_LOCAL="${INPUT_LOCAL}"
# shellcheck disable=SC2016
if [[ "${PROVISIONER}" == "warewulf" ]]; then
	sed -i \
		-e 's/\(\["rd.shell"\]\)/\1 + ["console=hvc0", "loglevel=5"]/' \
		-e 's/\(systemctl restart rsyslog\.service\)/\1 || true/' \
		-e "s|#<<< ohpc_proxy:compute >>>#|${WAREWULF_PROXY_REPL}|" \
		"${RECIPE}"
elif [[ "${PROVISIONER}" == "openchami" ]]; then
	mkdir -p /etc/containers
	cat >/etc/containers/containers.conf <<-'CONTEOF'
		[containers]
		pids_limit = 0
		[network]
		default_subnet = "10.99.0.0/16"
	CONTEOF
	# On EL9, the OpenCHAMI recipe installs podman together with
	# iptables-legacy from EPEL. netavark then creates its firewall rules
	# with legacy iptables, which needs the ip_tables kernel module. The
	# kernel of the GitHub runner has no ip_tables module, so the recipe's
	# containers fail to start. EL10 installs iptables-nft instead. echo
	# appends the setting to the [network] table, because [network] is the
	# last table in containers.conf.
	if [[ "${PLATFORM_ID}" == "platform:el9" ]]; then
		echo 'firewall_driver = "nftables"' >>/etc/containers/containers.conf
	fi
	cat >/etc/containers/storage.conf <<-'STOREOF'
		[storage]
		driver = "vfs"
	STOREOF
	# The image-build containers keep their storage in /home/builder, so
	# every file of the compute image inherits its ACL. The runner's /home
	# has a default ACL for the runner user, which is not mapped in the
	# rootless image build, so copying that ACL fails (EINVAL) and
	# dracut-install fails on nearly every file of the initramfs. Remove it.
	dnf -y install acl
	mkdir -p /home/builder
	chmod 777 /home/builder
	setfacl -b -k /home/builder
	rm -rf /opt/ohpc/admin/data/
	sed -i \
		-e 's/console=ttyS0,115200/console=hvc0 loglevel=5/' \
		-e 's/\(systemctl restart rsyslog\.service\)/\1 || true/' \
		-e 's|--network host \\|--network host \\\n        -v /etc/containers/storage.conf:/etc/containers/storage.conf:ro \\\n        -v /home/builder:/home/builder/.local \\|' \
		"${RECIPE}"
	if [ -n "${OPENCHAMI_REPO_YAML}" ]; then
		# compute-base.yaml installs the ohpc-release RPM from the
		# release repo; compute-prod.yaml adds the OpenHPC/
		# OpenHPC-updates repos directly. Insert the Factory and
		# local-rpms repos into both, right before the next YAML key.
		sed -i "/cat > \/opt\/ohpc\/admin\/images\/compute-base.yaml/,/^EOF$/ s|^package_groups:|${OPENCHAMI_REPO_YAML}package_groups:|" "${RECIPE}"
		sed -i "/cat > \/opt\/ohpc\/admin\/images\/compute-prod.yaml/,/^EOF$/ s|^copyfiles:|${OPENCHAMI_REPO_YAML}copyfiles:|" "${RECIPE}"
	fi
fi
if ! bash -x "${RECIPE}" 2> >(grep -v -e 'Unrecognised xattr prefix' -e '/dev/kmsg: Read-only file system' -e '^$' >&2); then
	echo "Recipe failed, dumping diagnostics:"
	dump_diagnostics
	exit 1
fi

# ---------------------------------------------------------------------------
# The recipe has waited for the compute nodes to boot and to be idle in Slurm
# ---------------------------------------------------------------------------
sinfo
srun -N2 hostname

# ---------------------------------------------------------------------------
# Verify compute nodes
# ---------------------------------------------------------------------------
for ((i = 0; i < num_computes; i++)); do
	echo "--- Verification for ${c_name[${i}]} ---"
	ssh -o StrictHostKeyChecking=no \
		-o UserKnownHostsFile=/dev/null \
		"${c_ip[${i}]}" \
		'hostname; cat /etc/os-release; uname -a' 2>/dev/null || true
done

# ---------------------------------------------------------------------------
# Install and run OpenHPC test suite
# ---------------------------------------------------------------------------
dnf -y install test-suite-ohpc autoconf automake libtool

TESTS_FAILED=0

set +e

# Run user-level tests as ohpc-test
if runuser -l ohpc-test -c "\
		cd /home/ohpc-test/tests; \
		./bootstrap; \
		./configure \
			--disable-all \
			--enable-modules \
			--enable-rms-harness \
			--enable-compilers \
			${ENABLE_TESTS[*]} \
			--with-mpi-families='openmpi5 mpich'; \
		make -k check"; then
	echo "User-level tests passed"
else
	echo "User-level tests failed" >&2
	TESTS_FAILED=1
fi

# Run admin-level tests as root
export USER=root
# The root shell of this script has no modules loaded. tests/configure.ac
# requires autoconf 2.71, and EL9 provides autoconf 2.69. The OpenHPC
# autotools provide autoconf 2.71.
export PATH=/opt/ohpc/pub/utils/autotools/bin:${PATH}
cd /home/ohpc-test/tests/
./bootstrap
./configure --disable-all --disable-bos --disable-oob --disable-spack
if ! make -k check; then
	echo "Admin-level tests failed" >&2
	TESTS_FAILED=1
fi

set -e

if [ "${TESTS_FAILED}" -ne 0 ]; then
	echo -e "\nTest execution failed. Printing logs.\n"
	find /home/ohpc-test/tests/ -name "*.log" -print0 |
		while IFS= read -r -d '' log_file; do
			echo "================================================"
			echo "Log file: ${log_file}"
			cat "${log_file}"
		done
fi

# ---------------------------------------------------------------------------
# Cleanup: kill QEMU VMs
# ---------------------------------------------------------------------------
for ((i = 0; i < num_computes; i++)); do
	if [[ -f "/tmp/vm-${i}.pid" ]]; then
		pid=$(cat "/tmp/vm-${i}.pid")
		if [[ "${SHUTDOWN_VMS}" -eq 1 ]]; then
			echo "Stopping VM ${i} (pid=${pid})"
			kill "${pid}" 2>/dev/null || true
		else
			echo "VM ${i} still running: kill ${pid}"
		fi
	fi
done

if [ -n "${LOCAL_RPMS_HTTP_PID}" ]; then
	kill "${LOCAL_RPMS_HTTP_PID}" 2>/dev/null || true
fi

if [ "${TESTS_FAILED}" -ne 0 ]; then
	echo "FAIL: Test suite had failures" >&2
	exit 1
fi

echo "SUCCESS: All compute nodes booted and tests passed"
