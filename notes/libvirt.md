# Installing UEFI with no graphics and existing QCOW2 image

```
virt-install \
	--name archlinux \
	--memory 4096 \
	--vcpus 2 \
	--boot uefi \
	--import \
	--disk path=/msd/hdd/0/zzapotheosis/VM/archlinux.qcow2,format=qcow2,bus=virtio \
	--network network=default,model=virtio \
	--os-variant archlinux \
	--graphics none \
	--console pty,target_type=serial \
	--noautoconsole \
	--dry-run --print-xml > /tmp/vm.xml
```

# Installing UEFI with spice graphics and existing QCOW2 image

```
virt-install \
	--name archlinux \
	--memory 4096 \
	--vcpus 2 \
	--boot uefi \
	--import \
	--disk path=/msd/hdd/0/zzapotheosis/VM/archlinux.qcow2,format=qcow2,bus=virtio \
	--network network=default,model=virtio \
	--os-variant archlinux \
	--graphics spice \
	--video qxl \
	--console pty,target_type=serial \
	--noautoconsole \
	--dry-run --print-xml > /tmp/vm.xml
```

# Definine a new domain from the domain XML

```
virsh define /tmp/vm.xml
```

# Importing a legacy BIOS image

```
--boot hd
--boot uefi
--boot menu=on
--boot bootmenu.enable=on
```

# Different --graphics options

```
# Basic SPICE
--graphics spice

# SPICE with a password
--graphics spice,password=secret

# SPICE listening only on localhost (default is often 127.0.0.1)
--graphics spice,listen=127.0.0.1

# SPICE on all interfaces
--graphics spice,listen=0.0.0.0

# SPICE + automatic port
--graphics spice,port=-1
```

# --video options

```
# Recommended for SPICE
--video qxl

# Modern alternative (also works well with SPICE)
--video virtio

# Explicit model + extra options (if needed)
--video model=qxl,ram=65536,vram=65536,vgamem=16384
```

# 50 GiB volume

```
virsh vol-create-as default mydisk.qcow2 50G --format qcow2
```

# Create in a different pool
```
virsh vol-create-as mypool data.qcow2 100G --format qcow2
```

# Check that it was created
```
virsh vol-list default
virsh vol-info archlinux.qcow2 --pool default
virsh vol-path archlinux.qcow2 --pool default
```

# Modify the default libvirt network so that it does NOT provide DNS automatically (because the server itself is already set up to provide it through BIND)
```
virsh net-edit default
# Give it something similar to this, but with a different uuid and mac address:
# <network>
#   <name>default</name>
#   <uuid>8526a244-0f3c-4a40-8666-efb39c951519</uuid>
#   <forward mode='open'/>
#   <bridge name='virbr0' stp='on' delay='0'/>
#   <mac address='52:54:00:58:7a:bf'/>
#   <dns enable='no'/>
#   <ip address='192.168.122.1' netmask='255.255.255.0'>
#   </ip>
# </network>
```


# Create a small XML snippet
```
cat > /tmp/spice.xml << EOF
<graphics type='spice' autoport='yes'/>
EOF
```

# Adding SPICE graphics to headless domain
```
virsh attach-device <domain> /tmp/spice.xml --config
# Also add a video device if missing
cat > /tmp/video.xml << EOF
<video>
  <model type='qxl'/>
</video>
EOF
virsh attach-device <domain> /tmp/video.xml --config
```

# Removing SPICE graphics
```
virsh detach-device <domain> /tmp/spice.xml --config
# or edit and delete the <graphics> and <video> elements
virsh edit <domain>
```

# Modifying boot order and boot menu
```
virsh edit <domain>
# <os>
#   <type arch='x86_64' machine='q35'>hvm</type>
#   <boot dev='hd'/>
#   <boot dev='cdrom'/>
#   <bootmenu enable='yes'/>
# </os>
```

# Adding SATA optical drive
```
cat > /tmp/cdrom.xml << EOF
<disk type='file' device='cdrom'>
  <driver name='qemu' type='raw'/>
  <target dev='sda' bus='sata'/>
  <readonly/>
</disk>
EOF

virsh attach-device <domain> /tmp/cdrom.xml --config
```

# Adding a TPM
```
cat > /tmp/tpm.xml << EOF
<tpm model='tpm-tis'>
  <backend type='emulator' version='2.0'/>
</tpm>
EOF

virsh attach-device <domain> /tmp/tpm.xml --config
```

# Adding a network interface
```
virsh attach-interface <domain> network default --model virtio --config
```

# Removing a device
```
virsh detach-device <domain> /tmp/device.xml --config
# or
virsh detach-interface <domain> --type network --mac <mac-address> --config
```

# Insert/remove ISO image with optical drive
```
# Insert
virsh change-media <domain> sda /path/to/image.iso --insert

# Eject
virsh change-media <domain> sda --eject

# Or with explicit device XML / config-only
virsh change-media <domain> sda /path/to/image.iso --insert --config
```

# Domain lifecycle commands
```
virsh list --all                  # list all domains (running + shut off)
virsh start <domain>
virsh shutdown <domain>           # graceful
virsh destroy <domain>            # force power off
virsh reboot <domain>
virsh suspend <domain>
virsh resume <domain>
virsh autostart <domain>          # start on host boot
virsh autostart --disable <domain>
```

# Information and console commands
```
virsh dominfo <domain>
virsh domstate <domain>
virsh dumpxml <domain>            # full XML (very useful)
virsh console <domain>            # serial console
virsh domdisplay <domain>         # show SPICE/VNC address
```

# Snapshots (domain-level)
```
virsh snapshot-create-as <domain> --name before-upgrade
virsh snapshot-list <domain>
virsh snapshot-revert <domain> before-upgrade
virsh snapshot-delete <domain> before-upgrade
```

# Storage volumes
```
virsh vol-list <pool>
virsh vol-info <vol> --pool <pool>
virsh vol-path <vol> --pool <pool>
virsh vol-delete <vol> --pool <pool>
virsh pool-refresh <pool>
```

# Common device operations

# Attach/detach network
```
virsh attach-interface <domain> network default --model virtio --config
virsh detach-interface <domain> --type network --mac <mac> --config
```

# Change CD/ISO (you already have this)
```
virsh change-media <domain> sda /path/to.iso --insert
virsh change-media <domain> sda --eject
```

# CPU / memory (cold)
```
virsh setvcpus <domain> 4 --config --maximum
virsh setvcpus <domain> 4 --config
virsh setmem <domain> 8G --config
```

# Editing and backup
```
virsh edit <domain>               # safe XML editor
virsh dumpxml <domain> > domain-backup.xml
virsh define domain-backup.xml    # restore from XML
virsh undefine <domain> --remove-all-storage   # delete domain + disks (careful)
```

# Networking and host
```
virsh net-list --all
virsh net-start default
virsh net-autostart default
```

# One-liners

# Graceful reboot

```
virsh shutdown <domain> && sleep 5 && virsh start <domain>
```

# See why a domain won’t start
```
virsh start <domain> ; journalctl -u libvirtd -n 50 --no-pager
```

# Quick XML grep
```
virsh dumpxml <domain> | grep -E 'graphics|boot|disk|interface|tpm'
```

# Open SPICE server to all network addresses
```
virsh edit <domain>
# <graphics type='spice' autoport='yes' listen='0.0.0.0'>
#   <listen type='address' address='0.0.0.0'/>
# </graphics>
```

