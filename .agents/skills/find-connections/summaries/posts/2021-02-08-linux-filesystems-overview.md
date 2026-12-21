---
source: blog/_posts/2021-02-08-linux-filesystems-overview.md
git_blob: 20776636cda98d4185ddac3ce94f161c10de7855
keywords: ["Linux", "VFS", "superblock", "inode", "dentry", "file permissions", "pseudo-filesystems", "procfs"]
principles: ["Separating names from the objects they identify allows several paths to refer to one object and an open handle to outlive a name."]
---

# Linux Filesystems Overview

Linux's virtual filesystem presents a common interface for different storage systems and kernel information. Following an ls listing back to permissions, directory entries and inodes explains why paths, metadata and open files are distinct objects.
