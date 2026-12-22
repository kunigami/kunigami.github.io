---
source: blog/_posts/2021-02-08-linux-filesystems-overview.md
git_blob: 20776636cda98d4185ddac3ce94f161c10de7855
schema_version: 2
keywords: ["Linux", "VFS", "superblock", "inode", "dentry", "file permissions", "pseudo-filesystems", "procfs"]
principles: ["Separating names from the objects they identify allows several paths to refer to one object and an open handle to outlive a name."]
mechanisms: []
methodology: ["Connect the entries displayed by a directory listing to the kernel objects that represent files and names."]
analogies: ["Mounting a filesystem onto another tree resembles grafting a branch."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Network Sockets"]
---

# Linux Filesystems Overview

Linux's virtual filesystem presents a common interface for different storage systems and kernel information. Following an ls listing back to permissions, directory entries and inodes explains why paths, metadata and open files are distinct objects.
