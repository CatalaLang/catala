#!/usr/bin/env python3
# This file is part of catala-doc, a multi-target documentation generator for
# Catala projects. Copyright (C) 2026 Inria, contributors: Gautier Raimondi
# <gautier.raimondi@cnaf.fr>
#
# Licensed under the Apache License, Version 2.0 (the "License"); you may not
# use this file except in compliance with the License. You may obtain a copy of
# the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
# WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
# License for the specific language governing permissions and limitations under
# the License.

"""Example catala-doc post-build hook: fails the build if any page is a draft.

Usage in docgen.toml:

    [hooks]
    post = ["python3 examples/check_drafts_hook.py"]
"""

import json
import os
import sys
from pathlib import Path


def main() -> None:
    meta_path = Path(os.environ["CATALA_DOC_METADATA"])
    data = json.loads(meta_path.read_text(encoding="utf-8"))

    drafts = [
        page.get("src_path") or page["rel_path"]
        for page in data.get("pages", [])
        if (page.get("status") or {}).get("kind") == "draft"
    ]
    if drafts:
        print("Draft pages found:", file=sys.stderr)
        for path in drafts:
            print(f"  - {path}", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
