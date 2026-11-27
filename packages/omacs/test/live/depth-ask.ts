// Copyright (C) 2026 Antoine Tremblay
// SPDX-License-Identifier: GPL-3.0-or-later
import type { ExtensionAPI } from "@oh-my-pi/pi-coding-agent";

export default function (pi: ExtensionAPI) {
  pi.registerCommand("omacs-live-ask", {
    description: "Exercise the extension ask dialog with two deterministic questions",
    handler: async (_args, ctx) => {
      if (!ctx.ui.askDialog) throw new Error("omp did not expose extension askDialog");
      await ctx.ui.askDialog([
        { id: "color", header: "Color", question: "Which test color?", options: [{ label: "Blue" }, { label: "Red" }] },
        { id: "tag", header: "Tag", question: "Which test tag?", options: [{ label: "Default" }, { label: "Alternate" }] },
      ], { timeout: 45_000 });
    },
  });
}
