#pragma once

#include "support/SmallVec.h"
#include <algorithm>
#include <format>
#include <ostream>
#include <string>

using TableRow = SmallVec<std::string, 8>;

class TablePrinter {
  SmallVec<TableRow, 8> rows;

public:
  TableRow &addRow() { return rows.emplace_back(); }

  void print(std::ostream &os) const {
    SmallVec<size_t, 8> widths;
    for (const TableRow &row : rows) {
      if (widths.size() < row.size())
        widths.resize(row.size());
      for (size_t i = 0; i < row.size(); ++i)
        widths[i] = std::max(widths[i], row[i].size());
    }
    for (const TableRow &row : rows) {
      for (size_t i = 0; i < row.size(); ++i)
        os << (i ? std::format("  {:>{}}", row[i], widths[i])
                 : std::format("{:<{}}", row[i], widths[i]));
      os << "\n";
    }
  }
};
