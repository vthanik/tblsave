# bad arguments are named

    Code
      tblsave(list(), "a.rtf")
    Condition
      Error in `tblsave()`:
      ! `x` is an empty list.

---

    Code
      tblsave(one(), 1)
    Condition
      Error in `tblsave()`:
      ! `file` must be one file name.

