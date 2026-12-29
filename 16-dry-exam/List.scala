package adpro.list

import adpro.option.*
import adpro.option.Option.*

extension [A](self: List[Option[A]])
  def sequence: Option[List[A]] =
    adpro.option.sequence (self)

