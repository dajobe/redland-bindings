require 'test/unit'
require 'rdf/redland'

module TestHelper

  # Return true if librdf was built with the given hash type.  This only looks
  # the type up by name and does not open a storage.  So if librdf has
  # Berkeley DB but a store using it fails, the test still runs and fails.
  def hash_type?(name)
    hash = Redland.librdf_new_hash($world.world,name)
    return false if not hash
    Redland.librdf_free_hash(hash)
    return true
  end

  # Report the test as omitted if librdf was built without Berkeley DB
  def need_bdb()
    omit('librdf was built without Berkeley DB') if not hash_type?('bdb')
  end

end
