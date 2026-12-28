require 'test/unit'
require 'rbconfig'
require 'timeout'
require 'tmpdir'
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

  # Run the script in a Ruby process of its own and check that it prints only
  # "done", so any message from a library is a failure too
  def run_script(script)
    args = $LOAD_PATH.map{|dir| "-I#{File.expand_path(dir)}"}
    output = ''
    IO.popen([RbConfig.ruby,*args,'-e',script,{:err=>[:child,:out]}]) do |io|
      begin
        Timeout.timeout(120){ output = io.read }
      rescue Timeout::Error
        Process.kill(:KILL,io.pid)
        output = 'timed out'
      end
    end
    assert($?.success?,"#{$?}: #{output[0,1000]}")
    assert_equal("done\n",output)
  end

  # Yield the name of a new directory for Berkeley DB files, which is removed
  # afterwards.  The test is omitted if librdf was built without Berkeley DB.
  def with_bdb_dir()
    omit('librdf was built without Berkeley DB') if not hash_type?('bdb')
    Dir.mktmpdir('redland'){|dir| yield dir}
  end

end
