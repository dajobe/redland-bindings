require 'test/unit'
require 'rbconfig'
require_relative 'test_helper'

# Ruby has nothing to warn about in the library when it runs with -w
class TestWarnings < Test::Unit::TestCase

  LIB = File.join(File.dirname($LOADED_FEATURES.grep(%r{/rdf/redland\.rb\z})[0]),'redland')

  # These are not used and need files that do not exist
  UNUSED = ['convert_owl','convertfoaf']

  # Run the script in another Ruby process with -w and check that it prints
  # only "done"
  def run_with_warnings(script)
    args = $LOAD_PATH.map{|dir| "-I#{File.expand_path(dir)}"}
    command = [RbConfig.ruby,'-w',*args,'-e',script,{:err=>[:child,:out]}]
    output = IO.popen(command){|io| io.read}
    # Leave out the warnings about other libraries
    lines = output.lines.select{|line| line.include?('redland') || line !~ /warning: /}
    lines.reject!{|line| line =~ /\A\s*(from .*)?\Z/}
    assert_equal("done\n",lines.join[0,2000])
  end

  def test_library()
    run_with_warnings("require 'rdf/redland'; puts 'done'")
  end

  # Each file can be the only one that a program requires, and then gives the
  # program all the classes and constants
  def test_files()
    files = Dir.chdir(LIB){ Dir.glob('{,schemas/}*.rb') }.map{|name| name.sub(/\.rb\z/,'')}
    files -= UNUSED
    assert(files.include?('model') && files.include?('schemas/foaf'),files.inspect)
    files.each do |file|
      run_with_warnings(<<EOS)
require 'rdf/redland/#{file}'
values = Redland.constants.map{|name| Redland.const_get(name)}
raise 'no classes' if not values.include?(Redland::ContextParser)
raise 'wrong type' if Redland::TYPE != Redland::RDFNS['type']
puts 'done'
EOS
    end
  end

  # Using two iterators defined the methods of the class twice
  def test_use()
    run_with_warnings(<<'EOS')
require 'rdf/redland'
include Redland
uri = Uri.new('http://example.org/')
model = Model.new
model.add(uri,uri,'v')
2.times{ raise 'not found' if model.subjects(uri,'v') != [Node.new(uri)] }
puts 'done'
EOS
  end

end
