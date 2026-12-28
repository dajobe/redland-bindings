require 'test/unit'
require 'rbconfig'
require 'timeout'
require 'rdf/redland'
require 'rdf/redland/node'


class TestStatement < Test::Unit::TestCase
  include Redland

  def test_initialize()
    st = Statement.new(Uri.new("http://foo"),Uri.new("http://bar"),"baz")
    assert_instance_of(Statement,st)
    #puts st.subject.class
    assert_equal(Node.new(Uri.new("http://foo")),st.subject)
    assert_equal(Node.new(Uri.new("http://bar")),st.predicate)
    assert_equal('baz',st.object.to_s)
    st.subject = Node.new(Uri.new("http://xmlns.com" ))
    st.predicate = Node.new( Uri.new("http://xmlns.com/#name"))
    st.object = Node.new("Dominic")
  end

  def test_equality()
    uri = Uri.new('http://example.org/a')
    st = Statement.new(uri,uri,'baz')
    assert_equal(true,st == Statement.new(uri,uri,'baz'))
    [nil,'baz',5,uri,Node.new(uri),Statement.new(uri,uri,'other')].each do |other|
      assert_equal(false,st == other)
    end
  end

  # A missing part is nil.  Reading a missing object used to crash, so this
  # runs in a Ruby process of its own.
  def test_partial_statements()
    script = <<'EOS'
require 'rdf/redland'
include Redland
uri = Uri.new('http://example.org/a')
parts = [:subject,:predicate,:object]
[0,1].repeated_permutation(3) do |present|
  made = Statement.new(*present.map{|i| i == 1 ? uri : nil})
  changed = Statement.new(uri,uri,uri)
  copy = Statement.new(:from_object=>made.statement)
  parts.zip(present){|part,i| changed.send("#{part}=",nil) if i == 0}
  [made,changed,copy].each do |st|
    parts.zip(present) do |part,i|
      value = st.send(part)
      ok = i == 1 ? value == Node.new(uri) : value.nil?
      raise "#{part} of #{present} is #{value.inspect}" if not ok
    end
  end
end
puts 'done'
EOS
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
end
