require 'rdf/redland'

module FOAF

  NS = Redland::Namespace.new('http://xmlns.com/foaf/0.1/')
  FIRST = NS['firstName']
  SURNAME = NS['surname']
  PHONE = NS['phone']
  TITLE = NS['title']
  MBOX = NS['mbox']
  MBOXSHAL1 = NS['mbox_sha1sum']
  NAME = NS['name']
  NICK = NS['nick']
  IMAGE = NS['image']
  DEPICTION = NS['depiction']
  DEPICTS = NS['depicts']
  PERSON = NS['Person']
  KNOWS = NS['knows']

  # Return the Node of a name in the FOAF namespace
  #   model.find(nil,FOAF['firstName'],'Dominic')
  def FOAF.[](name)
    return NS[name]
  end
  

  def foaf_first(node)
    foaf_value(node,FOAF['firstName'])
  end

  def foaf_name(node)
    foaf_value(node,NAME)
  end

  def foaf_title(node)
    foaf_value(node,FOAF['title'])
  end

  def foaf_surname(node)
    foaf_value(node,FOAF['surname'])
  end

  def foaf_phone(node)
    foaf_value(node,FOAF['phone'])
  end

  def foaf_namespace
    return FOAF
  end

  def foaf_mbox(node)
    foaf_value(node,MBOX)
  end

  # Return a property of node as a string.  The model is that of the object
  # that this module was added to: its @model, or else its model method.
  def foaf_value(node,property)
    model = @model || self.model
    return model.object(node,property).to_s
  end

  private :foaf_value

end
