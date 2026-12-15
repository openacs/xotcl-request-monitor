<master>
<property name="doc(title)">@title;literal@</property>
<property name="context">@context;literal@</property>

<p>@summary@</p>
<if @index_notice@ not nil>
  <p>@index_notice@</p>
</if>
<div style="font-size: 90%">
@t1;noquote@
</div>
<if @page_count@ not nil>
  <nav aria-label="Online users pages">
    <if @previous_url@ not nil><a href="@previous_url@">Previous</a></if>
    <span>Page @page@ of @page_count@. Sorting applies to this page.</span>
    <if @next_url@ not nil><a href="@next_url@">Next</a></if>
  </nav>
</if>
