import sys
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from live_diff import compare
import unittest
from copy import deepcopy


class SyncTests(unittest.TestCase):
    def setUp(self):
        self.rows={'nodes':[[1,0.,0.,0.],[2,4,0,3]], 'rsn':[{'name':'G','factors':[1,1]}], 'table22':[[1,3]]}
        self.inputs={'units':'tf','length':'m','rsuRows':[[1.0,2.0]], 'loads':[
            {'case':2,'target':1,'code':16,'direction':3,'values':[1,0]},
            {'case':2,'target':1,'code':16,'direction':3,'values':[2,0]}]}
        self.before=deepcopy(dict(tables=self.rows, inputs=self.inputs))

    def diff(self):
        return compare(self.before,self.rows,self.inputs)

    def test_partial(self):
        self.before={'tables':{'nodes':self.rows['nodes']}}
        d=self.diff()
        self.assertEqual(d['compared'],['nodes'])
        self.assertEqual(set(d['unknown']),{'rsn','table22','loads','rsuRows'})
        self.assertFalse(d['delta'])

    def test_changed_units(self):
        self.inputs['units']='kN'
        self.assertEqual(self.diff()['unknown'],['loads','rsuRows'])

    def test_unchanged(self):
        self.rows['nodes'].reverse()
        self.inputs['loads'].reverse()
        self.assertFalse(self.diff()['counts'])

    def test_numeric(self):
        self.rows['nodes'][1][1]=5
        self.rows['nodes'][0][0]=3
        self.rows['rsn'][0]['factors'][1]=0.85
        self.rows['table22'][0][1]=9
        self.inputs['rsuRows'][0][1]=1.2
        d=self.diff()
        self.assertEqual(d['counts']['nodes'],{'added':1,'changed':1,'removed':1})
        self.assertEqual(d['delta']['nodes']['changed'][0]['id'],2)
        for k in ('rsuRows','rsn','table22'):
            self.assertEqual(d['counts'][k]['changed'],1)

    def test_multiplicity(self):
        self.inputs['loads'].append(deepcopy(self.inputs['loads'][0]))
        delta=self.diff()['delta']['loads']['changed'][0]
        self.assertEqual(delta['after'],[[1,0],[1,0],[2,0]])
        self.assertEqual(delta['before'],[[1,0],[2,0]])

    def test_delete_add(self):
        self.inputs['loads']=[]
        self.assertEqual(self.diff()['counts']['loads']['removed'],1)
        self.inputs['loads']=[dict(self.before['inputs']['loads'][0],direction=1)]
        self.assertEqual(self.diff()['counts']['loads']['added'],1)

    def test_duplicate_rows(self):
        self.rows['nodes'].append(list(self.rows['nodes'][0]))
        with self.assertRaises(ValueError):
            self.diff()
